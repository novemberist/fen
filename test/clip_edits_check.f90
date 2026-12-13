! Area: animation
! Nachbesserungen an Abläufen (src/scene/clip_edits.f90) gegen die Rechnung. Ein Ablauf von Hand: ein Knoten,
! Ort linear (x = Zeit, Schlüssel alle 0,25 s), Drehung um y (90 Grad je Sekunde, Schlüssel bei 0, 0,5, 1), Größe in
! Stufen, Ereignisse Schritt@0,25, Kratzen@0,5, Schritt@0,75. Geprüft: Ausschnitt (Pose zur Zeit t gleich der des
! Originals zur Zeit start + t, Ränder, Ereignisse), Tempo (Pose zu t gleich der zu Faktor · t, Ereignisse), Naht der
! Schleife (vor der Naht unverändert, an jeder Stelle der Naht die Mischung mit dem Anfang, am Ende genau der
! Anfang), Ereignisse (Name#n verschoben und abgeschaltet, neue, unbekannte gemeldet), abgeleitete Abläufe (Kopie des
! unveränderten Ablaufs, Namen, fehlende Quelle) und dass ohne Nachbesserung nichts geschieht. Ohne Engine.
program clip_edits_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: animation, only: clip, channel, PATH_ROTATION, PATH_SCALE, PATH_TRANSLATION, NODE_NAME_LENGTH, &
        sample_channel, slerp, crossed_events
    use :: clip_edits, only: clip_edit, clip_edit_event, clip_edit_report, apply_clip_edits, trim_clip, seam_clip, &
        scale_clip_speed, edit_clip_events, seam_weight, find_clip, SEAM_STEPS, extract_root, root_sample, root_delta, &
        yaw_of, clip_pace, ROOT_X, ROOT_Y, ROOT_Z, ROOT_TURN
    implicit none

    integer :: failures, checks
    real(c_float), parameter :: PI = 3.14159265358979323846_c_float

    failures = 0
    checks = 0

    call case_trim
    call case_speed
    call case_seam
    call case_events
    call case_derived
    call case_nothing
    call case_order
    call case_end_events
    call case_root
    call case_root_turn
    call case_root_parent
    call case_root_delta
    call case_root_edit
    call case_root_upright
    call case_root_tiny

    if (failures == 0) then
        print '(a)', "clip_edits_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a, i0, a)', "clip_edits_check: ", failures, " von ", checks, " Prüfungen gescheitert"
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

    pure function near(a, b, tolerance) result(close)
        real(c_float), intent(in) :: a(:), b(:)
        real(c_float), intent(in) :: tolerance
        logical :: close

        close = maxval(abs(a - b)) <= tolerance
    end function near

    function turn(angle) result(q)
        real(c_float), intent(in) :: angle
        real(c_float) :: q(4)

        q = [0.0_c_float, sin(angle / 2), 0.0_c_float, cos(angle / 2)]
    end function turn

    ! Der Ablauf „Gehen“ von 1 s, wie oben beschrieben.
    function sample_clip(name) result(made)
        character(len=*), intent(in) :: name
        type(clip) :: made

        integer :: k

        made%name = name
        made%duration = 1.0_c_float
        allocate (made%channels(3))
        made%channels(1)%node = 1
        made%channels(1)%path = PATH_TRANSLATION
        made%channels(1)%times = [(0.25_c_float * k, k = 0, 4)]
        allocate (made%channels(1)%values(3, 5))
        do k = 1, 5
            made%channels(1)%values(:, k) = [made%channels(1)%times(k), 0.5_c_float, 0.0_c_float]
        end do
        made%channels(2)%node = 1
        made%channels(2)%path = PATH_ROTATION
        made%channels(2)%times = [0.0_c_float, 0.5_c_float, 1.0_c_float]
        allocate (made%channels(2)%values(4, 3))
        made%channels(2)%values(:, 1) = turn(0.0_c_float)
        made%channels(2)%values(:, 2) = turn(PI / 4)
        made%channels(2)%values(:, 3) = turn(PI / 2)
        made%channels(3)%node = 1
        made%channels(3)%path = PATH_SCALE
        made%channels(3)%stepped = .true.
        made%channels(3)%times = [0.0_c_float, 0.6_c_float]
        allocate (made%channels(3)%values(3, 2))
        made%channels(3)%values(:, 1) = 1.0_c_float
        made%channels(3)%values(:, 2) = 2.0_c_float
        made%event_times = [0.25_c_float, 0.5_c_float, 0.75_c_float]
        allocate (made%event_names(3))
        made%event_names = [character(len=NODE_NAME_LENGTH) :: "Schritt", "Kratzen", "Schritt"]
    end function sample_clip

    ! Ausschnitt 0,2 bis 0,8: Pose zu t gleich der des Originals zu 0,2 + t; Ränder als Schlüssel; Ereignisse rücken.
    subroutine case_trim
        type(clip) :: original, cut
        type(clip_edit_report) :: report
        integer :: step, c
        real(c_float) :: t
        logical :: same_pose

        original = sample_clip("Gehen")
        cut = original
        call trim_clip(cut, 0.2_c_float, 0.8_c_float)
        call check("Ausschnitt: Dauer 0,6", abs(cut%duration - 0.6_c_float) < 1.0e-6_c_float)
        call check("Ausschnitt: erster Schlüssel bei 0", cut%channels(1)%times(1) == 0.0_c_float)
        call check("Ausschnitt: Schlüssel 0, 0,05, 0,3, 0,55, 0,6", size(cut%channels(1)%times) == 5 .and. &
                   near(cut%channels(1)%times, [0.0_c_float, 0.05_c_float, 0.3_c_float, 0.55_c_float, 0.6_c_float], &
                        1.0e-6_c_float))
        same_pose = .true.
        do step = 0, 60
            t = 0.01_c_float * step
            do c = 1, 3
                if (.not. near(sample_channel(cut%channels(c), t), sample_channel(original%channels(c), 0.2_c_float + t), &
                               2.0e-6_c_float)) same_pose = .false.
            end do
        end do
        call check("Ausschnitt: Pose zu t gleich Original zu 0,2 + t (61 Schritte, drei Kanäle)", same_pose)
        call edit_clip_events(cut, 0.2_c_float, .true., [clip_edit_event :: ], report)
        call check("Ausschnitt: drei Ereignisse bleiben", size(cut%event_times) == 3)
        call check("Ausschnitt: Ereignisse 0,05, 0,3, 0,55", &
                   near(cut%event_times, [0.05_c_float, 0.3_c_float, 0.55_c_float], 1.0e-6_c_float))
        ! Enger Ausschnitt 0,3 bis 0,6: Schritt@0,25 und Schritt@0,75 fallen weg.
        cut = original
        call trim_clip(cut, 0.3_c_float, 0.6_c_float)
        call edit_clip_events(cut, 0.3_c_float, .true., [clip_edit_event :: ], report)
        call check("enger Ausschnitt: nur Kratzen bleibt", size(cut%event_times) == 1)
        if (size(cut%event_times) == 1) &
            call check("enger Ausschnitt: Kratzen bei 0,2", abs(cut%event_times(1) - 0.2_c_float) < 1.0e-6_c_float)
        call check("enger Ausschnitt: Stufe springt bei 0,3", &
                   near(sample_channel(cut%channels(3), 0.29_c_float), [1.0_c_float, 1.0_c_float, 1.0_c_float], 0.0_c_float) &
                   .and. near(sample_channel(cut%channels(3), 0.3_c_float), [2.0_c_float, 2.0_c_float, 2.0_c_float], &
                              0.0_c_float))
    end subroutine case_trim

    ! Tempo 2: Pose zu t gleich der zu 2t, Dauer und Ereignisse halb.
    subroutine case_speed
        type(clip) :: original, fast
        integer :: step, c
        real(c_float) :: t
        logical :: same_pose

        original = sample_clip("Gehen")
        fast = original
        call scale_clip_speed(fast, 2.0_c_float)
        call check("Tempo: Dauer 0,5", fast%duration == 0.5_c_float)
        call check("Tempo: Ereignisse halb", near(fast%event_times, [0.125_c_float, 0.25_c_float, 0.375_c_float], &
                                                  0.0_c_float))
        same_pose = .true.
        do step = 0, 50
            t = 0.01_c_float * step
            do c = 1, 3
                if (.not. near(sample_channel(fast%channels(c), t), sample_channel(original%channels(c), 2.0_c_float * t), &
                               2.0e-6_c_float)) same_pose = .false.
            end do
        end do
        call check("Tempo: Pose zu t gleich Original zu 2t (51 Schritte)", same_pose)
        fast = original
        call scale_clip_speed(fast, 0.5_c_float)
        call check("Tempo 0,5: Dauer 2", fast%duration == 2.0_c_float)
    end subroutine case_speed

    ! Naht 0,2 s: vor 0,8 unverändert, in der Naht die Mischung mit dem Anfang, am Ende genau der Anfang.
    subroutine case_seam
        type(clip) :: original, sewn
        integer :: step, k
        real(c_float) :: t, w, expected(3), q(4)
        logical :: before, inside, rotation_inside

        original = sample_clip("Gehen")
        sewn = original
        call seam_clip(sewn, 0.2_c_float)
        call check("Naht: Dauer bleibt", sewn%duration == 1.0_c_float)
        before = .true.
        do step = 0, 79
            t = 0.01_c_float * step
            if (.not. near(sample_channel(sewn%channels(1), t), sample_channel(original%channels(1), t), 0.0_c_float)) &
                before = .false.
        end do
        call check("Naht: vor 0,8 Bit für Bit wie vorher (80 Schritte)", before)
        inside = .true.
        rotation_inside = .true.
        do k = 0, SEAM_STEPS
            t = 0.8_c_float + 0.2_c_float * real(k, c_float) / real(SEAM_STEPS, c_float)
            if (k == SEAM_STEPS) t = 1.0_c_float
            w = seam_weight((t - 0.8_c_float) / 0.2_c_float)
            expected = (1.0_c_float - w) * sample_channel(original%channels(1), t) + &
                       w * sample_channel(original%channels(1), 0.0_c_float)
            if (.not. near(sample_channel(sewn%channels(1), t), expected, 1.0e-6_c_float)) inside = .false.
            q = slerp(sample_channel(original%channels(2), t), sample_channel(original%channels(2), 0.0_c_float), w)
            if (.not. near(sample_channel(sewn%channels(2), t), q, 1.0e-6_c_float)) rotation_inside = .false.
        end do
        call check("Naht: Ort an jeder Stelle der Naht gemischt mit dem Anfang", inside)
        call check("Naht: Drehung an jeder Stelle der Naht gemischt (Slerp)", rotation_inside)
        call check("Naht: Ende gleich Anfang (Ort)", near(sample_channel(sewn%channels(1), 1.0_c_float), &
                                                         sample_channel(original%channels(1), 0.0_c_float), 1.0e-6_c_float))
        call check("Naht: Ende gleich Anfang (Drehung)", near(sample_channel(sewn%channels(2), 1.0_c_float), &
                                                             sample_channel(original%channels(2), 0.0_c_float), 1.0e-6_c_float))
        call check("Naht: Gewicht 0 am Beginn, 1 am Ende, 0,5 in der Mitte", seam_weight(0.0_c_float) == 0.0_c_float .and. &
                   seam_weight(1.0_c_float) == 1.0_c_float .and. seam_weight(0.5_c_float) == 0.5_c_float)
        sewn = original
        call seam_clip(sewn, 5.0_c_float)
        call check("Naht länger als der Ablauf: Ende gleich Anfang", near(sample_channel(sewn%channels(1), 1.0_c_float), &
                   sample_channel(original%channels(1), 0.0_c_float), 1.0e-6_c_float))
    end subroutine case_seam

    ! Ereignisse: Schritt#2 verschoben, Kratzen#1 aus, ein neues, ein unbekanntes, eines hinter dem Ende.
    subroutine case_events
        type(clip) :: target
        type(clip_edit_event) :: ops(5)
        type(clip_edit_report) :: report

        target = sample_clip("Gehen")
        ops(1)%name = "Schritt"
        ops(1)%ordinal = 2
        ops(1)%has_at = .true.
        ops(1)%at = 0.9_c_float
        ops(2)%name = "Kratzen"
        ops(2)%ordinal = 1
        ops(2)%off = .true.
        ops(3)%name = "Neu"
        ops(3)%has_at = .true.
        ops(3)%at = 0.4_c_float
        ops(4)%name = "Fehlt"
        ops(4)%ordinal = 1
        ops(4)%has_at = .true.
        ops(4)%at = 0.1_c_float
        ops(5)%name = "Spät"
        ops(5)%has_at = .true.
        ops(5)%at = 3.0_c_float
        report = clip_edit_report()
        call edit_clip_events(target, 0.0_c_float, .false., ops, report)
        call check("Ereignisse: drei bleiben", size(target%event_times) == 3)
        call check("Ereignisse: Schritt#1 unverändert, Schritt#2 bei 0,9, Neu bei 0,4", &
                   near(target%event_times, [0.25_c_float, 0.9_c_float, 0.4_c_float], 0.0_c_float))
        call check("Ereignisse: Namen", target%event_names(1) == "Schritt" .and. target%event_names(2) == "Schritt" &
                   .and. target%event_names(3) == "Neu")
        call check("Ereignisse: ein unbekanntes gemeldet", report%unknown_events == 1 .and. report%event_names(1) == "Fehlt")
        call check("Ereignisse: eines hinter dem Ende gemeldet", report%outside_events == 1)
        ! Gleichnamige zählen in Zeitfolge, nicht in Dateifolge.
        target = sample_clip("Gehen")
        target%event_times = [0.75_c_float, 0.5_c_float, 0.25_c_float]
        ops(1)%ordinal = 1
        ops(1)%at = 0.1_c_float
        call edit_clip_events(target, 0.0_c_float, .false., ops(1:1), report)
        call check("Ereignisse: Schritt#1 ist das frühere", near(target%event_times, &
                   [0.75_c_float, 0.5_c_float, 0.1_c_float], 0.0_c_float))
    end subroutine case_events

    ! apply_clip_edits: abgeleiteter Ablauf aus dem unveränderten, Quelle an Ort und Stelle, fehlende gemeldet.
    subroutine case_derived
        type(clip), allocatable :: clips(:)
        type(clip_edit) :: edits(4)
        type(clip_edit_report) :: report
        integer :: walk, loop

        allocate (clips(2))
        clips(1) = sample_clip("Gehen")
        clips(2) = sample_clip("Laufen")
        edits(1)%name = "Gehen"
        edits(1)%base = "Gehen"
        edits(1)%speed = 2.0_c_float
        edits(2)%name = "Gehen Schleife"
        edits(2)%base = "Gehen"
        edits(2)%derived = .true.
        edits(2)%has_trim = .true.
        edits(2)%trim_start = 0.5_c_float
        edits(3)%name = "Fehlt"
        edits(3)%base = "Fehlt"
        edits(4)%name = "Laufen"
        edits(4)%base = "Gehen"
        edits(4)%derived = .true.
        call apply_clip_edits(clips, edits, report)
        call check("abgeleitet: drei Abläufe", size(clips) == 3)
        walk = find_clip(clips, "Gehen")
        loop = find_clip(clips, "Gehen Schleife")
        call check("abgeleitet: hinten angehängt", loop == 3)
        call check("Quelle: Tempo 2", clips(walk)%duration == 0.5_c_float)
        call check("abgeleitet: aus dem unveränderten Ablauf (Dauer 0,5 nach Ausschnitt ab 0,5 bei Tempo 1)", &
                   abs(clips(loop)%duration - 0.5_c_float) < 1.0e-6_c_float)
        call check("abgeleitet: eigene Kanäle", allocated(clips(loop)%channels))
        call check("abgeleitet: Ereignis Schritt@0,75 → 0,25", any(abs(clips(loop)%event_times - 0.25_c_float) < 1.0e-6_c_float))
        call check("fehlender Ablauf gemeldet", report%missing == 1 .and. report%missing_names(1) == "Fehlt")
        call check("vergebener Name gemeldet", report%taken == 1)
        call check("Zähler", report%edited == 1 .and. report%derived == 1)
    end subroutine case_derived

    ! Ohne Nachbesserung bleiben die Abläufe Bit für Bit.
    subroutine case_nothing
        type(clip), allocatable :: clips(:)
        type(clip_edit) :: none(0)
        type(clip_edit_report) :: report
        type(clip) :: original

        original = sample_clip("Gehen")
        allocate (clips(1))
        clips(1) = original
        call apply_clip_edits(clips, none, report)
        call check("ohne Nachbesserung: ein Ablauf", size(clips) == 1)
        call check("ohne Nachbesserung: Kanäle Bit für Bit", &
                   all(clips(1)%channels(1)%values == original%channels(1)%values) .and. &
                   all(clips(1)%channels(2)%times == original%channels(2)%times) .and. &
                   clips(1)%duration == original%duration)
    end subroutine case_nothing

    ! Feste Folge: Ausschnitt, Naht, Ereignisse (Zeiten im geschnittenen Ablauf bei Tempo 1), Tempo.
    subroutine case_order
        type(clip), allocatable :: clips(:)
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report

        allocate (clips(1))
        clips(1) = sample_clip("Gehen")
        edits(1)%name = "Gehen"
        edits(1)%base = "Gehen"
        edits(1)%has_trim = .true.
        edits(1)%trim_start = 0.2_c_float
        edits(1)%trim_end = 0.8_c_float
        edits(1)%seam = 0.1_c_float
        edits(1)%speed = 2.0_c_float
        allocate (edits(1)%events(1))
        edits(1)%events(1)%name = "Neu"
        edits(1)%events(1)%has_at = .true.
        edits(1)%events(1)%at = 0.4_c_float
        call apply_clip_edits(clips, edits, report)
        call check("Folge: Dauer (0,8 − 0,2) / 2", abs(clips(1)%duration - 0.3_c_float) < 1.0e-6_c_float)
        call check("Folge: neues Ereignis 0,4 / 2", any(abs(clips(1)%event_times - 0.2_c_float) < 1.0e-6_c_float))
        call check("Folge: Ende gleich Anfang (Naht vor Tempo)", near(sample_channel(clips(1)%channels(1), 0.3_c_float), &
                   sample_channel(clips(1)%channels(1), 0.0_c_float), 1.0e-6_c_float))
        call check("Folge: vier Ereignisse", size(clips(1)%event_times) == 4)
    end subroutine case_order

    ! Ein Ereignis genau am Ende feuert in einer Schleife nie (crossed_events: [Anfang, Ende) je Umlauf).
    ! Mit Naht ist das Ende der Anfang: Ereignis der glb (Schritt@0,75 nach Ausschnitt bis 0,75) und neues (at=0,75)
    ! rücken auf 0 und feuern einmal je Durchgang; ohne Naht bleiben sie am Ende und werden gemeldet.
    subroutine case_end_events
        type(clip), allocatable :: clips(:)
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report
        integer :: fired(8), count, k, ends

        allocate (clips(1))
        clips(1) = sample_clip("Gehen")
        edits(1)%name = "Gehen"
        edits(1)%base = "Gehen"
        edits(1)%has_trim = .true.
        edits(1)%trim_end = 0.75_c_float
        edits(1)%seam = 0.1_c_float
        allocate (edits(1)%events(1))
        edits(1)%events(1)%name = "Ende"
        edits(1)%events(1)%has_at = .true.
        edits(1)%events(1)%at = 0.75_c_float
        call apply_clip_edits(clips, edits, report)
        call check("Ende mit Naht: Schritt@0,75 und Ende@0,75 auf 0", size(clips(1)%event_times) == 4 .and. &
                   count_at(clips(1)%event_times, 0.0_c_float) == 2)
        call check("Ende mit Naht: nichts gemeldet", report%end_events == 0)
        ! Ein Durchgang ab 0,1 in der Schleife: jedes Ereignis genau einmal, auch die beiden vom Ende.
        call crossed_events(clips(1)%event_times, 0.1_c_float, clips(1)%duration, clips(1)%duration, .true., &
                            fired, count)
        ends = 0
        do k = 1, count
            if (clips(1)%event_times(fired(k)) == 0.0_c_float) ends = ends + 1
        end do
        call check("Ende mit Naht: in der Schleife feuern beide einmal je Durchgang", count == 4 .and. ends == 2)
        ! Ohne Naht: bleiben am Ende, gemeldet.
        clips(1) = sample_clip("Gehen")
        edits(1)%seam = 0.0_c_float
        call apply_clip_edits(clips, edits, report)
        call check("Ende ohne Naht: beide bleiben am Ende", count_at(clips(1)%event_times, 0.75_c_float) == 2)
        call check("Ende ohne Naht: zwei gemeldet", report%end_events == 2)
    end subroutine case_end_events

    ! Ablauf „Gehen“ der Wurzel (Knoten node) von 1 s: Ort x = 0,02 sin(2πt), y = 1 + 0,03 sin(4πt), z = pace · t
    ! (Schlüssel alle 0,1 s); Drehung Gier spin · t mal Nicken 0,1 sin(4πt) (Wippen), Schlüssel alle 0,1 s.
    function walk_clip(node, pace, spin, local_z) result(made)
        integer, intent(in) :: node
        real(c_float), intent(in) :: pace, spin
        real(c_float), intent(in), optional :: local_z(3)
        type(clip) :: made

        integer :: k
        real(c_float) :: t, way(3)

        made%name = "Gehen"
        made%duration = 1.0_c_float
        allocate (made%channels(2))
        made%channels(1)%node = node
        made%channels(1)%path = PATH_TRANSLATION
        made%channels(1)%times = [(0.1_c_float * k, k = 0, 10)]
        allocate (made%channels(1)%values(3, 11))
        do k = 1, 11
            t = made%channels(1)%times(k)
            way = [0.02_c_float * sin(2 * PI * t), 1.0_c_float + 0.03_c_float * sin(4 * PI * t), pace * t]
            if (present(local_z)) way = [way(1), 1.0_c_float, 0.0_c_float] + pace * t * local_z
            made%channels(1)%values(:, k) = way
        end do
        made%channels(2)%node = node
        made%channels(2)%path = PATH_ROTATION
        made%channels(2)%times = made%channels(1)%times
        allocate (made%channels(2)%values(4, 11))
        do k = 1, 11
            t = made%channels(2)%times(k)
            made%channels(2)%values(:, k) = mul(turn(spin * t), pitch(0.1_c_float * sin(4 * PI * t)))
        end do
    end function walk_clip

    function pitch(angle) result(q)
        real(c_float), intent(in) :: angle
        real(c_float) :: q(4)

        q = [sin(angle / 2), 0.0_c_float, 0.0_c_float, cos(angle / 2)]
    end function pitch

    pure function mul(a, b) result(q)
        real(c_float), intent(in) :: a(4), b(4)
        real(c_float) :: q(4)

        q(1) = a(4) * b(1) + a(1) * b(4) + a(2) * b(3) - a(3) * b(2)
        q(2) = a(4) * b(2) - a(1) * b(3) + a(2) * b(4) + a(3) * b(1)
        q(3) = a(4) * b(3) + a(1) * b(2) - a(2) * b(1) + a(3) * b(4)
        q(4) = a(4) * b(4) - a(1) * b(1) - a(2) * b(2) - a(3) * b(3)
    end function mul

    function identity3() result(m)
        real(c_float) :: m(3, 3)

        m = 0.0_c_float
        m(1, 1) = 1.0_c_float
        m(2, 2) = 1.0_c_float
        m(3, 3) = 1.0_c_float
    end function identity3

    ! Weg in x und z aus der Pose: Ort in diesen Achsen an 61 Zeiten auf Wert(0), y wippt weiter; Spur(Ende) =
    ! Original(Ende) − Original(0); Tempo aus der Spur. Gegenproben: ohne extract_root wandert z; nur Spur (Maske 0)
    ! lässt die Pose.
    subroutine case_root
        type(clip) :: walk, plain, query
        real(c_float) :: p0(3), here(3), before(3), worst, bob
        integer :: k
        logical :: moved

        walk = walk_clip(1, 1.4_c_float, 0.0_c_float)
        plain = walk
        query = walk
        p0 = sample_channel(walk%channels(1), 0.0_c_float)
        call extract_root(walk, 1, ROOT_X + ROOT_Z, identity3(), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        worst = 0.0_c_float
        bob = 0.0_c_float
        moved = .false.
        do k = 0, 60
            here = sample_channel(walk%channels(1), real(k, c_float) / 60.0_c_float)
            before = sample_channel(plain%channels(1), real(k, c_float) / 60.0_c_float)
            worst = max(worst, abs(here(1) - p0(1)), abs(here(3) - p0(3)))
            bob = max(bob, abs(here(2) - before(2)))
            if (abs(before(3) - p0(3)) > 0.01_c_float) moved = .true.
        end do
        call check("Wurzel: Ort in x und z an 61 Zeiten auf Wert(0) (< 1e-6)", worst < 1.0e-6_c_float)
        call check("Gegenprobe Wurzel: ohne extract_root wandert z", moved)
        call check("Wurzel: y (nicht in der Maske) bleibt Bit für Bit", bob == 0.0_c_float)
        call check("Wurzel: Spur(Ende) = Original(Ende) − Original(0) in x und z, y 0", &
                   near(walk%root_values(1:3, size(walk%root_times)), &
                        [sample_channel(plain%channels(1), 1.0_c_float) - p0] * [1.0_c_float, 0.0_c_float, 1.0_c_float], &
                        1.0e-6_c_float))
        call check("Wurzel: Maske x, z gemerkt", walk%root_mask == ROOT_X + ROOT_Z .and. walk%root_node == 1)
        call check("Wurzel: Tempo aus der Spur 1,4", abs(clip_pace(walk, 0.0_c_float) - 1.4_c_float) < 1.0e-5_c_float)
        call check("Wurzel: pace natural= geht vor", clip_pace(walk, 2.0_c_float) == 2.0_c_float)
        call extract_root(query, 1, 0, identity3(), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        call check("nur Spur: Pose Bit für Bit wie vorher", all(query%channels(1)%values == plain%channels(1)%values) &
                   .and. all(query%channels(2)%values == plain%channels(2)%values))
        call check("nur Spur: Maske 0, Spur in allen Achsen", query%root_mask == 0 .and. &
                   abs(query%root_values(3, size(query%root_times)) - 1.4_c_float) < 1.0e-6_c_float)
        call check("nur Spur: kein Tempo daraus", clip_pace(query, 0.0_c_float) == 0.0_c_float)
    end subroutine case_root

    ! turn=y. Gier 90°/s mit wippendem Nicken: Spur der Gier gleich spin · t (Gier zuerst, Nicken verfälscht sie
    ! nicht: < 0,1°), danach Gier 0 an 61 Zeiten; das Nicken bleibt. Gegenprobe: dasselbe Wippen ohne Drehung hat Gier 0.
    subroutine case_root_turn
        type(clip) :: walk, still
        real(c_float) :: worst, track, left, t, q(4)
        integer :: k

        walk = walk_clip(1, 1.4_c_float, PI / 2)
        call extract_root(walk, 1, ROOT_X + ROOT_Z + ROOT_TURN, identity3(), &
                          [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        worst = 0.0_c_float
        track = 0.0_c_float
        left = 0.0_c_float
        do k = 0, 60
            t = real(k, c_float) / 60.0_c_float
            worst = max(worst, abs(yaw_of(sample_channel(walk%channels(2), t))))
            track = max(track, abs(root_sample(walk%root_times, walk%root_values, t, 4) - PI / 2 * t))
            q = sample_channel(walk%channels(2), t)
            left = max(left, abs(q(1)))
        end do
        call check("turn=y: Gier an 61 Zeiten 0 (< 1e-5)", worst < 1.0e-5_c_float)
        call check("turn=y: Spur der Gier = 90°·t (< 0,1°)", track < 0.1_c_float * PI / 180)
        call check("turn=y: Nicken bleibt", left > 0.01_c_float)
        call check("turn=y: Maske mit Gier", walk%root_mask == ROOT_X + ROOT_Z + ROOT_TURN)
        still = walk_clip(1, 0.0_c_float, 0.0_c_float)
        call extract_root(still, 1, ROOT_TURN, identity3(), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        call check("Gegenprobe turn=y: Wippen ohne Drehung hat Gier < 0,1°", &
                   maxval(abs(still%root_values(4, :))) < 0.1_c_float * PI / 180)
    end subroutine case_root_turn

    ! Ein Behälter über dem Becken (um x um −90° gedreht und 0,01 groß, wie ein Export aus Blender): Die Spur ist
    ! im Raum des Modells (z = 1,4 nach 1 s), und das Becken steht im Raum des Modells in x und z still.
    subroutine case_root_parent
        type(clip) :: walk
        real(c_float) :: linear(3, 3), worst, p0(3), here(3)
        integer :: k

        ! Ruhelage des Behälters: Rx(−90°) mal 0,01. Lokal z_Modell = −y_lokal · 0,01.
        linear = 0.0_c_float
        linear(1, 1) = 0.01_c_float
        linear(3, 2) = -0.01_c_float
        linear(2, 3) = 0.01_c_float
        walk = walk_clip(2, 140.0_c_float, 0.0_c_float, [0.0_c_float, -1.0_c_float, 0.0_c_float])
        p0 = matmul(linear, sample_channel(walk%channels(1), 0.0_c_float))
        call extract_root(walk, 2, ROOT_X + ROOT_Z, linear, pitch(-PI / 2))
        call check("Behälter: Spur im Raum des Modells, z = 1,4 nach 1 s", &
                   abs(walk%root_values(3, size(walk%root_times)) - 1.4_c_float) < 1.0e-4_c_float)
        worst = 0.0_c_float
        do k = 0, 60
            here = matmul(linear, sample_channel(walk%channels(1), real(k, c_float) / 60.0_c_float))
            worst = max(worst, abs(here(1) - p0(1)), abs(here(3) - p0(3)))
        end do
        call check("Behälter: Becken im Raum des Modells in x und z still (< 1e-6)", worst < 1.0e-6_c_float)
    end subroutine case_root_parent

    ! root_delta. 120 Schritte zu 1/60 s summiert = Spur nach 2 s (Schleife: 2 × Weg); 3 Runden = 3 × Weg; ohne
    ! Schleife hält es am Ende; rückwärts der umgekehrte Weg; mit Gier je Schritt im Raum der Zeit davor.
    subroutine case_root_delta
        type(clip) :: walk, spun
        real(c_float) :: total(4), d(4), way(4), t, x, z, angle
        integer :: k

        walk = walk_clip(1, 1.4_c_float, 0.0_c_float)
        call extract_root(walk, 1, ROOT_X + ROOT_Z, identity3(), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        way = walk%root_values(:, size(walk%root_times))
        total = 0.0_c_float
        do k = 0, 119
            call root_delta(walk%root_times, walk%root_values, walk%duration, modulo(real(k, c_float) / 60.0_c_float, &
                            1.0_c_float), modulo(real(k, c_float) / 60.0_c_float, 1.0_c_float) + 1.0_c_float / 60.0_c_float, &
                            .true., d)
            total = total + d
        end do
        call check("root_delta: 120 Schritte = Spur nach 2 s (< 1e-5)", near(total(1:3), 2 * way(1:3), 1.0e-5_c_float))
        call root_delta(walk%root_times, walk%root_values, walk%duration, 0.25_c_float, 3.25_c_float, .true., d)
        call check("root_delta: über die Schleife 3 Runden = 3 × Weg", near(d(1:3), 3 * way(1:3), 1.0e-5_c_float))
        call root_delta(walk%root_times, walk%root_values, walk%duration, 0.25_c_float, 3.25_c_float, .false., d)
        call check("Gegenprobe ohne Schleife: hält am Ende (z 0,75 × Weg)", abs(d(3) - 0.75_c_float * way(3)) < 1.0e-5_c_float)
        call root_delta(walk%root_times, walk%root_values, walk%duration, 2.5_c_float, 0.5_c_float, .true., d)
        call check("root_delta rückwärts: −2 × Weg", near(d(1:3), -2 * way(1:3), 1.0e-5_c_float))
        ! Mit Gier: ein Viertelkreis je Sekunde, 1,4 m/s im Raum der Figur nach vorn. Je Schritt im Raum davor gedreht
        ! und mit der Gier aufsummiert, ergibt es denselben Ort wie die Spur selbst.
        spun = walk_clip(1, 1.4_c_float, PI / 2)
        call extract_root(spun, 1, ROOT_X + ROOT_Z + ROOT_TURN, identity3(), &
                          [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        x = 0.0_c_float
        z = 0.0_c_float
        angle = 0.0_c_float
        do k = 0, 59
            t = real(k, c_float) / 60.0_c_float
            call root_delta(spun%root_times, spun%root_values, spun%duration, t, t + 1.0_c_float / 60.0_c_float, .true., d)
            x = x + d(1) * cos(angle) + d(3) * sin(angle)
            z = z - d(1) * sin(angle) + d(3) * cos(angle)
            angle = angle + d(4)
        end do
        call check("root_delta mit Gier: Schritte gedreht aufsummiert = Spur (< 1e-5)", &
                   abs(x - spun%root_values(1, 11)) < 1.0e-5_c_float .and. abs(z - spun%root_values(3, 11)) < 1.0e-5_c_float &
                   .and. abs(angle - PI / 2) < 1.0e-5_c_float)
    end subroutine case_root_delta

    ! Über apply_clip_edits mit Gerüst: Zeile root mit Knoten, Ausschnitt davor, Tempo danach (Spur geteilt);
    ! ein unbekannter Knoten wird gemeldet und wirkt nicht; ohne Zeile root bleibt alles leer.
    subroutine case_root_edit
        type(clip), allocatable :: clips(:)
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report
        character(len=NODE_NAME_LENGTH) :: names(1)
        integer :: parent(1)
        real(c_float) :: rotation(4, 1), scale(3, 1)

        names(1) = "Becken"
        parent = 0
        rotation(:, 1) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        scale = 1.0_c_float
        allocate (clips(1))
        clips(1) = walk_clip(1, 1.4_c_float, 0.0_c_float)
        edits(1)%name = "Gehen"
        edits(1)%base = "Gehen"
        edits(1)%has_trim = .true.
        edits(1)%trim_start = 0.5_c_float
        edits(1)%speed = 2.0_c_float
        edits(1)%has_root = .true.
        edits(1)%root_node = "Becken"
        edits(1)%root_mask = ROOT_X + ROOT_Z
        call apply_clip_edits(clips, edits, report, names, parent, rotation, scale)
        call check("root über apply: Spur nach Ausschnitt und Tempo (0,25 s, 0,7 m)", &
                   abs(clips(1)%root_times(size(clips(1)%root_times)) - 0.25_c_float) < 1.0e-6_c_float .and. &
                   abs(clips(1)%root_values(3, size(clips(1)%root_times)) - 0.7_c_float) < 1.0e-5_c_float)
        call check("root über apply: Tempo 2,8 (Tempo 2 mal 1,4)", abs(clips(1)%pace - 2.8_c_float) < 1.0e-4_c_float)
        call check("root über apply: nichts gemeldet", report%bad_roots == 0)
        clips(1) = walk_clip(1, 1.4_c_float, 0.0_c_float)
        edits(1)%root_node = "Hüfte"
        call apply_clip_edits(clips, edits, report, names, parent, rotation, scale)
        call check("Gegenprobe: unbekannter Knoten gemeldet, keine Spur", report%bad_roots == 1 .and. &
                   report%root_names(1) == "Hüfte" .and. .not. allocated(clips(1)%root_times))
        clips(1) = walk_clip(1, 1.4_c_float, 0.0_c_float)
        edits(1)%has_root = .false.
        call apply_clip_edits(clips, edits, report, names, parent, rotation, scale)
        call check("ohne Zeile root: keine Spur, Tempo 0", .not. allocated(clips(1)%root_times) .and. clips(1)%pace == 0)
    end subroutine case_root_edit

    ! Ruhelage Rx(−90°) (lokales z steht senkrecht, wie ein Knochen mit z nach oben), im Raum des Modells 90° Gier in
    ! 1 s: Spur der Gier 90°, danach keine Gier mehr. Gegenprobe: die lokale Blickachse taugt hier nicht (yaw_of
    ! liefert nicht 90°).
    subroutine case_root_upright
        type(clip) :: spin
        real(c_float) :: rest(4), worst, q(4), q0(4), t
        integer :: k

        rest = pitch(-PI / 2)
        spin%name = "Drehen"
        spin%duration = 1.0_c_float
        allocate (spin%channels(1))
        spin%channels(1)%node = 1
        spin%channels(1)%path = PATH_ROTATION
        spin%channels(1)%times = [(0.1_c_float * k, k = 0, 10)]
        allocate (spin%channels(1)%values(4, 11))
        do k = 1, 11
            spin%channels(1)%values(:, k) = mul(turn(PI / 2 * spin%channels(1)%times(k)), rest)
        end do
        call check("Gegenprobe: lokale Blickachse senkrecht, yaw_of trifft 90° nicht", &
                   abs(yaw_of(spin%channels(1)%values(:, 11)) - PI / 2) > 0.1_c_float)
        call extract_root(spin, 1, ROOT_TURN, identity3(), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        call check("senkrechtes z: Spur der Gier am Ende 90° (< 0,01°)", &
                   abs(spin%root_values(4, size(spin%root_times)) - PI / 2) < 0.01_c_float * PI / 180)
        q0 = sample_channel(spin%channels(1), 0.0_c_float)
        worst = 0.0_c_float
        do k = 0, 60
            t = real(k, c_float) / 60.0_c_float
            q = mul(sample_channel(spin%channels(1), t), [-q0(1), -q0(2), -q0(3), q0(4)])
            worst = max(worst, abs(2 * atan2(q(2), q(4))))
        end do
        call check("senkrechtes z: nach turn=y keine Gier gegen die Zeit 0 (61 Zeiten, < 1e-4)", worst < 1.0e-4_c_float)
    end subroutine case_root_upright

    ! Winzige negative Zeiten kehren zurück; −0,5 bis 0,5 in der Schleife ist eine Runde.
    ! Dazu: pace natural= gilt bei Tempo 1 (mit speed factor 2 doppelt), ein Knoten ohne Kanal wird gemeldet.
    subroutine case_root_tiny
        type(clip) :: walk
        type(clip), allocatable :: clips(:)
        type(clip_edit) :: edits(1)
        type(clip_edit_report) :: report
        character(len=NODE_NAME_LENGTH) :: names(2)
        integer :: parent(2)
        real(c_float) :: d(4), rotation(4, 2), scale(3, 2)

        walk = walk_clip(1, 1.4_c_float, 0.0_c_float)
        call extract_root(walk, 1, ROOT_X + ROOT_Z, identity3(), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        call root_delta(walk%root_times, walk%root_values, walk%duration, -1.0e-6_c_float, -0.98e-6_c_float, .true., d)
        call check("winzige negative Zeiten: kehrt zurück, Weg unter 1e-5", maxval(abs(d)) < 1.0e-5_c_float)
        call root_delta(walk%root_times, walk%root_values, walk%duration, -0.5_c_float, 0.5_c_float, .true., d)
        call check("−0,5 bis 0,5 in der Schleife: eine Runde (z 1,4)", abs(d(3) - 1.4_c_float) < 1.0e-5_c_float)
        names = [character(len=NODE_NAME_LENGTH) :: "Becken", "Leer"]
        parent = 0
        rotation(:, 1) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        rotation(:, 2) = rotation(:, 1)
        scale = 1.0_c_float
        allocate (clips(1))
        clips(1) = walk_clip(1, 1.4_c_float, 0.0_c_float)
        edits(1)%name = "Gehen"
        edits(1)%base = "Gehen"
        edits(1)%speed = 2.0_c_float
        edits(1)%pace = 1.4_c_float
        call apply_clip_edits(clips, edits, report, names, parent, rotation, scale)
        call check("pace natural=1,4 mit speed factor 2: 2,8", abs(clips(1)%pace - 2.8_c_float) < 1.0e-5_c_float)
        clips(1) = walk_clip(1, 1.4_c_float, 0.0_c_float)
        edits(1)%has_root = .true.
        edits(1)%root_node = "Leer"
        call apply_clip_edits(clips, edits, report, names, parent, rotation, scale)
        call check("Knoten ohne Kanal im Ablauf: gemeldet, keine Spur", report%bad_roots == 1 .and. &
                   .not. allocated(clips(1)%root_times))
    end subroutine case_root_tiny

    pure integer function count_at(times, time) result(found)
        real(c_float), intent(in) :: times(:), time

        found = count(abs(times - time) < 1.0e-6_c_float)
    end function count_at

end program clip_edits_check
