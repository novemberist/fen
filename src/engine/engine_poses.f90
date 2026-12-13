! Die Pose einer Entity mit bewegtem Modell aus ihrem Stand in engine_world (Ablauf, Überblenden oder Mischprogramm),
! und was an einem Knoten dieser Pose hängt: Entities, die einem Knoten folgen (eine Waffe in der Hand). Gebraucht vom
! Zusammenstellen der Szene (Bild), vom Ablauf pro Frame (Nachführen) und von der Skript-API (Ort eines Knotens). Dazu
! die Ereignisse in Abläufen (note_events, event_kind_of). Und die Umkehrung des Anhängens: Knoten, die der Lage einer
! anderen Entity folgen (bind_node, im Skript drive_node; einem Glied, wie der Arm einer Gliederpuppe seinem Körper).
! Eine Entity mit solchen Knoten hat einen gehaltenen Stand (die Lage jedes Knotens gegenüber seinem Elternknoten), und
! entity_pose rechnet ihre Pose daraus statt aus dem Ablauf: geführte Knoten aus der Lage ihres Glieds, alle anderen aus
! dem gehaltenen Stand. Weil Bild, Skript und Anhängen ihre Pose alle von entity_pose bekommen, sehen sie dasselbe. Der
! Stand bleibt, wenn kein Knoten mehr folgt: Die Pose steht dann still. Zurück zum Ablauf führt free_pose (im Skript
! release_pose): Über eine Zeit geht die Pose vom gehaltenen Stand in den Ablauf der Entity über (pose_matrices mit dem
! Stand als Quelle), advance_held zählt die Zeit je Bild weiter und gibt den Stand am Ende zurück. settle_under versetzt
! die Entity vorher, ohne dass sich die Pose in der Welt rührt (eine Liegende steht nach dem Aufstehen dort, wo ihr
! Becken lag, und blickt, wohin es zeigte). Zuletzt die ausgeblendeten Knoten je Entity (mark_node, im Skript
! set_node_visible): Die Pose selbst wissen davon nichts, entity_pose liefert jeden Knoten wie sonst. So bleiben
! node_matrix, das Anhängen an Knoten, gehaltene Stände und Glieder unberührt. Wer zeichnet, fragt concealed_nodes und
! lässt aus, was dort genannt ist: den Knoten selbst und alles, was im Gerüst unter ihm hängt. Und die geführten Ketten
! (set_reach, im Skript reach: die Hand an einen Punkt): entity_pose stellt sie als Letztes, nach Abläufen,
! Mischprogramm und Neigen (lead_pose; der Rechenkern ist reach_chain in src/scene/reach.f90). Das Ziel ist ein Ort in
! der Welt, im Raum einer Entity oder an einem Knoten ihres Gerüsts. Hängt die Entity des Ziels an einem Knoten
! (attach_node: die Waffe in der anderen Hand), rechnet reach_goal ihre Lage aus der Pose dieses Knotens im selben
! Augenblick statt aus ihrem Ort, der erst je Schritt nachgeführt wird: So stimmt es im Bild wie im Schritt ohne
! Nachhinken. Bewegte die Kette den Knoten, an dem ihr Ziel hängt, selbst, wäre das ein Zirkel; eine solche Führung ruht
! (REACH_CIRCLE). Mit gehaltenem Stand (eine lose oder eingefrorene Gliederpuppe) ruhen alle.
module engine_poses
    use, intrinsic :: iso_c_binding, only: c_float
    use :: animation, only: reset_skin_world
    use :: animation, only: clip, crossed_events, held_pose, hold_pose, pose_weights, quaternion_matrix, rig
    use :: animation, only: NODE_NAME_LENGTH
    use :: math3d, only: inverse_affine
    use :: engine_mix, only: mix_slot, play_pose, program_pose
    use :: reach, only: node_under, reach_chain, DEFAULT_SOFTNESS
    use :: engine_world, only: MAX_REACHES, link_count, reach_count, reach_facing, reach_free, reach_head, reach_middle, &
        reach_next, reach_offset, reach_owner, reach_pole, reach_root, reach_shown, reach_slot, reach_softness, &
        reach_target, reach_target_node, reach_tip, reach_used, reach_weight
    use :: engine_world, only: ENTITY_CAPACITY, frame_stamp, matrices, pose_slot, pose_stamp
    use :: engine_world, only: drive_count, drive_limb, drive_node, drive_offset, drive_owner, held_count, held_driven, &
        held_fade, held_fade_length, held_first, held_index, held_local, held_nodes, held_owner, held_slot, held_used, &
        HELD_NODE_CAPACITY, MAX_HELD_POSES, MAX_NODE_DRIVES, physics
    use :: meshes, only: MAX_MORPHS
    use :: engine_world, only: animation_clip, animation_fade, animation_fade_length, animation_from, animation_from_time, &
        animation_time, morph_held, MORPH_FREE, link_child, link_node, link_offset, link_parent, &
        model_files, scene_entities
    use :: engine_world, only: MAX_EVENTS, event_count, event_entity, event_kind, event_kind_count, event_kinds
    use :: engine_world, only: MAX_NODE_MARKS, node_mark_free, node_mark_head, node_mark_hidden, node_mark_next, &
        node_mark_node, node_mark_used
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: drop_link, entity_pose, entity_weights, follow_nodes, node_world, event_kind_of, note_events
    public :: bind_node, clip_pose, drop_drives, follow_limbs, forget_pose, release_nodes, step_matrix
    public :: advance_held, free_pose, keep_pose, settle_under
    public :: conceals, concealed_nodes, forget_marks, mark_node, node_hidden
    public :: drop_reach, drop_reaches, find_reach, forget_reaches, reach_gap, set_reach, tidy_reaches, watch_reaches

    public :: set_partial_pose, partial_pose_root, guard_partial_carrier
    ! Nur gehaltene Teilposen haben eine Wurzel; neue und aufgerückte Halter werden ausdrücklich gesetzt.
    integer :: partial_root(MAX_HELD_POSES) = 0
    integer :: partial_carrier(MAX_HELD_POSES) = -1, partial_group(MAX_HELD_POSES) = 0

    public :: set_clip_boundary, clip_boundary
    ! Nur ausdrückliche Ablaufgrenzen belegen diesen Vorrat. Kennungen verhindern Vererbung bei neuen Entities.
    integer, allocatable :: boundary_owner(:)
    real(c_float), allocatable :: boundary_time(:)

    ! Was eine geführte Kette gerade tut (reach_gap): Es gibt sie nicht; sie führt; sie ruht, weil die Pose der
    ! Entity aus einem gehaltenen Stand kommt; sie ruht, weil ihr Ziel an ihr selbst hängt (Zirkel); ihr Ziel ist
    ! nicht zu finden (die Entity oder der Knoten fehlt).
    integer, parameter, public :: REACH_NONE = 0, REACH_LEADS = 1, REACH_HELD = 2, REACH_CIRCLE = 3, REACH_LOST = 4
    ! So tief folgt die Rechnung Zielen an anderen Figuren: Die Pose der anderen zählt samt deren Führungen, die
    ! Posen, die diese wiederum brauchen, ohne. Zwei Figuren, die einander die Hand reichen, enden so, statt sich
    ! endlos aufeinander zu berufen.
    integer, parameter :: REACH_DEPTH = 2

contains

    ! Begrenzt den Grundablauf auf diesen Zeitpunkt; seconds < 0 nimmt die Angabe zurück. Der ursprüngliche
    ! Takt bleibt erhalten, damit limb beim Übergang den Schwung aus zwei Ablaufposen bestimmt.
    subroutine set_clip_boundary(entity, seconds)
        integer, intent(in) :: entity
        real(c_float), intent(in) :: seconds

        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        if (.not. allocated(boundary_owner)) then
            if (seconds < 0.0_c_float) return
            allocate (boundary_owner(0:ENTITY_CAPACITY - 1), boundary_time(0:ENTITY_CAPACITY - 1))
            boundary_owner = -1
            boundary_time = -1.0_c_float
        end if
        boundary_owner(entity) = scene_entities%handle_of(entity)
        boundary_time(entity) = seconds
    end subroutine set_clip_boundary

    ! -1 ohne Angabe. Ohne neuen Auftrag wird weder Speicher angelegt noch der bisherige Zeitweg geändert.
    function clip_boundary(entity) result(seconds)
        integer, intent(in) :: entity
        real(c_float) :: seconds

        seconds = -1.0_c_float
        if (.not. allocated(boundary_owner)) return
        if (entity < 0 .or. entity >= size(boundary_owner)) return
        if (boundary_owner(entity) == scene_entities%handle_of(entity)) seconds = boundary_time(entity)
    end function clip_boundary

    ! Ob der Knoten node (ab 1) der Entity entity (ab 0) selbst ausgeblendet ist: nach ihrem Eintrag, sonst nach
    ! der Vorgabe der Datei. Seine Elternknoten zählen hier nicht (dafür concealed_nodes).
    pure function node_hidden(entity, skeleton, node) result(hidden)
        integer, intent(in) :: entity, node
        type(rig), intent(in) :: skeleton
        logical :: hidden

        integer :: mark

        hidden = .false.
        if (allocated(skeleton%hidden)) hidden = skeleton%hidden(node)
        mark = node_mark_head(entity)
        do while (mark /= 0)
            if (node_mark_node(mark) == node) then
                hidden = node_mark_hidden(mark)
                return
            end if
            mark = node_mark_next(mark)
        end do
    end function node_hidden

    ! Ob bei der Entity entity (ab 0) überhaupt ein Knoten ausgeblendet sein kann; die billige Frage vorab.
    pure function conceals(entity, skeleton) result(possible)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        logical :: possible

        possible = node_mark_head(entity) /= 0 .or. allocated(skeleton%hidden)
    end function conceals

    ! Je Knoten des Gerüsts, ob er für die Entity entity (ab 0) nicht zu sehen ist: selbst ausgeblendet oder unter
    ! einem ausgeblendeten Knoten (Eltern stehen vor ihren Kindern). Schreibt nur in concealed; mehrere Aufrufe
    ! für verschiedene Entities dürfen gleichzeitig laufen.
    pure subroutine concealed_nodes(entity, skeleton, concealed)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        logical, intent(out) :: concealed(:)

        integer :: mark, k

        concealed = .false.
        if (allocated(skeleton%hidden)) then
            do k = 1, min(size(concealed), size(skeleton%hidden))
                concealed(k) = skeleton%hidden(k)
            end do
        end if
        mark = node_mark_head(entity)
        do while (mark /= 0)
            if (node_mark_node(mark) >= 1 .and. node_mark_node(mark) <= size(concealed)) then
                concealed(node_mark_node(mark)) = node_mark_hidden(mark)
            end if
            mark = node_mark_next(mark)
        end do
        do k = 1, min(size(concealed), size(skeleton%parent))
            if (skeleton%parent(k) < 1) cycle
            if (concealed(skeleton%parent(k))) concealed(k) = .true.
        end do
    end subroutine concealed_nodes

    ! Blendet den Knoten node (ab 1) der Entity entity (ab 0) aus oder ein. ok ist falsch, wenn kein Eintrag mehr
    ! frei ist. Wer nur die Vorgabe der Datei bestätigt, braucht keinen Eintrag.
    subroutine mark_node(entity, skeleton, node, hidden, ok)
        integer, intent(in) :: entity, node
        type(rig), intent(in) :: skeleton
        logical, intent(in) :: hidden
        logical, intent(out) :: ok

        integer :: mark
        logical :: given

        ok = .true.
        mark = node_mark_head(entity)
        do while (mark /= 0)
            if (node_mark_node(mark) == node) then
                node_mark_hidden(mark) = hidden
                return
            end if
            mark = node_mark_next(mark)
        end do
        given = .false.
        if (allocated(skeleton%hidden)) given = skeleton%hidden(node)
        if (given .eqv. hidden) return
        if (node_mark_free /= 0) then
            mark = node_mark_free
            node_mark_free = node_mark_next(mark)
        else if (node_mark_used < MAX_NODE_MARKS) then
            node_mark_used = node_mark_used + 1
            mark = node_mark_used
        else
            ok = .false.
            return
        end if
        node_mark_node(mark) = node
        node_mark_hidden(mark) = hidden
        node_mark_next(mark) = node_mark_head(entity)
        node_mark_head(entity) = mark
    end subroutine mark_node

    ! Die Entity entity (ab 0) hat danach keine Einträge mehr: Ihre Knoten sind zu sehen, wie die Datei es sagt.
    ! Auch für einen Platz aufzurufen, der neu vergeben wird, und wenn die Entity ein anderes Modell bekommt.
    subroutine forget_marks(entity)
        integer, intent(in) :: entity

        integer :: mark, following

        mark = node_mark_head(entity)
        do while (mark /= 0)
            following = node_mark_next(mark)
            node_mark_next(mark) = node_mark_free
            node_mark_free = mark
            mark = following
        end do
        node_mark_head(entity) = 0
    end subroutine forget_marks

    ! Nummer der Ereignisart mit diesem Namen (ab 1); ein neuer Name bekommt die nächste.
    function event_kind_of(name) result(kind)
        character(len=*), intent(in) :: name
        integer :: kind

        if (event_kinds%find(trim(name), kind)) return
        event_kind_count = event_kind_count + 1
        kind = event_kind_count
        call event_kinds%set(trim(name), kind)
    end function event_kind_of

    ! Meldet für die Entity entity (ab 0) die Ereignisse des Ablaufs track, die seine Zeit überschreitet, wenn sie von
    ! start um advance weiterläuft (siehe crossed_events). Ist die Liste voll, entfällt der Rest.
    subroutine note_events(entity, track, start, advance, looping, stop_time)
        integer, intent(in) :: entity
        type(clip), intent(in) :: track
        real(c_float), intent(in) :: start, advance
        logical, intent(in) :: looping
        real(c_float), intent(in), optional :: stop_time

        if (associated(track%shared)) then
            if (.not. allocated(track%shared%event_times)) return
            call note_times(entity, track, track%shared%event_times, start, advance, looping, stop_time=stop_time)
        else
            if (.not. allocated(track%event_times)) return
            call note_times(entity, track, track%event_times, start, advance, looping, stop_time=stop_time)
        end if
    end subroutine note_events

    ! Die Ereignisse eines Laufs in der vorgegebenen Liste (eigene oder geteilte).
    subroutine note_times(entity, track, times, start, advance, looping, stop_time)
        integer, intent(in) :: entity
        type(clip), intent(in) :: track
        real(c_float), intent(in), contiguous :: times(:)
        real(c_float), intent(in) :: start, advance
        logical, intent(in) :: looping
        real(c_float), intent(in), optional :: stop_time

        integer, parameter :: EVENTS_PER_TRACK = 16
        integer :: fired(EVENTS_PER_TRACK), count, missed
        logical :: laps_cut

        if (present(stop_time)) then
            call crossed_events(times, start, advance, min(stop_time, track%duration), &
                                .false., fired, count, missed, laps_cut)
        else
            call crossed_events(times, start, advance, track%duration, looping, fired, count, missed, laps_cut)
        end if
        call report_fired(entity, track, fired, count, missed, laps_cut)
    end subroutine note_times

    ! Trägt die gefundenen Ereignisse in die Liste des Schritts ein und meldet überschrittene Grenzen.
    subroutine report_fired(entity, track, fired, count, missed, laps_cut)
        integer, intent(in) :: entity, count, missed
        type(clip), intent(in) :: track
        integer, intent(in) :: fired(:)
        logical, intent(in) :: laps_cut

        character(len=NODE_NAME_LENGTH) :: no_names(0)

        if (associated(track%shared)) then
            if (allocated(track%shared%event_names)) then
                call report_names(entity, track%shared%event_names, fired, count, missed, laps_cut)
            else
                call report_names(entity, no_names, fired, count, missed, laps_cut)
            end if
        else if (allocated(track%event_names)) then
            call report_names(entity, track%event_names, fired, count, missed, laps_cut)
        else
            call report_names(entity, no_names, fired, count, missed, laps_cut)
        end if
    end subroutine report_fired

    subroutine report_names(entity, names, fired, count, missed, laps_cut)
        integer, intent(in) :: entity, count, missed
        character(len=*), intent(in), contiguous :: names(:)
        integer, intent(in) :: fired(:)
        logical, intent(in) :: laps_cut

        integer :: k

        call limit_miss("Ereignisse je Animationsspur", missed, size(fired))
        if (laps_cut) call limit_miss("Animationsrunden je Schritt", 1, 8)
        do k = 1, count
            if (event_count == MAX_EVENTS) then
                call limit_miss("Animationsereignisse je Schritt", count - k + 1, MAX_EVENTS)
                return
            end if
            event_count = event_count + 1
            event_entity(event_count) = scene_entities%handle_of(entity)
            if (size(names) >= fired(k)) then
                event_kind(event_count) = event_kind_of(names(fired(k)))
            else
                event_kind(event_count) = 0
            end if
        end do
    end subroutine report_names

    ! Matrizen aller Knoten der Entity entity (ab 0) im Raum ihres Modells, für ihren Stand in diesem Augenblick.
    ! Schreibt nur in local; mehrere Aufrufe für verschiedene Entities dürfen gleichzeitig laufen.
    ! Folgen Knoten der Entity anderen Entities (Gliedern), zählt deren Lage: ohne shown die des Schritts der
    ! Spiellogik, mit shown die des Bildes (die Matrizen aller Entities je Platz, gemischt zwischen dem Stand vor
    ! dem Schritt und dem danach; shown darf sich mit local nicht überschneiden).
    ! Zuletzt stellen sich die geführten Ketten der Entity (lead_pose); ohne solche ist die Pose Bit für Bit die der
    ! Abläufe. level sagt, für wen gerechnet wird (ohne: für die Entity selbst; siehe REACH_DEPTH).
    recursive subroutine entity_pose(entity, skeleton, local, shown, level)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: local(:, :, :)
        real(c_float), intent(in), optional :: shown(:, :, :)
        integer, intent(in), optional :: level

        integer :: holder, depth
        real(c_float) :: share

        depth = 0
        if (present(level)) depth = level
        holder = held_index(entity)
        if (holder > 0) then
            if (held_nodes(holder) == size(skeleton%parent)) then
                if (partial_root(holder) > 0) then
                    call partial_pose(entity, holder, skeleton, local, shown)
                    call reset_skin_world(skeleton, local)
                    return
                end if
                if (held_fade_length(holder) > 0.0_c_float) then
                    ! Auf dem Weg zurück zum Ablauf: weich aus dem gehaltenen Stand hinaus und in den Ablauf hinein.
                    share = min(held_fade(holder) / held_fade_length(holder), 1.0_c_float)
                    share = share * share * (3.0_c_float - 2.0_c_float * share)
                    call clip_pose(entity, skeleton, local, &
                                   held=held_local(:, :, held_first(holder) + 1:held_first(holder) + held_nodes(holder)), &
                                   arrived=share)
                    ! Die Führungen kommen mit dem Ablauf zurück.
                    if (reach_count > 0) call lead_pose(entity, skeleton, local, share, depth, shown)
                else
                    call limb_pose(entity, holder, skeleton, local, shown)
                end if
                call reset_skin_world(skeleton, local)
                return
            end if
        end if
        call clip_pose(entity, skeleton, local)
        if (reach_count > 0) call lead_pose(entity, skeleton, local, 1.0_c_float, depth, shown)
        call reset_skin_world(skeleton, local)
    end subroutine entity_pose

    ! Stellt in der Pose local der Entity entity (ab 0) ihre geführten Ketten, in der Reihenfolge ihres Anlegens:
    ! Eine spätere sieht, was eine frühere gestellt hat (die zweite Hand greift nach etwas, das die erste trägt).
    ! scale verkürzt alle Gewichte (der Weg zurück aus einem gehaltenen Stand).
    recursive subroutine lead_pose(entity, skeleton, local, scale, depth, shown)
        integer, intent(in) :: entity, depth
        type(rig), intent(in) :: skeleton
        real(c_float), intent(inout) :: local(:, :, :)
        real(c_float), intent(in) :: scale
        real(c_float), intent(in), optional :: shown(:, :, :)

        real(c_float) :: goal(4, 4), axes(3, 3), weight
        integer :: entry, state, axis

        if (depth >= REACH_DEPTH) return
        entry = reach_head(entity)
        do while (entry /= 0)
            weight = reach_weight(entry) * scale
            if (weight > 0.0_c_float) then
                call reach_goal(entity, skeleton, entry, local, depth, goal, state, shown)
                if (state == REACH_LEADS) then
                    do axis = 1, 3
                        axes(:, axis) = goal(1:3, axis) / max(norm2(goal(1:3, axis)), 1.0e-12_c_float)
                    end do
                    call reach_chain(skeleton%parent, reach_root(entry), reach_middle(entry), reach_tip(entry), goal(1:3, 4), &
                                     weight, local, reach_pole(:, entry), reach_softness(entry), axes, reach_facing(entry))
                end if
            end if
            entry = reach_next(entry)
        end do
    end subroutine lead_pose

    ! Die Lage des Ziels der geführten Kette entry im Raum des Modells ihrer Entity entity (ab 0), deren Pose bis
    ! hierher local ist; state sagt, ob es sie gibt (REACH_LEADS) oder warum nicht.
    ! Ein Ziel an der Figur selbst oder an etwas, das an einem ihrer Knoten hängt, kommt aus local, ohne den Umweg
    ! über die Welt: genau, im Bild wie im Schritt. Liegt dieser Knoten in der Kette oder unter ihr, bewegte die
    ! Kette ihr eigenes Ziel: REACH_CIRCLE. Ein Ziel an einem Knoten einer anderen Figur kommt aus deren Pose in
    ! diesem Augenblick; sonst zählt die Lage der Entity des Ziels (mit shown die des Bildes).
    recursive subroutine reach_goal(entity, skeleton, entry, local, depth, goal, state, shown)
        integer, intent(in) :: entity, entry, depth
        type(rig), intent(in) :: skeleton
        real(c_float), intent(in) :: local(:, :, :)
        real(c_float), intent(out) :: goal(4, 4)
        integer, intent(out) :: state
        real(c_float), intent(in), optional :: shown(:, :, :)

        real(c_float) :: back(4, 4), base(4, 4), theirs(4, 4), figure(4, 4)
        integer :: aim, node, link, i, carrier
        logical :: found

        goal = 0.0_c_float
        state = REACH_LOST
        if (reach_target(entry) < 0) then
            call place_of(entity, .false., figure, shown)
            goal = matmul(inverse_affine(figure), reach_offset(:, :, entry))
            state = REACH_LEADS
            return
        end if
        aim = scene_entities%resolve(reach_target(entry))
        if (aim < 0) return
        node = reach_target_node(entry)
        if (aim == entity) then
            if (node > 0) then
                if (node > size(skeleton%parent)) return
                if (node_under(skeleton%parent, node, reach_root(entry))) then
                    state = REACH_CIRCLE
                    return
                end if
                goal = matmul(local(:, :, node), reach_offset(:, :, entry))
            else
                goal = reach_offset(:, :, entry)
            end if
            state = REACH_LEADS
            return
        end if
        link = 0
        do i = 1, link_count
            if (link_child(i) /= reach_target(entry)) cycle
            link = i
            exit
        end do
        carrier = -1
        if (link > 0) carrier = scene_entities%resolve(link_parent(link))
        if (carrier == entity) then
            if (link_node(link) > size(skeleton%parent)) return
            if (node_under(skeleton%parent, link_node(link), reach_root(entry))) then
                state = REACH_CIRCLE
                return
            end if
            base = matmul(local(:, :, link_node(link)), link_offset(:, :, link))
        else
            call place_of(entity, .false., figure, shown)
            back = inverse_affine(figure)
            found = .false.
            if (carrier >= 0) then
                call node_local(carrier, link_node(link), depth + 1, theirs, found, shown)
                if (found) then
                    call place_of(carrier, .false., figure, shown)
                    base = matmul(back, matmul(figure, matmul(theirs, link_offset(:, :, link))))
                end if
            end if
            if (.not. found) then
                call place_of(aim, .true., figure, shown)
                base = matmul(back, figure)
            end if
        end if
        if (node > 0) then
            call node_local(aim, node, depth + 1, theirs, found, shown)
            if (.not. found) return
            goal = matmul(base, matmul(theirs, reach_offset(:, :, entry)))
        else
            goal = matmul(base, reach_offset(:, :, entry))
        end if
        state = REACH_LEADS
    end subroutine reach_goal

    ! Die Matrix, mit der die Entity entity (ab 0) in der Welt steht: mit shown die des Bildes, sonst die des
    ! Schritts; spun nimmt im Schritt die Lage frei drehender Körper aus der Physik dazu (das Bild hat sie schon).
    ! Für die Entity eines Gerüsts ohne (so bringen node_world und das Bild ihre Pose in die Welt).
    ! Eine Subroutine, keine Funktion: Als Funktion in einem Ausdruck meldete der UB-Sanitizer das Weiterreichen
    ! eines nicht angegebenen shown.
    subroutine place_of(entity, spun, matrix, shown)
        integer, intent(in) :: entity
        logical, intent(in) :: spun
        real(c_float), intent(out) :: matrix(4, 4)
        real(c_float), intent(in), optional :: shown(:, :, :)

        logical :: pictured

        pictured = .false.
        if (present(shown)) pictured = entity + 1 <= size(shown, 3)
        if (pictured) then
            matrix = plain(shown(:, :, entity + 1))
        else if (spun) then
            matrix = step_matrix(entity)
        else
            matrix = scene_entities%world_matrix(entity + 1)
        end if
    end subroutine place_of

    ! Die Matrix des Knotens node (ab 1) der Entity other (ab 0) im Raum ihres Modells, in ihrer Pose dieses
    ! Augenblicks; found sagt, ob es Entity, Gerüst und Knoten gibt.
    recursive subroutine node_local(other, node, depth, matrix, found, shown)
        integer, intent(in) :: other, node, depth
        real(c_float), intent(out) :: matrix(4, 4)
        logical, intent(out) :: found
        real(c_float), intent(in), optional :: shown(:, :, :)

        matrix = 0.0_c_float
        found = .false.
        if (.not. scene_entities%is_alive(other)) return
        associate (theirs => model_files%loaded_model(scene_entities%model_of(other + 1)))
            if (.not. allocated(theirs%skeleton)) return
            if (node < 1 .or. node > size(theirs%skeleton%parent)) return
            call posed_node(other, theirs%skeleton, node, depth, matrix, shown)
            found = .true.
        end associate
    end subroutine node_local

    recursive subroutine posed_node(other, skeleton, node, depth, matrix, shown)
        integer, intent(in) :: other, node, depth
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: matrix(4, 4)
        real(c_float), intent(in), optional :: shown(:, :, :)

        real(c_float) :: pose(4, 4, size(skeleton%parent))

        call entity_pose(other, skeleton, pose, shown, depth)
        matrix = pose(:, :, node)
    end subroutine posed_node

    ! Der Eintrag der geführten Kette der Entity entity (ab 0) mit dem Endknoten tip, oder 0.
    pure function find_reach(entity, tip) result(entry)
        integer, intent(in) :: entity, tip
        integer :: entry

        entry = reach_head(entity)
        do while (entry /= 0)
            if (reach_tip(entry) == tip) return
            entry = reach_next(entry)
        end do
    end function find_reach

    ! Führt die Kette root, middle, tip der Entity entity (ab 0) an ein Ziel: die Entity mit der Kennung target
    ! (oder -1: ein Ort in der Welt), dort der Knoten target_node (oder 0: ihr eigener Raum), dort die Lage offset.
    ! Gibt es für tip schon eine Führung, bekommt sie Kette und Ziel neu und behält Gewicht, Polrichtung und das
    ! Übrige; eine neue beginnt mit Gewicht 1, ohne Polrichtung, ohne Drehung des Endes. entry ist ihr Eintrag oder
    ! 0, wenn kein Platz mehr ist. Der Aufrufer hat die Kette geprüft (chain_fits).
    subroutine set_reach(entity, root, middle, tip, target, target_node, offset, entry)
        integer, intent(in) :: entity, root, middle, tip, target, target_node
        real(c_float), intent(in) :: offset(4, 4)
        integer, intent(out) :: entry

        integer :: last

        entry = find_reach(entity, tip)
        if (entry == 0) then
            if (reach_free /= 0) then
                entry = reach_free
                reach_free = reach_next(entry)
            else if (reach_used < MAX_REACHES) then
                reach_used = reach_used + 1
                entry = reach_used
            else
                print '(a, i0, a)', "reach: kein Platz mehr für geführte Ketten (höchstens ", MAX_REACHES, ")"
                return
            end if
            reach_count = reach_count + 1
            reach_next(entry) = 0
            if (reach_head(entity) == 0) then
                reach_head(entity) = entry
            else
                last = reach_head(entity)
                do while (reach_next(last) /= 0)
                    last = reach_next(last)
                end do
                reach_next(last) = entry
            end if
            reach_owner(entry) = scene_entities%handle_of(entity)
            reach_slot(entry) = entity
            reach_weight(entry) = 1.0_c_float
            reach_facing(entry) = 0.0_c_float
            reach_softness(entry) = DEFAULT_SOFTNESS
            reach_pole(:, entry) = 0.0_c_float
            reach_shown(entry) = -1.0_c_float
        end if
        reach_root(entry) = root
        reach_middle(entry) = middle
        reach_tip(entry) = tip
        reach_target(entry) = target
        reach_target_node(entry) = target_node
        reach_offset(:, :, entry) = offset
    end subroutine set_reach

    ! Nimmt den Eintrag entry aus der Liste seiner Entity und gibt ihn frei.
    subroutine unlink_reach(entry)
        integer, intent(in) :: entry

        integer :: slot, before

        slot = reach_slot(entry)
        if (reach_head(slot) == entry) then
            reach_head(slot) = reach_next(entry)
        else
            before = reach_head(slot)
            do while (before /= 0)
                if (reach_next(before) == entry) exit
                before = reach_next(before)
            end do
            if (before /= 0) reach_next(before) = reach_next(entry)
        end if
        reach_owner(entry) = -1
        reach_target(entry) = -1
        reach_next(entry) = reach_free
        reach_free = entry
        reach_count = reach_count - 1
    end subroutine unlink_reach

    ! Löst die geführte Kette der Entity entity (ab 0) mit dem Endknoten tip, falls es sie gibt: Die Pose kommt dort
    ! wieder aus dem Ablauf.
    subroutine drop_reach(entity, tip)
        integer, intent(in) :: entity, tip

        integer :: entry

        entry = find_reach(entity, tip)
        if (entry /= 0) call unlink_reach(entry)
    end subroutine drop_reach

    ! Die Entity entity (ab 0) hat danach keine geführten Ketten mehr. Auch für einen Platz aufzurufen, der neu
    ! vergeben wird, und wenn die Entity ein anderes Modell bekommt.
    subroutine forget_reaches(entity)
        integer, intent(in) :: entity

        integer :: entry

        if (reach_count == 0) return
        do while (reach_head(entity) /= 0)
            ! Als Kopie: unlink_reach setzt reach_head neu.
            entry = reach_head(entity)
            call unlink_reach(entry)
        end do
    end subroutine forget_reaches

    ! Vor dem Entfernen der Entity entity (ab 0) und wenn sie ein anderes Modell bekommt: Ihre eigenen Ketten gehen
    ! mit ihr, und Ketten anderer, deren Ziel sie ist, lösen sich (mit nodes_only nur die, die einen ihrer Knoten
    ! nennen: Der gehörte zum alten Modell).
    subroutine drop_reaches(entity, nodes_only)
        integer, intent(in) :: entity
        logical, intent(in) :: nodes_only

        integer :: handle, entry

        if (reach_count == 0) return
        call forget_reaches(entity)
        handle = scene_entities%handle_of(entity)
        do entry = 1, reach_used
            if (reach_owner(entry) < 0 .or. reach_target(entry) /= handle) cycle
            if (nodes_only .and. reach_target_node(entry) == 0) cycle
            call unlink_reach(entry)
        end do
    end subroutine drop_reaches

    ! Einmal je Schritt: Ketten, deren Entity oder Ziel es nicht mehr gibt (verschwunden ohne Abmelden, als Kind
    ! einer entfernten Entity), lösen sich.
    subroutine tidy_reaches()
        integer :: entry

        if (reach_count == 0) return
        do entry = 1, reach_used
            if (reach_owner(entry) < 0) cycle
            if (scene_entities%resolve(reach_owner(entry)) /= reach_slot(entry)) then
                call unlink_reach(entry)
            else if (reach_target(entry) >= 0) then
                if (scene_entities%resolve(reach_target(entry)) < 0) call unlink_reach(entry)
            end if
        end do
    end subroutine tidy_reaches

    ! Ein Werkzeug für Prüfungen, nach dem Zusammenstellen eines Bildes (die Posen sind gerechnet, das Angehängte
    ! sitzt an seinen Knoten): misst je geführter Kette, wie weit ihr Ende in den Matrizen dieses Bildes vom Ziel
    ! liegt, und merkt sich den größten Abstand seit der letzten Frage (reach_shown). Mit Absicht ein zweiter Weg
    ! neben reach_goal: Hier zählt, was gezeichnet wird. Ketten, deren Figur oder Ziel in diesem Bild keine Pose
    ! hat (nicht im Bild), bleiben aus.
    subroutine watch_reaches(slots)
        integer, intent(in) :: slots

        real(c_float) :: frame(4, 4), point(3)
        integer :: entry, owner, aim, node

        do entry = 1, reach_used
            if (reach_owner(entry) < 0) cycle
            owner = reach_slot(entry)
            if (owner >= slots) cycle
            if (pose_stamp(owner) /= frame_stamp .or. pose_slot(owner) < 0) cycle
            if (reach_target(entry) < 0) then
                point = reach_offset(1:3, 4, entry)
            else
                aim = scene_entities%resolve(reach_target(entry))
                if (aim < 0 .or. aim >= slots) cycle
                node = reach_target_node(entry)
                if (node > 0) then
                    if (pose_stamp(aim) /= frame_stamp .or. pose_slot(aim) < 0) cycle
                    frame = matrices(:, :, pose_slot(aim) + node)
                else
                    frame = matrices(:, :, aim + 1)
                end if
                point = matmul(frame(1:3, 1:3), reach_offset(1:3, 4, entry)) + frame(1:3, 4)
            end if
            reach_shown(entry) = max(reach_shown(entry), norm2(matrices(1:3, 4, pose_slot(owner) + reach_tip(entry)) - point))
        end do
    end subroutine watch_reaches

    ! Was die geführte Kette entry der Entity entity (ab 0) in diesem Schritt tut (state) und wie weit ihr Ende vom
    ! Ziel liegt (gap, in der Welt; -1, wenn sie nicht führt). Gemessen an der fertigen Pose.
    subroutine reach_gap(entity, skeleton, entry, gap, state)
        integer, intent(in) :: entity, entry
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: gap
        integer, intent(out) :: state

        real(c_float), allocatable :: local(:, :, :)
        real(c_float) :: goal(4, 4), figure(4, 4), apart(3)
        integer :: holder

        gap = -1.0_c_float
        state = REACH_LOST
        if (reach_tip(entry) > size(skeleton%parent)) return
        holder = held_index(entity)
        if (holder > 0) then
            if (held_nodes(holder) == size(skeleton%parent) .and. held_fade_length(holder) <= 0.0_c_float) then
                state = REACH_HELD
                return
            end if
        end if
        allocate (local(4, 4, size(skeleton%parent)))
        call entity_pose(entity, skeleton, local)
        call reach_goal(entity, skeleton, entry, local, 0, goal, state)
        if (state /= REACH_LEADS) return
        figure = scene_entities%world_matrix(entity + 1)
        apart = matmul(figure(1:3, 1:3), local(1:3, 4, reach_tip(entry)) - goal(1:3, 4))
        gap = norm2(apart)
    end subroutine reach_gap

    ! Die Pose der Entity entity (ab 0) allein aus ihren Bewegungsabläufen, auch wenn sie einen gehaltenen Stand
    ! hat; mit time zu dieser Zeit ihres Grundablaufs statt zur jetzigen (für die Pose einen Schritt zuvor, aus
    ! der ein neues Glied seine Geschwindigkeit bekommt). Mit held und arrived kommt sie zum Anteil 1 - arrived noch
    ! aus diesem gehaltenen Stand (siehe pose_matrices).
    subroutine clip_pose(entity, skeleton, local, time, held, arrived)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: local(:, :, :)
        real(c_float), intent(in), optional :: time
        real(c_float), intent(in), optional :: held(:, :, :), arrived

        real(c_float) :: share, now
        integer :: program

        now = animation_time(entity)
        if (present(time)) now = time
        ! Mit eigenem Mischprogramm (mix-program) kommt die Pose daraus; time gilt dann nicht.
        program = mix_slot(entity)
        if (program > 0) then
            call program_pose(program, skeleton, local, source=held, source_share=arrived)
            return
        end if
        ! Sonst wird der Stand von play ein Programm (play_pose), das derselbe Kern rechnet.
        if (animation_fade(entity) < animation_fade_length(entity)) then
            ! Mitten im Überblenden: weich hinein und hinaus statt gleichmäßig.
            share = animation_fade(entity) / animation_fade_length(entity)
            share = share * share * (3.0_c_float - 2.0_c_float * share)
            call play_pose(skeleton, animation_clip(entity), now, local, animation_from(entity), &
                           animation_from_time(entity), share, source=held, source_share=arrived)
        else
            call play_pose(skeleton, animation_clip(entity), now, local, source=held, source_share=arrived)
        end if
    end subroutine clip_pose

    ! Die Pose einer Entity mit gehaltenem Stand (holder): Knoten mit Glied nehmen dessen Lage an, die übrigen
    ! folgen ihrem Elternknoten mit der gehaltenen Lage (held_pose). Ein Glied, das es nicht mehr gibt, zählt nicht.
    pure subroutine limb_pose(entity, holder, skeleton, local, shown, relative)
        integer, intent(in) :: entity, holder
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: local(:, :, :)
        real(c_float), intent(in), optional :: shown(:, :, :)

        real(c_float), intent(in), optional :: relative(:, :, :)

        real(c_float) :: figure(4, 4), limbs(4, 4, held_driven(holder)), offsets(4, 4, held_driven(holder))
        integer :: driven(held_driven(holder)), count, i, limb
        logical :: pictured

        ! Die Matrix der Entity ist die, mit der die Aufrufer die Pose in die Welt bringen: im Bild ihre gemischte,
        ! sonst die aus Ort, Drehung und Größe.
        pictured = .false.
        if (present(shown)) pictured = entity + 1 <= size(shown, 3)
        if (pictured) then
            figure = plain(shown(:, :, entity + 1))
        else
            figure = scene_entities%world_matrix(entity + 1)
        end if
        count = 0
        if (size(driven) > 0) then
            do i = 1, drive_count
                if (drive_owner(i) /= held_owner(holder)) cycle
                limb = scene_entities%resolve(drive_limb(i))
                if (limb < 0 .or. drive_node(i) > size(skeleton%parent)) cycle
                count = count + 1
                driven(count) = drive_node(i)
                offsets(:, :, count) = drive_offset(:, :, i)
                pictured = .false.
                if (present(shown)) pictured = limb + 1 <= size(shown, 3)
                if (pictured) then
                    limbs(:, :, count) = plain(shown(:, :, limb + 1))
                else
                    limbs(:, :, count) = step_matrix(limb)
                end if
                if (count == size(driven)) exit
            end do
        end if
        if (present(relative)) then
            call held_pose(skeleton, relative, figure, driven(:count), limbs(:, :, :count), offsets(:, :, :count), local)
        else
            call held_pose(skeleton, held_local(:, :, held_first(holder) + 1:held_first(holder) + held_nodes(holder)), figure, &
                           driven(:count), limbs(:, :, :count), offsets(:, :, :count), local)
        end if
    end subroutine limb_pose

    ! Teilpose: außerhalb der Wurzel bleibt die laufende Animation exakt erhalten. Innerhalb folgen nur
    ! gebundene Knoten Körpern; ungebundene Nachfahren behalten ihre animierte relative Lage.
    subroutine partial_pose(entity, holder, skeleton, local, shown)
        integer, intent(in) :: entity, holder
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: local(:, :, :)
        real(c_float), intent(in), optional :: shown(:, :, :)
        real(c_float) :: animated(4, 4, size(skeleton%parent)), relative(4, 4, size(skeleton%parent)), share
        integer :: node

        call clip_pose(entity, skeleton, animated)
        if (held_fade_length(holder) > 0.0_c_float .or. held_driven(holder) == 0) then
            ! Zwischen release_nodes und free_pose bleibt die gerade festgehaltene Teilpose erhalten.
            share = 0.0_c_float
            if (held_fade_length(holder) > 0.0_c_float) then
                share = min(held_fade(holder) / held_fade_length(holder), 1.0_c_float)
                share = share * share * (3.0_c_float - 2.0_c_float * share)
            end if
            call hold_pose(skeleton, animated, relative)
            do node = 1, size(skeleton%parent)
                if (node_under(skeleton%parent, node, partial_root(holder))) &
                    relative(:, :, node) = held_local(:, :, held_first(holder) + node)
            end do
            call clip_pose(entity, skeleton, local, held=relative, arrived=share)
        else
            call hold_pose(skeleton, animated, relative)
            ! limb_pose benutzt hier die laufenden relativen Lagen statt des festgehaltenen Stands.
            call limb_pose(entity, holder, skeleton, local, shown, relative)
        end if
        do node = 1, size(skeleton%parent)
            if (.not. node_under(skeleton%parent, node, partial_root(holder))) local(:, :, node) = animated(:, :, node)
        end do
    end subroutine partial_pose

    ! root=0 macht aus einer Teilpose eine ganze gehaltene Pose, ohne deren augenblickliche Lage zu ändern.
    subroutine set_partial_pose(entity, skeleton, root, ok)
        integer, intent(in) :: entity, root
        type(rig), intent(in) :: skeleton
        logical, intent(out) :: ok
        integer :: holder

        call keep_pose(entity, skeleton, holder)
        ok = holder > 0
        if (ok) then
            if (root == 0) call unguard_partial_carrier(holder)
            partial_root(holder) = root
        end if
    end subroutine set_partial_pose

    ! Die eigene Spielfigurkapsel darf den Ausschlag nicht zurück in die Füße übertragen. Ihre Gruppe
    ! gilt danach wieder wie vorher; nur während der Teilpose gehört sie zur Gruppe der Teilkörper.
    subroutine guard_partial_carrier(entity, group)
        integer, intent(in) :: entity, group
        integer :: holder, slot, parent, climbs

        holder = held_index(entity)
        if (holder == 0 .or. group <= 0) return
        if (partial_carrier(holder) >= 0) return
        slot = entity + 1
        do climbs = 1, 8
            if (physics%character(slot)) then
                partial_carrier(holder) = scene_entities%handle_of(slot - 1)
                partial_group(holder) = physics%clique(slot)
                call physics%set_group(slot, group)
                return
            end if
            parent = scene_entities%parent_of(slot)
            if (parent == 0) return
            slot = parent
        end do
    end subroutine guard_partial_carrier

    subroutine unguard_partial_carrier(holder)
        integer, intent(in) :: holder
        integer :: carrier

        if (partial_carrier(holder) < 0) return
        carrier = scene_entities%resolve(partial_carrier(holder))
        if (carrier >= 0) call physics%set_group(carrier + 1, partial_group(holder))
        partial_carrier(holder) = -1
    end subroutine unguard_partial_carrier

    integer function partial_pose_root(entity) result(root)
        integer, intent(in) :: entity
        root = 0
        if (held_index(entity) > 0) root = partial_root(held_index(entity))
    end function partial_pose_root

    ! Eine Matrix des Bildes ohne die Kennzeichen, die ihre letzte Zeile für den Shader trägt.
    pure function plain(matrix) result(clean)
        real(c_float), intent(in) :: matrix(4, 4)
        real(c_float) :: clean(4, 4)

        clean = matrix
        clean(4, :) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    end function plain

    ! Die Matrix der Entity entity (ab 0) in der Welt für den Stand dieses Schritts, samt der Lage, die ein frei
    ! drehender oder rollender Körper aus der Physik bekommt (wie das Bild sie vor die Drehung der Entity setzt).
    pure function step_matrix(entity) result(matrix)
        integer, intent(in) :: entity
        real(c_float) :: matrix(4, 4)

        real(c_float) :: spin(4, 4)

        matrix = scene_entities%world_matrix(entity + 1)
        if (.not. allocated(physics%kind)) return
        if (.not. (physics%rolls(entity + 1) .or. physics%turns(entity + 1))) return
        spin = quaternion_matrix(physics%spin(:, entity + 1))
        matrix(1:3, 1:3) = matmul(spin(1:3, 1:3), matrix(1:3, 1:3))
    end function step_matrix

    ! Hält die Pose fest, die die Entity entity (ab 0, mit dem Gerüst skeleton) in diesem Schritt hat: als Lage
    ! jedes Knotens gegenüber seinem Elternknoten. Legt den Platz dafür an, wenn sie noch keinen hat; holder ist
    ! danach ihr Stand oder 0, wenn kein Platz mehr ist.
    subroutine keep_pose(entity, skeleton, holder)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        integer, intent(out) :: holder

        real(c_float), allocatable :: local(:, :, :)
        integer :: nodes

        nodes = size(skeleton%parent)
        allocate (local(4, 4, nodes))
        call entity_pose(entity, skeleton, local)
        holder = held_index(entity)
        if (holder > 0) then
            ! Ein Stand für ein anderes Gerüst (das Modell wurde getauscht) gilt nicht mehr.
            if (held_nodes(holder) /= nodes) then
                call forget_pose(entity)
                holder = 0
            end if
        end if
        if (holder == 0) then
            if (held_count == MAX_HELD_POSES .or. held_used + nodes > HELD_NODE_CAPACITY) then
                print '(a, i0, a, i0, a)', "drive_node: kein Platz mehr für gehaltene Posen (höchstens ", MAX_HELD_POSES, &
                    " Entities und ", HELD_NODE_CAPACITY, " Knoten)"
                return
            end if
            held_count = held_count + 1
            holder = held_count
            held_owner(holder) = scene_entities%handle_of(entity)
            held_slot(holder) = entity
            held_first(holder) = held_used
            held_nodes(holder) = nodes
            held_driven(holder) = 0
            partial_root(holder) = 0
            partial_carrier(holder) = -1
            partial_group(holder) = 0
            held_used = held_used + nodes
            held_index(entity) = holder
        end if
        call hold_pose(skeleton, local, held_local(:, :, held_first(holder) + 1:held_first(holder) + nodes))
        ! Ein neu festgehaltener Stand steht; war die Pose auf dem Weg zurück zum Ablauf, endet das hier.
        held_fade(holder) = 0.0_c_float
        held_fade_length(holder) = 0.0_c_float
    end subroutine keep_pose

    ! Gibt den gehaltenen Stand der Entity entity (ab 0, mit dem Gerüst skeleton) frei: Über seconds Sekunden geht
    ! ihre Pose von ihm in ihren Bewegungsablauf über, danach kommt sie wieder ganz aus dem Ablauf (mit seconds 0
    ! sofort). Knoten, die noch Gliedern folgen, werden vorher gelöst; die Pose dieses Schritts ist der Anfang.
    subroutine free_pose(entity, skeleton, seconds)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        real(c_float), intent(in) :: seconds

        integer :: holder

        if (held_index(entity) == 0) return
        ! Hält dabei die Pose von jetzt fest, auch die Mitte eines früheren Übergangs.
        call release_nodes(entity, skeleton, 0)
        if (seconds <= 0.0_c_float) then
            call forget_pose(entity)
            return
        end if
        holder = held_index(entity)
        call unguard_partial_carrier(holder)
        held_fade(holder) = 0.0_c_float
        held_fade_length(holder) = seconds
    end subroutine free_pose

    ! Einmal je Bild mit dessen Zeit: Stände, die in den Ablauf übergehen, rücken um dt weiter; wer angekommen ist,
    ! gibt seinen Stand zurück.
    subroutine advance_held(dt)
        real(c_float), intent(in) :: dt

        integer :: holder

        holder = 1
        do while (holder <= held_count)
            if (held_fade_length(holder) > 0.0_c_float) then
                held_fade(holder) = held_fade(holder) + dt
                if (held_fade(holder) >= held_fade_length(holder)) then
                    ! Die dahinter rücken auf: derselbe Platz noch einmal.
                    call forget_holder(holder)
                    cycle
                end if
            end if
            holder = holder + 1
        end do
    end subroutine advance_held

    ! Stellt die Entity entity (ab 0) an den Ort position, um die Hochachse auf yaw gedreht, ohne dass sich ihre
    ! gehaltene Pose in der Welt rührt: Die Knoten ohne Elternknoten nehmen den Versatz auf. Knoten, die Gliedern
    ! folgen, hängen ohnehin nicht an der Lage der Entity. Ohne gehaltenen Stand wird sie nur versetzt.
    subroutine settle_under(entity, skeleton, position, yaw)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        real(c_float), intent(in) :: position(3), yaw

        real(c_float) :: shift(4, 4)
        integer :: holder, node, place

        shift = scene_entities%world_matrix(entity + 1)
        call scene_entities%stand_at(entity, position, yaw)
        shift = matmul(inverse_affine(scene_entities%world_matrix(entity + 1)), shift)
        holder = held_index(entity)
        if (holder == 0) return
        if (held_nodes(holder) /= size(skeleton%parent)) return
        do node = 1, held_nodes(holder)
            if (skeleton%parent(node) > 0) cycle
            place = held_first(holder) + node
            held_local(:, :, place) = matmul(shift, held_local(:, :, place))
        end do
    end subroutine settle_under

    ! Die Entity entity (ab 0) hat danach keinen gehaltenen Stand und keine geführten Knoten mehr: Ihre Pose kommt
    ! wieder aus ihrem Ablauf. Auch für einen Platz aufzurufen, der neu vergeben wird.
    subroutine forget_pose(entity)
        integer, intent(in) :: entity

        integer :: holder

        call set_clip_boundary(entity, -1.0_c_float)
        ! Als Kopie: forget_holder setzt held_index zurück.
        holder = held_index(entity)
        if (holder > 0) call forget_holder(holder)
    end subroutine forget_pose

    ! Gibt den gehaltenen Stand mit der Nummer holder zurück, samt den Einträgen geführter Knoten seiner Entity;
    ! die Stände dahinter rücken auf.
    subroutine forget_holder(holder)
        integer, intent(in) :: holder

        integer :: i, kept, first, nodes

        call unguard_partial_carrier(holder)
        kept = 0
        do i = 1, drive_count
            if (drive_owner(i) == held_owner(holder)) cycle
            kept = kept + 1
            call move_drive(i, kept)
        end do
        drive_count = kept
        first = held_first(holder)
        nodes = held_nodes(holder)
        held_local(:, :, first + 1:held_used - nodes) = held_local(:, :, first + nodes + 1:held_used)
        held_used = held_used - nodes
        held_index(held_slot(holder)) = 0
        do i = holder, held_count - 1
            partial_carrier(i) = partial_carrier(i + 1)
            partial_group(i) = partial_group(i + 1)
            partial_root(i) = partial_root(i + 1)
            held_owner(i) = held_owner(i + 1)
            held_slot(i) = held_slot(i + 1)
            held_first(i) = held_first(i + 1) - nodes
            held_nodes(i) = held_nodes(i + 1)
            held_driven(i) = held_driven(i + 1)
            held_fade(i) = held_fade(i + 1)
            held_fade_length(i) = held_fade_length(i + 1)
            held_index(held_slot(i)) = i
        end do
        held_count = held_count - 1
    end subroutine forget_holder

    ! Kopiert den Eintrag from der geführten Knoten an die Stelle to.
    subroutine move_drive(from, to)
        integer, intent(in) :: from, to

        if (from == to) return
        drive_owner(to) = drive_owner(from)
        drive_limb(to) = drive_limb(from)
        drive_node(to) = drive_node(from)
        drive_offset(:, :, to) = drive_offset(:, :, from)
    end subroutine move_drive

    ! Der Knoten node im Gerüst skeleton der Entity entity (ab 0) folgt von nun an der Entity limb (ab 0): Er behält
    ! seine jetzige Lage gegenüber limb. Folgte er schon einer anderen, gilt die neue. Beim ersten Knoten einer
    ! Entity wird ihre Pose aus dem Ablauf festgehalten; alle Knoten ohne Glied bleiben von da an, wie sie zu ihrem
    ! Elternknoten stehen. ok ist falsch, wenn kein Platz mehr ist.
    subroutine bind_node(entity, skeleton, node, limb, ok)
        integer, intent(in) :: entity, node, limb
        type(rig), intent(in) :: skeleton
        logical, intent(out) :: ok

        real(c_float), allocatable :: local(:, :, :)
        real(c_float) :: offset(4, 4)
        integer :: holder, i, entry

        ok = .false.
        if (node < 1 .or. node > size(skeleton%parent) .or. entity == limb) return
        ! Wo der Knoten jetzt in der Welt ist, gegenüber dem Glied.
        allocate (local(4, 4, size(skeleton%parent)))
        call entity_pose(entity, skeleton, local)
        offset = matmul(inverse_affine(step_matrix(limb)), matmul(scene_entities%world_matrix(entity + 1), local(:, :, node)))
        call keep_pose(entity, skeleton, holder)
        if (holder == 0) return
        entry = 0
        do i = 1, drive_count
            if (drive_owner(i) == held_owner(holder) .and. drive_node(i) == node) entry = i
        end do
        if (entry == 0) then
            if (drive_count == MAX_NODE_DRIVES) then
                print '(a, i0, a)', "drive_node: kein Platz mehr (höchstens ", MAX_NODE_DRIVES, ")"
                return
            end if
            drive_count = drive_count + 1
            entry = drive_count
            held_driven(holder) = held_driven(holder) + 1
        end if
        drive_owner(entry) = held_owner(holder)
        drive_limb(entry) = scene_entities%handle_of(limb)
        drive_node(entry) = node
        drive_offset(:, :, entry) = offset
        ok = .true.
    end subroutine bind_node

    ! Löst den Knoten node der Entity entity (ab 0) von seinem Glied, oder mit node 0 alle ihre Knoten. Die Pose
    ! bleibt stehen, wie sie in diesem Schritt ist.
    subroutine release_nodes(entity, skeleton, node)
        integer, intent(in) :: entity, node
        type(rig), intent(in) :: skeleton

        integer :: holder, i, kept

        holder = held_index(entity)
        if (holder == 0) return
        ! Erst den Stand von jetzt festhalten, solange die Glieder noch zählen.
        call keep_pose(entity, skeleton, holder)
        if (holder == 0) return
        kept = 0
        do i = 1, drive_count
            if (drive_owner(i) == held_owner(holder) .and. (node == 0 .or. drive_node(i) == node)) then
                held_driven(holder) = held_driven(holder) - 1
                cycle
            end if
            kept = kept + 1
            call move_drive(i, kept)
        end do
        drive_count = kept
    end subroutine release_nodes

    ! Vor dem Entfernen der Entity entity (ab 0): Knoten, die ihr folgten, bleiben stehen, wo sie sind, und ihr
    ! eigener gehaltener Stand samt ihren geführten Knoten geht mit ihr.
    subroutine drop_drives(entity)
        integer, intent(in) :: entity

        integer :: handle, i, k, owner, holder

        if (drive_count == 0 .and. held_count == 0) return
        handle = scene_entities%handle_of(entity)
        i = 1
        do while (i <= drive_count)
            if (drive_limb(i) == handle) then
                owner = scene_entities%resolve(drive_owner(i))
                if (owner >= 0 .and. owner /= entity) then
                    associate (shown => model_files%loaded_model(scene_entities%model_of(owner + 1)))
                        if (allocated(shown%skeleton)) call keep_pose(owner, shown%skeleton, holder)
                    end associate
                end if
                holder = 0
                if (owner >= 0) holder = held_index(owner)
                if (holder > 0) held_driven(holder) = held_driven(holder) - 1
                drive_count = drive_count - 1
                do k = i, drive_count
                    call move_drive(k + 1, k)
                end do
            else
                i = i + 1
            end if
        end do
        call forget_pose(entity)
    end subroutine drop_drives

    ! Einmal je Schritt nach dem Bewegen der Körper: Jede Entity, deren Knoten Gliedern folgen, nimmt den Ort ihres
    ! ersten Glieds an (ihre Drehung bleibt), damit Sichtbarkeit und ihr Ort für Skripte stimmen. Einträge, deren
    ! Entity oder Glied es nicht mehr gibt, und Stände ohne Entity entfallen.
    subroutine follow_limbs()
        logical :: placed(MAX_HELD_POSES)
        integer :: i, kept, owner, limb, holder

        if (held_count == 0) return
        kept = 0
        placed(:held_count) = .false.
        do i = 1, drive_count
            owner = scene_entities%resolve(drive_owner(i))
            limb = scene_entities%resolve(drive_limb(i))
            holder = 0
            if (owner >= 0) holder = held_index(owner)
            if (holder == 0) cycle
            if (limb < 0) then
                held_driven(holder) = held_driven(holder) - 1
                cycle
            end if
            kept = kept + 1
            call move_drive(i, kept)
            if (partial_root(holder) > 0) cycle
            if (placed(holder)) cycle
            placed(holder) = .true.
            call scene_entities%take_place(owner, limb)
        end do
        drive_count = kept
        ! Stände, deren Entity ohne Abmelden verschwunden ist (als Kind einer entfernten Entity).
        i = 1
        do while (i <= held_count)
            if (scene_entities%resolve(held_owner(i)) < 0) then
                call forget_holder(i)
            else
                i = i + 1
            end if
        end do
    end subroutine follow_limbs

    ! Gewichte der Verformungen der Entity entity (ab 0) in diesem Augenblick: aus ihrem Bewegungsablauf (samt
    ! Überblenden), und wo ein Skript eines festhält, dieses.
    pure subroutine entity_weights(entity, skeleton, weights)
        integer, intent(in) :: entity
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: weights(MAX_MORPHS)

        real(c_float) :: share

        if (animation_fade(entity) < animation_fade_length(entity)) then
            share = animation_fade(entity) / animation_fade_length(entity)
            share = share * share * (3.0_c_float - 2.0_c_float * share)
            call pose_weights(skeleton, animation_clip(entity), animation_time(entity), weights, animation_from(entity), &
                              animation_from_time(entity), share)
        else
            call pose_weights(skeleton, animation_clip(entity), animation_time(entity), weights)
        end if
        if (allocated(morph_held)) weights = merge(morph_held(:, entity), weights, morph_held(:, entity) > 0.5_c_float * MORPH_FREE)
    end subroutine entity_weights

    ! Die Matrix des Knotens node der Entity entity (ab 0) in der Welt; found sagt, ob es Entity, bewegtes Modell und
    ! Knoten gibt.
    subroutine node_world(entity, node, matrix, found)
        integer, intent(in) :: entity, node
        real(c_float), intent(out) :: matrix(4, 4)
        logical, intent(out) :: found

        real(c_float), allocatable :: local(:, :, :)

        matrix = 0.0_c_float
        found = .false.
        if (.not. scene_entities%is_alive(entity)) return
        associate (shown => model_files%loaded_model(scene_entities%model_of(entity + 1)))
            if (.not. allocated(shown%skeleton)) return
            if (node < 1 .or. node > size(shown%skeleton%parent)) return
            allocate (local(4, 4, size(shown%skeleton%parent)))
            call entity_pose(entity, shown%skeleton, local)
            matrix = matmul(scene_entities%world_matrix(entity + 1), local(:, :, node))
            found = .true.
        end associate
    end subroutine node_world

    ! Löst die Bindung der Entity mit der Kennung child an einen Knoten, falls sie eine hat.
    subroutine drop_link(child)
        integer, intent(in) :: child

        integer :: i

        do i = 1, link_count
            if (link_child(i) /= child) cycle
            link_child(i:link_count - 1) = link_child(i + 1:link_count)
            link_parent(i:link_count - 1) = link_parent(i + 1:link_count)
            link_node(i:link_count - 1) = link_node(i + 1:link_count)
            link_offset(:, :, i:link_count - 1) = link_offset(:, :, i + 1:link_count)
            link_count = link_count - 1
            return
        end do
    end subroutine drop_link

    ! Einmal je Schritt, vor dem Nachführen angehängter Entities: Was an einem Knoten hängt, bekommt seine Lage
    ! gegenüber der Entity des Gerüsts aus deren Pose. Bindungen, deren Kind oder Eltern es nicht mehr gibt,
    ! entfallen.
    subroutine follow_nodes()
        real(c_float), allocatable :: local(:, :, :)
        integer :: i, kept, child, parent

        kept = 0
        do i = 1, link_count
            child = scene_entities%resolve(link_child(i))
            parent = scene_entities%resolve(link_parent(i))
            if (.not. scene_entities%is_alive(child) .or. .not. scene_entities%is_alive(parent)) cycle
            associate (shown => model_files%loaded_model(scene_entities%model_of(parent + 1)))
                if (.not. allocated(shown%skeleton)) cycle
                if (link_node(i) > size(shown%skeleton%parent)) cycle
                if (allocated(local)) then
                    if (size(local, 3) /= size(shown%skeleton%parent)) deallocate (local)
                end if
                if (.not. allocated(local)) allocate (local(4, 4, size(shown%skeleton%parent)))
                call entity_pose(parent, shown%skeleton, local)
                call scene_entities%set_attached_local(child, matmul(local(:, :, link_node(i)), link_offset(:, :, i)))
            end associate
            kept = kept + 1
            link_child(kept) = link_child(i)
            link_parent(kept) = link_parent(i)
            link_node(kept) = link_node(i)
            link_offset(:, :, kept) = link_offset(:, :, i)
        end do
        link_count = kept
    end subroutine follow_nodes

end module engine_poses
