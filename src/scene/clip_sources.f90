! Abläufe aus einer anderen Datei (einer Animationsbibliothek) auf das Gerüst eines Modells legen. Die Zuordnung
! geht über die Namen der Knochen: Drehungen und Größen übernimmt jeder Knochen, den es in beiden Gerüsten gibt; Orte
! nur für die Wurzel der Bewegung (den tiefsten gemeinsamen bewegten Vorfahren aller bewegten Knoten, die Hüfte trägt
! den Weg), mit positions=all für alle. So passen Abläufe auf Figuren mit anderen Knochenlängen und gleichen Namen.
! Ohne Gegenstück fällt ein Kanal weg und wird gemeldet.
!
! Der Kern ist rein (keine Datei, keine Engine): Ein Modultest baut Gerüste von Hand, der Modell-Cache reicht gelesene
! Gerüste herein.
module clip_sources
    use, intrinsic :: iso_c_binding, only: c_float
    use :: animation, only: clip, channel, rig, NODE_NAME_LENGTH, PATH_ROTATION, PATH_SCALE, PATH_TRANSLATION, PATH_WEIGHTS
    implicit none
    private

    public :: clip_report, clip_name_of, source_name_of, map_source, merge_source, source_motion_root

    ! So viele Namen merkt sich eine Meldung; der Rest zählt nur mit.
    integer, parameter :: NOTED_NAMES = 6
    ! Ab so vielen Grad Abweichung der Ruhelage in der Drehung meldet der Leser.
    real(c_float), parameter :: ROTATION_TOLERANCE = 0.017453292_c_float

    type :: clip_report
        integer :: clips = 0              ! übernommene Abläufe
        integer :: dropped_clips = 0      ! Abläufe ohne einen einzigen passenden Kanal
        integer :: channels = 0           ! übernommene Kanäle
        integer :: missing_nodes = 0      ! Knoten mit Kanälen, die das Modell nicht hat
        integer :: duplicate_nodes = 0    ! Namen, die im Modell oder unter den bewegten Knoten der Quelle mehrfach vorkommen
        integer :: rotation_offsets = 0   ! Knoten mit abweichender Ruhelage in der Drehung
        character(len=NODE_NAME_LENGTH) :: missing_names(NOTED_NAMES) = ""
        character(len=NODE_NAME_LENGTH) :: duplicate_names(NOTED_NAMES) = ""
        character(len=NODE_NAME_LENGTH) :: offset_names(NOTED_NAMES) = ""
        ! Ortsversätze (Zeilen offset/key der .clips) an Knoten, deren Ortskanal positions=root nicht übernimmt.
        integer :: lost_offsets = 0
        character(len=NODE_NAME_LENGTH) :: lost_names(NOTED_NAMES) = ""
    end type clip_report

contains

    ! Der Name einer Quelle aus ihrem Pfad: Dateiname ohne Ordner und Endung (assets/animations/mensch.glb → mensch).
    pure function source_name_of(path) result(name)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: name

        integer :: slash, dot, start

        slash = index(path, "/", back=.true.)
        start = slash + 1
        name = path(start:)
        dot = index(name, ".", back=.true.)
        if (dot > 0) name = name(:dot - 1)
    end function source_name_of

    ! Der Name eines übernommenen Ablaufs: <Quelle>/<Ablauf>, wie bibliothek/ablauf in Godot.
    pure function clip_name_of(source_name, name) result(full)
        character(len=*), intent(in) :: source_name, name
        character(len=:), allocatable :: full

        full = source_name // "/" // name
    end function clip_name_of

    ! Legt alle Abläufe von source auf target, benennt sie <source_name>/<Ablauf> und meldet, was nicht passt.
    ! positions_all: alle Ortskanäle übernehmen; sonst nur die der Wurzel der Bewegung. mapped bekommt die
    ! zugeordneten Abläufe mit eigenen Kanälen; der Aufrufer entscheidet, ob er sie kopiert (merge_source) oder als
    ! geteilte Abläufe in einen Vorrat legt (clip_library) und die Modelle nur darauf zeigen lässt.
    ! root (optional, ≥ 0) ist die Wurzel der Bewegung (source_motion_root, nach den Nachbesserungen der Quelle). Ein
    ! Kanal, den ein Versatz an einem bisher unbewegten Knoten aus der Ruhelage anlegt (from_rest), zählt dafür nicht
    ! (sonst verlöre jeder Ablauf der Bibliothek still den Ort der Hüfte); gespiegelte Abläufe zählen mit ihren
    ! Partnerknoten.
    subroutine map_source(source, target, source_name, positions_all, mapped, report, root)
        type(rig), intent(in) :: source
        type(rig), intent(in) :: target
        character(len=*), intent(in) :: source_name
        logical, intent(in) :: positions_all
        type(clip), allocatable, intent(out) :: mapped(:)
        type(clip_report), intent(out) :: report
        integer, intent(in), optional :: root

        integer, allocatable :: node_of(:)
        integer :: status(size(source%parent))
        logical :: used(size(source%parent))
        integer :: nodes, source_node, target_node, matches, clip_index, motion_root
        character(len=NODE_NAME_LENGTH), allocatable :: no_names(:)
        real(c_float) :: angle
        logical :: first

        report = clip_report()
        allocate (mapped(0))
        nodes = size(source%parent)
        if (nodes == 0) return
        if (.not. allocated(source%names)) return
        allocate (node_of(nodes))
        node_of = 0
        status = 0
        used = .false.
        ! Welche Knoten der Quelle überhaupt einen Kanal tragen.
        if (allocated(source%clips)) then
            do clip_index = 1, size(source%clips)
                if (.not. allocated(source%clips(clip_index)%channels)) cycle
                call mark_used(source%clips(clip_index)%channels, nodes, used)
            end do
        end if
        ! Die Wurzel der Bewegung: der tiefste gemeinsame bewegte Vorfahre aller bewegten Knoten (die Hüfte). Liegt
        ! die Bewegung unter einem unbewegten Behälter (etwa nur Kopf und Arm), gibt es keine Wurzel; dann bleiben
        ! alle Orte bei der Ruhelage des Modells, solange nicht positions=all gilt.
        motion_root = common_motion_root(source, used)
        if (present(root)) then
            if (root >= 0) motion_root = root
        end if
        ! Ein Modell ohne Gerüstnamen hat zu keinem Knoten ein Gegenstück; die Meldung bleibt dieselbe.
        if (.not. allocated(target%names)) then
            allocate (no_names(0))
            do source_node = 1, nodes
                if (.not. used(source_node)) cycle
                if (len_trim(source%names(source_node)) == 0) cycle
                status(source_node) = -1
                report%missing_nodes = report%missing_nodes + 1
                call note(report%missing_names, trim(source%names(source_node)))
            end do
        else
            do source_node = 1, nodes
                if (.not. used(source_node)) cycle
                if (len_trim(source%names(source_node)) == 0) cycle
                ! Tragen zwei bewegte Knoten der Quelle denselben Namen, träfen beide denselben Zielknoten (welcher
                ! Kanal gilt, hinge an der Folge der Kanäle): Beide fallen weg, gemeldet wie ein doppelter Zielname
                ! (einmal je Name, beim ersten).
                call used_twins(source%names, used, source_node, matches, first)
                if (matches > 1) then
                    status(source_node) = -2
                    if (first) then
                        report%duplicate_nodes = report%duplicate_nodes + 1
                        call note(report%duplicate_names, trim(source%names(source_node)))
                    end if
                    cycle
                end if
                call match_node(target%names, source%names(source_node), target_node, matches)
                if (matches == 0) then
                    status(source_node) = -1
                    report%missing_nodes = report%missing_nodes + 1
                    call note(report%missing_names, trim(source%names(source_node)))
                else if (matches > 1) then
                    status(source_node) = -2
                    report%duplicate_nodes = report%duplicate_nodes + 1
                    call note(report%duplicate_names, trim(source%names(source_node)))
                else
                    status(source_node) = 1
                    node_of(source_node) = target_node
                    if (allocated(source%rotation) .and. allocated(target%rotation)) then
                        call rotation_offset(source%rotation(:, source_node), target%rotation(:, target_node), angle)
                        if (angle > ROTATION_TOLERANCE) then
                            report%rotation_offsets = report%rotation_offsets + 1
                            call note(report%offset_names, trim(source%names(source_node)))
                        end if
                    end if
                end if
            end do
        end if
        if (allocated(no_names)) deallocate (no_names)
        if (.not. allocated(source%clips)) return
        do clip_index = 1, size(source%clips)
            call map_clip(source, source%clips(clip_index), node_of, status, motion_root, positions_all, source_name, &
                          mapped, report)
        end do
    end subroutine map_source

    ! Für Prüfungen und einfache Aufrufer: zuordnen und die Abläufe als eigene Kopien an target hängen. Ein Name, den
    ! das Ziel schon hat, wird nicht doppelt angelegt.
    subroutine merge_source(source, target, source_name, positions_all, report)
        type(rig), intent(in) :: source
        type(rig), intent(inout) :: target
        character(len=*), intent(in) :: source_name
        logical, intent(in) :: positions_all
        type(clip_report), intent(out) :: report

        type(clip), allocatable :: mapped(:), grown(:)
        integer :: i, count

        call map_source(source, target, source_name, positions_all, mapped, report)
        do i = 1, size(mapped)
            if (has_clip(target%clips, mapped(i)%name)) then
                report%dropped_clips = report%dropped_clips + 1
                cycle
            end if
            if (allocated(target%clips)) then
                count = size(target%clips)
            else
                count = 0
            end if
            allocate (grown(count + 1))
            if (count > 0) grown(:count) = target%clips
            grown(count + 1) = mapped(i)
            call move_alloc(grown, target%clips)
        end do
    end subroutine merge_source

    ! Merkt die Knoten, die in irgendeinem Kanal vorkommen (Gewichte der Verformungen zählen nicht: Sie gehören nicht
    ! zu Knochen).
    pure subroutine mark_used(channels, nodes, used)
        type(channel), intent(in) :: channels(:)
        integer, intent(in) :: nodes
        logical, intent(inout) :: used(:)

        integer :: i

        do i = 1, size(channels)
            if (channels(i)%path == PATH_WEIGHTS) cycle
            ! Kanäle aus der Ruhelage (Versatz an einem bisher unbewegten Knoten) zählen nicht.
            if (channels(i)%from_rest) cycle
            if (channels(i)%node < 1) cycle
            if (channels(i)%node > nodes) cycle
            used(channels(i)%node) = .true.
        end do
    end subroutine mark_used

    ! Sucht den Namen im Gerüst: found ist der erste Knoten (0: keiner), matches die Zahl der Knoten mit dem Namen.
    pure subroutine match_node(names, name, found, matches)
        character(len=*), intent(in) :: names(:), name
        integer, intent(out) :: found, matches

        integer :: i

        found = 0
        matches = 0
        if (len_trim(name) == 0) return
        do i = 1, size(names)
            if (trim(names(i)) == trim(name)) then
                matches = matches + 1
                if (found == 0) found = i
            end if
        end do
    end subroutine match_node

    ! Wie viele bewegte Knoten der Quelle den Namen von node tragen (matches) und ob node der erste davon ist.
    pure subroutine used_twins(names, used, node, matches, first)
        character(len=*), intent(in) :: names(:)
        logical, intent(in) :: used(:)
        integer, intent(in) :: node
        integer, intent(out) :: matches
        logical, intent(out) :: first

        integer :: i

        matches = 0
        first = .true.
        do i = 1, size(names)
            if (.not. used(i)) cycle
            if (trim(names(i)) /= trim(names(node))) cycle
            matches = matches + 1
            if (i < node) first = .false.
        end do
    end subroutine used_twins

    ! Der Winkel zwischen zwei Ruhedrehungen in Bogenmaß (Vorzeichen egal: q und -q sind dieselbe Drehung).
    pure subroutine rotation_offset(a, b, angle)
        real(c_float), intent(in) :: a(:), b(:)
        real(c_float), intent(out) :: angle

        real(c_float) :: dot

        dot = abs(a(1) * b(1) + a(2) * b(2) + a(3) * b(3) + a(4) * b(4))
        dot = min(max(dot, 0.0_c_float), 1.0_c_float)
        angle = 2.0_c_float * acos(dot)
    end subroutine rotation_offset

    ! Ein Ablauf der Quelle: passende Kanäle in eine Kopie, Name <Quelle>/<Ablauf>, Ereignisse und Dauer mit. Ohne
    ! einen passenden Kanal fällt er weg; ein Name, den das Ziel schon hat, wird nicht doppelt angelegt.
    subroutine map_clip(source, given, node_of, status, motion_root, positions_all, source_name, incoming, report)
        type(rig), intent(in) :: source
        type(clip), intent(in) :: given
        integer, intent(in) :: node_of(:), status(:), motion_root
        logical, intent(in) :: positions_all
        character(len=*), intent(in) :: source_name
        type(clip), allocatable, intent(inout) :: incoming(:)
        type(clip_report), intent(inout) :: report

        type(clip) :: mapped
        integer :: kept, i, at

        kept = 0
        if (allocated(given%channels)) then
            do i = 1, size(given%channels)
                if (kept_channel(given%channels(i), status, motion_root, positions_all)) kept = kept + 1
            end do
        end if
        if (kept == 0) then
            report%dropped_clips = report%dropped_clips + 1
            return
        end if
        if (allocated(given%name)) then
            mapped%name = clip_name_of(source_name, given%name)
        else
            mapped%name = clip_name_of(source_name, "")
        end if
        mapped%source = source_name
        mapped%duration = given%duration
        allocate (mapped%channels(kept))
        at = 0
        do i = 1, size(given%channels)
            if (.not. kept_channel(given%channels(i), status, motion_root, positions_all)) cycle
            at = at + 1
            call copy_channel(given%channels(i), node_of(given%channels(i)%node), mapped%channels(at))
        end do
        if (has_clip(incoming, mapped%name)) then
            report%dropped_clips = report%dropped_clips + 1
            return
        end if
        report%channels = report%channels + kept
        if (allocated(given%event_times)) then
            allocate (mapped%event_times(size(given%event_times)))
            mapped%event_times = given%event_times
            if (allocated(given%event_names)) then
                allocate (mapped%event_names(size(given%event_names)))
                mapped%event_names = given%event_names
            end if
        end if
        ! Wegspur und Tempo der Nachbesserung (<Quelle>.clips) reisen mit; der Knoten heißt im Ziel anders.
        mapped%pace = given%pace
        mapped%root_mask = given%root_mask
        if (allocated(given%root_times)) then
            mapped%root_times = given%root_times
            mapped%root_values = given%root_values
            mapped%root_node = 0
            if (given%root_node >= 1 .and. given%root_node <= size(node_of)) mapped%root_node = node_of(given%root_node)
        end if
        ! Wertkurven reisen mit (ihre Namen sind keine Knoten).
        if (allocated(given%curves)) mapped%curves = given%curves
        incoming = [incoming, mapped]
        report%clips = report%clips + 1
    end subroutine map_clip

    ! Ob ein Kanal übernommen wird: Der Knoten muss ein eindeutiges Gegenstück haben; ein Ortskanal nur, wenn
    ! positions_all gilt oder der Knoten die Wurzel der Bewegung ist (die Hüfte trägt den Weg).
    pure function kept_channel(given, status, motion_root, positions_all) result(kept)
        type(channel), intent(in) :: given
        integer, intent(in) :: status(:), motion_root
        logical, intent(in) :: positions_all
        logical :: kept

        kept = .false.
        if (given%path == PATH_WEIGHTS) return
        if (given%node < 1) return
        if (given%node > size(status)) return
        if (status(given%node) /= 1) return
        if (given%path == PATH_TRANSLATION) then
            if (.not. positions_all) then
                if (motion_root == 0) return
                if (given%node /= motion_root) return
            end if
        end if
        kept = .true.
    end function kept_channel

    ! Die Wurzel der Bewegung: der tiefste gemeinsame Vorfahre aller bewegten Knoten, sofern er selbst bewegt ist.
    ! Ein reiner Behälter über der Hüfte (etwa ein Knoten „Figur“) trägt keinen Kanal und wird so übergangen;
    ! bewegen sich nur Knoten unter einem unbewegten Behälter (etwa Kopf und Arm), gibt es keine Wurzel (0).
    ! Die Wurzel der Bewegung einer Quelle (Knoten, 0 ohne) aus den Kanälen aller ihrer Abläufe.
    pure function source_motion_root(source) result(root)
        type(rig), intent(in) :: source
        integer :: root

        logical :: used(size(source%parent))
        integer :: clip_index

        used = .false.
        root = 0
        if (size(source%parent) == 0) return
        if (allocated(source%clips)) then
            do clip_index = 1, size(source%clips)
                if (.not. allocated(source%clips(clip_index)%channels)) cycle
                call mark_used(source%clips(clip_index)%channels, size(source%parent), used)
            end do
        end if
        root = common_motion_root(source, used)
    end function source_motion_root

    pure function common_motion_root(source, used) result(root)
        type(rig), intent(in) :: source
        logical, intent(in) :: used(:)
        integer :: root

        integer :: i

        root = 0
        do i = 1, size(used)
            if (.not. used(i)) cycle
            if (root == 0) then
                root = i
            else
                root = common_ancestor(root, i, source)
                if (root == 0) return
            end if
        end do
        if (root > 0) then
            if (.not. used(root)) root = 0
        end if
    end function common_motion_root

    ! Der tiefste gemeinsame Vorfahre zweier Knoten (oder einer selbst); 0, wenn sie in verschiedenen Bäumen liegen.
    pure function common_ancestor(a, b, source) result(root)
        integer, intent(in) :: a, b
        type(rig), intent(in) :: source
        integer :: root

        integer :: da, db, i, other

        da = depth_of(a, source)
        db = depth_of(b, source)
        root = a
        other = b
        do i = 1, da - db
            root = source%parent(root)
        end do
        if (root == 0) return
        do while (db > da)
            other = source%parent(other)
            db = db - 1
        end do
        do while (root /= other)
            if (root == 0 .or. other == 0) then
                root = 0
                return
            end if
            root = source%parent(root)
            other = source%parent(other)
        end do
    end function common_ancestor

    pure function depth_of(node, source) result(depth)
        integer, intent(in) :: node
        type(rig), intent(in) :: source
        integer :: depth

        integer :: at

        depth = 0
        at = node
        do while (at /= 0)
            depth = depth + 1
            at = source%parent(at)
        end do
    end function depth_of

    ! Kopie eines Kanals ohne die Kanaldaten zu teilen (jedes Modell hat seine eigenen Abläufe).
    subroutine copy_channel(given, node, mapped)
        type(channel), intent(in) :: given
        integer, intent(in) :: node
        type(channel), intent(out) :: mapped

        mapped%node = node
        mapped%path = given%path
        mapped%stepped = given%stepped
        if (allocated(given%times)) then
            allocate (mapped%times(size(given%times)))
            mapped%times = given%times
        end if
        if (allocated(given%values)) then
            allocate (mapped%values(size(given%values, 1), size(given%values, 2)))
            mapped%values = given%values
        end if
    end subroutine copy_channel

    pure function has_clip(clips, name) result(found)
        type(clip), allocatable, intent(in) :: clips(:)
        character(len=*), intent(in) :: name
        logical :: found

        integer :: i

        found = .false.
        if (.not. allocated(clips)) return
        do i = 1, size(clips)
            if (allocated(clips(i)%name)) then
                if (clips(i)%name == name) then
                    found = .true.
                    return
                end if
            end if
        end do
    end function has_clip

    ! Merkt einen Namen einmal (bis zur Grenze); der Zähler steht beim Aufrufer.
    pure subroutine note(names, name)
        character(len=NODE_NAME_LENGTH), intent(inout) :: names(:)
        character(len=*), intent(in) :: name

        integer :: i

        if (len_trim(name) == 0) return
        do i = 1, size(names)
            if (names(i) == name) return
        end do
        do i = 1, size(names)
            if (len_trim(names(i)) == 0) then
                names(i) = name
                return
            end if
        end do
    end subroutine note

end module clip_sources
