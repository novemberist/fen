! Skript-API: Bewegungsabläufe der Modelle.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_animation
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use, intrinsic :: iso_c_binding, only: c_double, c_loc, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: animation, only: morph_find, node_find
    use :: animation, only: clip_shared, clip
    use :: clip_edits, only: root_delta, curve_value
    use :: animation, only: channel, PATH_WEIGHTS
    use :: meshes, only: MAX_MORPHS
    use :: engine_world, only: ENTITY_CAPACITY, MORPH_FREE, morph_held
    use :: math3d, only: compose, decompose
    use :: engine_stages, only: stage_follow_parent
    use :: engine_camera_attach, only: camera_detach
    use :: engine_poses, only: bind_node, drop_link, event_kind_of, follow_limbs, follow_nodes, free_pose, keep_pose, &
        node_world, release_nodes, settle_under
    use :: engine_world, only: held_index
    use :: engine_poses, only: mark_node, node_hidden
    use :: engine_world, only: event_count, event_entity, event_kind
    use :: animation, only: add_event
    use :: engine_world, only: MAX_NODE_LINKS, link_child, link_count, link_node, link_offset, link_parent
    use :: models, only: model
    use :: engine_world, only: shared_text
    use :: engine_animation_list, only: list_animation, unlist_animation
    use :: engine_world, only: animation_clip, animation_duration, animation_fade, animation_fade_length, animation_from, &
        animation_from_duration, animation_from_loop, animation_from_time, animation_loop, animation_speed, animation_time, &
        animations_used, model_files, scene_entities
    implicit none
    private

    public :: api_animation_blend, api_animation_count, api_animation_current, api_animation_duration, api_animation_find, api_animation_play, &
        api_animation_set_speed, api_animation_set_time, api_animation_time, api_attach_node, api_try_attach_node, api_node_matrix, api_node_matrix_values, api_morph_count, &
        api_drive_node, api_release_node, api_release_nodes, api_release_pose, api_place_under_pose, api_pose_held, &
        api_pose_keep, &
        api_morph_find, api_set_morph, api_node_set_visible, api_node_visible
    public :: api_animation_event_add, api_animation_event_kind, api_animation_event_count, &
        api_animation_event_array
    public :: api_animation_name, api_animation_source
    public :: api_animation_node_keys, api_animation_node_key_values
    public :: api_animation_root_motion, api_animation_root_delta, api_animation_root_at, api_animation_root_values, &
        api_animation_pace
    public :: api_animation_curve_count, api_animation_curve_name, api_animation_curve_value
    public :: api_attachment_snapshot, api_attachment_snapshot_node, api_attachment_restore, api_attachment_mark_authored

    real(c_double), target :: attachment_values(16) = 0.0_c_double

    ! Ergebnis von api_animation_root_delta und api_animation_root_at: x, y, z, Gier.
    real(c_float), target :: root_values(4) = 0.0_c_float

    ! Ergebnis von api_node_matrix: die Matrix des Knotens in der Welt, spaltenweise.
    real(c_float), target :: node_values(4, 4) = 0.0_c_float

    ! Ergebnis von api_animation_node_keys, die Schlüsselzeiten eines Knotens in einem Ablauf (aufsteigend, ohne
    ! doppelte); gültig sind die ersten key_count Zahlen. Wächst mit dem längsten gefragten Knoten.
    real(c_float), allocatable, target :: key_times(:)
    integer :: key_count = 0
    ! Zwei Zeiten, die näher als das beieinanderliegen, gelten als ein Schlüssel (Kanäle desselben Knotens teilen in
    ! Blender-Dateien ihre Zeiten bis auf Rundung).
    real(c_float), parameter :: KEY_EPSILON = 1.0e-5_c_float

contains

    function api_morph_count(entity_handle) result(count)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: count

        type(model), pointer :: shown

        count = 0
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (allocated(shown%skeleton%morph_rest)) count = int(size(shown%skeleton%morph_rest), c_int)
    end function api_morph_count

    function api_morph_find(entity_handle, name) result(found)
        integer(c_int), intent(in) :: entity_handle
        character(len=*), intent(in) :: name
        integer(c_int) :: found

        type(model), pointer :: shown

        found = 0
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (associated(shown)) found = int(morph_find(shown%skeleton, name), c_int)
    end function api_morph_find

    ! Hält das Gewicht der Verformung morph (ab 1) fest oder gibt es mit held = falsch wieder dem Bewegungsablauf.
    subroutine api_set_morph(entity_handle, morph, weight, held)
        integer(c_int), intent(in) :: entity_handle, morph
        real(c_float), intent(in) :: weight
        logical(c_bool), intent(in) :: held

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0 .or. morph < 1 .or. morph > MAX_MORPHS) return
        if (.not. allocated(morph_held)) then
            if (.not. held) return
            allocate (morph_held(MAX_MORPHS, 0:ENTITY_CAPACITY - 1))
            morph_held = MORPH_FREE
        end if
        morph_held(morph, entity) = merge(weight, MORPH_FREE, logical(held))
    end subroutine api_set_morph

    ! Das Modell der Entity, wenn es sie gibt und ihr Modell Bewegungsabläufe hat; sonst kein Ziel.
    function animated_model(entity) result(found)
        integer(c_int), intent(in) :: entity
        type(model), pointer :: found

        found => null()
        if (.not. scene_entities%is_alive(int(entity))) return
        found => model_files%loaded_model(scene_entities%model_of(int(entity) + 1))
        if (.not. allocated(found%skeleton)) found => null()
    end function animated_model

    function api_animation_event_add(entity_handle, animation, seconds, name) result(kind)
        integer(c_int), intent(in) :: entity_handle, animation
        real(c_float), intent(in) :: seconds
        character(len=*), intent(in) :: name
        integer(c_int) :: kind

        type(model), pointer :: shown

        kind = -1
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (animation < 1 .or. animation > size(shown%skeleton%clips) .or. len_trim(name) == 0) return
        ! Ein geteilter Ablauf gehört allen Modellen seiner Quelle; Ereignisse lassen sich dort nicht je Entity ändern.
        if (clip_shared(shown%skeleton%clips(animation))) return
        call add_event(shown%skeleton%clips(animation), max(seconds, 0.0_c_float), name)
        kind = int(event_kind_of(name), c_int)
    end function api_animation_event_add

    function api_animation_event_kind(name) result(kind)
        character(len=*), intent(in) :: name
        integer(c_int) :: kind

        kind = -1
        if (len_trim(name) > 0) kind = int(event_kind_of(name), c_int)
    end function api_animation_event_kind

    function api_animation_event_count() result(count)
        integer(c_int) :: count

        count = int(event_count, c_int)
    end function api_animation_event_count

    function api_animation_event_array(which) result(address)
        integer(c_int), intent(in) :: which
        type(c_ptr) :: address

        if (which == 1) then
            address = c_loc(event_kind)
        else
            address = c_loc(event_entity)
        end if
    end function api_animation_event_array

    function api_animation_count(entity_handle) result(count)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        integer(c_int) :: count

        type(model), pointer :: shown

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        count = 0
        shown => animated_model(entity)
        if (associated(shown)) count = int(size(shown%skeleton%clips), c_int)
    end function api_animation_count

    function api_animation_find(entity_handle, name) result(found)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        character(len=*), intent(in) :: name
        integer(c_int) :: found

        type(model), pointer :: shown
        integer :: i

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        found = 0
        shown => animated_model(entity)
        if (.not. associated(shown)) return
        do i = 1, size(shown%skeleton%clips)
            if (shown%skeleton%clips(i)%name == name) then
                found = int(i, c_int)
                return
            end if
        end do
    end function api_animation_find

    ! Name des Ablaufs (bei übernommenen Abläufen <Quelle>/<Ablauf>) oder "", wenn es ihn nicht gibt.
    function api_animation_name(entity_handle, animation) result(name)
        integer(c_int), intent(in) :: entity_handle, animation
        type(c_ptr) :: name

        type(model), pointer :: shown

        name = shared_text("")
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (animation < 1 .or. animation > size(shown%skeleton%clips)) return
        if (allocated(shown%skeleton%clips(animation)%name)) name = shared_text(shown%skeleton%clips(animation)%name)
    end function api_animation_name

    ! Quelle eines übernommenen Ablaufs (Dateiname ohne Endung), "" bei den eigenen Abläufen des Modells.
    function api_animation_source(entity_handle, animation) result(source)
        integer(c_int), intent(in) :: entity_handle, animation
        type(c_ptr) :: source

        type(model), pointer :: shown

        source = shared_text("")
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (animation < 1 .or. animation > size(shown%skeleton%clips)) return
        if (allocated(shown%skeleton%clips(animation)%source)) source = shared_text(shown%skeleton%clips(animation)%source)
    end function api_animation_source

    function api_animation_duration(entity_handle, animation) result(seconds)
        integer(c_int), intent(in) :: entity_handle, animation
        integer(c_int) :: entity
        real(c_float) :: seconds

        type(model), pointer :: shown

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        seconds = 0.0_c_float
        shown => animated_model(entity)
        if (.not. associated(shown)) return
        if (animation >= 1 .and. animation <= size(shown%skeleton%clips)) seconds = shown%skeleton%clips(animation)%duration
    end function api_animation_duration

    subroutine api_animation_play(entity_handle, animation, loop)
        integer(c_int), intent(in) :: entity_handle, animation
        integer(c_int) :: entity
        logical(c_bool), intent(in) :: loop

        type(model), pointer :: shown

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        animation_clip(entity) = 0
        animation_time(entity) = 0.0_c_float
        ! Ein hartes Starten beendet auch ein laufendes Überblenden.
        animation_from(entity) = 0
        animation_fade_length(entity) = 0.0_c_float
        animation_fade(entity) = 0.0_c_float
        ! Ohne gültigen Ablauf steht die Entity danach still und verlässt die Liste des Animationsschritts.
        call unlist_animation(int(entity))
        shown => animated_model(entity)
        if (.not. associated(shown)) return
        if (animation < 1 .or. animation > size(shown%skeleton%clips)) return
        animation_clip(entity) = int(animation)
        animation_duration(entity) = shown%skeleton%clips(animation)%duration
        animation_loop(entity) = logical(loop)
        animations_used = .true.
        call list_animation(int(entity))
    end subroutine api_animation_play

    ! Wechselt weich zum Ablauf animation: Über seconds Sekunden geht die Pose vom bisherigen Ablauf (der so lange
    ! weiterläuft) in den neuen über. Läuft der Ablauf schon, geschieht nichts; so darf ein Skript den Wunsch in
    ! jedem Schritt wiederholen. Ablauf 0 führt in die Ruhelage.
    subroutine api_animation_blend(entity_handle, animation, loop, seconds)
        integer(c_int), intent(in) :: entity_handle, animation
        logical(c_bool), intent(in) :: loop
        real(c_float), intent(in) :: seconds

        type(model), pointer :: shown
        integer(c_int) :: entity

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        shown => animated_model(entity)
        if (.not. associated(shown)) return
        if (animation < 0 .or. animation > size(shown%skeleton%clips)) return
        if (animation_clip(entity) == int(animation)) return
        animation_from(entity) = animation_clip(entity)
        animation_from_time(entity) = animation_time(entity)
        animation_from_duration(entity) = animation_duration(entity)
        animation_from_loop(entity) = animation_loop(entity)
        animation_fade(entity) = 0.0_c_float
        animation_fade_length(entity) = max(seconds, 0.0_c_float)
        animation_clip(entity) = int(animation)
        animation_time(entity) = 0.0_c_float
        animation_duration(entity) = 0.0_c_float
        if (animation > 0) animation_duration(entity) = shown%skeleton%clips(animation)%duration
        animation_loop(entity) = logical(loop)
        animations_used = .true.
        ! Auch das Überblenden in die Ruhelage (Ablauf 0) läuft im Animationsschritt.
        call list_animation(int(entity))
    end subroutine api_animation_blend

    ! Nummer des Ablaufs, der gerade läuft (ab 1), oder 0.
    function api_animation_current(entity_handle) result(animation)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: animation

        integer(c_int) :: entity

        animation = 0
        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (scene_entities%is_alive(int(entity))) animation = int(animation_clip(entity), c_int)
    end function api_animation_current

    subroutine api_animation_set_time(entity_handle, seconds)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: seconds

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        animation_time(entity) = min(max(seconds, 0.0_c_float), animation_duration(entity))
    end subroutine api_animation_set_time

    function api_animation_time(entity_handle) result(seconds)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float) :: seconds

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        seconds = 0.0_c_float
        if (scene_entities%is_alive(int(entity))) seconds = animation_time(entity)
    end function api_animation_time

    subroutine api_animation_set_speed(entity_handle, speed)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: speed

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (scene_entities%is_alive(int(entity))) animation_speed(entity) = speed
    end subroutine api_animation_set_speed

    ! Rechnet die Matrix des Knotens mit dem Namen node in der Welt, für den Stand der Entity in diesem Schritt;
    ! wahr, wenn es Entity, bewegtes Modell und Knoten gibt. Das Ergebnis liefert api_node_matrix_values.
    function api_node_matrix(entity_handle, node) result(found)
        integer(c_int), intent(in) :: entity_handle
        character(len=*), intent(in) :: node
        logical(c_bool) :: found

        type(model), pointer :: shown
        integer :: entity
        logical :: exists

        found = .false.
        entity = scene_entities%resolve(int(entity_handle))
        shown => animated_model(int(entity, c_int))
        if (.not. associated(shown)) return
        call node_world(entity, node_find(shown%skeleton, node), node_values, exists)
        found = exists
    end function api_node_matrix

    ! Blendet den Knoten mit dem Namen node im Gerüst der Entity aus oder ein, nur für diese Entity. Wahr, wenn es
    ! Entity, Gerüst und Knoten gibt; sonst eine Zeile im Terminal, damit ein Tippfehler nicht still bleibt.
    function api_node_set_visible(entity_handle, node, visible) result(found)
        integer(c_int), intent(in) :: entity_handle
        character(len=*), intent(in) :: node
        logical(c_bool), intent(in) :: visible
        logical(c_bool) :: found

        type(model), pointer :: shown
        integer :: entity, number
        logical :: ok

        found = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        shown => animated_model(int(entity, c_int))
        if (.not. associated(shown)) then
            print '(3a)', "node_set_visible: Das Modell der Entity hat keine Knoten (für „", node, &
                "“); eine Datei behält sie mit Bewegungsabläufen oder der Eigenschaft hidden an einem Objekt."
            return
        end if
        number = node_find(shown%skeleton, node)
        if (number == 0) then
            print '(3a)', "node_set_visible: Das Modell hat keinen Knoten „", node, "“."
            return
        end if
        call mark_node(entity, shown%skeleton, number, .not. logical(visible), ok)
        if (.not. ok) print '(a)', "node_set_visible: zu viele ein- und ausgeblendete Knoten (MAX_NODE_MARKS)."
        found = ok
    end function api_node_set_visible

    ! Ob der Knoten für diese Entity eingeblendet ist: 1 ja, 0 nein, -1 ohne Entity, Gerüst oder Knoten. Gefragt
    ! ist der Knoten selbst; unter einem ausgeblendeten Elternknoten ist er trotzdem nicht zu sehen.
    function api_node_visible(entity_handle, node) result(state)
        integer(c_int), intent(in) :: entity_handle
        character(len=*), intent(in) :: node
        integer(c_int) :: state

        type(model), pointer :: shown
        integer :: entity, number

        state = -1
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        shown => animated_model(int(entity, c_int))
        if (.not. associated(shown)) return
        number = node_find(shown%skeleton, node)
        if (number == 0) return
        state = merge(0_c_int, 1_c_int, node_hidden(entity, shown%skeleton, number))
    end function api_node_visible

    function api_node_matrix_values() result(address)
        type(c_ptr) :: address

        address = c_loc(node_values)
    end function api_node_matrix_values

    ! Die Umkehrung von attach_node: Der Knoten mit dem Namen node im Gerüst der Entity figure folgt von nun an der
    ! Entity limb (ihrem Ort, ihrer Drehung und Größe; bei frei drehenden Körpern der Lage aus der Physik) und
    ! behält dabei die Lage, die er im Augenblick des Aufrufs zu ihr hat. Wahr, wenn es beide Entities, das Gerüst
    ! und den Knoten gibt und Platz ist. Siehe engine_poses.
    function api_drive_node(figure_handle, node, limb_handle) result(driven)
        integer(c_int), intent(in) :: figure_handle, limb_handle
        character(len=*), intent(in) :: node
        logical(c_bool) :: driven

        type(model), pointer :: shown
        integer :: figure, limb, number
        logical :: ok

        driven = .false.
        figure = scene_entities%resolve(int(figure_handle))
        limb = scene_entities%resolve(int(limb_handle))
        if (figure == limb .or. .not. scene_entities%is_alive(limb)) return
        shown => animated_model(int(figure, c_int))
        if (.not. associated(shown)) then
            print '(a)', "drive_node: Die Entity hat kein Modell mit Knoten (Bewegungsabläufen)."
            return
        end if
        number = node_find(shown%skeleton, node)
        if (number == 0) then
            print '(3a)', "drive_node: Das Modell hat keinen Knoten „", node, "“."
            return
        end if
        call bind_node(figure, shown%skeleton, number, limb, ok)
        driven = ok
        ! Gleich am Ort des ersten Glieds, nicht erst nach dem nächsten Schritt.
        if (ok) call follow_limbs()
    end function api_drive_node

    ! Löst den Knoten mit dem Namen node der Entity figure von der Entity, der er folgt; die Pose bleibt stehen,
    ! wie sie in diesem Schritt ist.
    subroutine api_release_node(figure_handle, node)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: node

        type(model), pointer :: shown
        integer :: figure, number

        figure = scene_entities%resolve(int(figure_handle))
        shown => animated_model(int(figure, c_int))
        if (.not. associated(shown)) return
        number = node_find(shown%skeleton, node)
        if (number > 0) call release_nodes(figure, shown%skeleton, number)
    end subroutine api_release_node

    ! Löst alle Knoten der Entity figure, die anderen Entities folgen.
    subroutine api_release_nodes(figure_handle)
        integer(c_int), intent(in) :: figure_handle

        type(model), pointer :: shown
        integer :: figure

        figure = scene_entities%resolve(int(figure_handle))
        shown => animated_model(int(figure, c_int))
        if (associated(shown)) call release_nodes(figure, shown%skeleton, 0)
    end subroutine api_release_nodes

    ! Gibt die gehaltene Pose der Entity figure frei (der Weg zurück von drive_node zum Bewegungsablauf): Über
    ! seconds Sekunden geht die Pose vom gehaltenen Stand in den Ablauf über, der gerade läuft; danach kommt sie
    ! wieder ganz aus ihm. Knoten, die noch Entities folgen, werden vorher gelöst. Ohne gehaltene Pose geschieht
    ! nichts.
    subroutine api_release_pose(figure_handle, seconds)
        integer(c_int), intent(in) :: figure_handle
        real(c_float), intent(in) :: seconds

        type(model), pointer :: shown
        integer :: figure

        figure = scene_entities%resolve(int(figure_handle))
        shown => animated_model(int(figure, c_int))
        if (associated(shown)) call free_pose(figure, shown%skeleton, seconds)
    end subroutine api_release_pose

    ! Hält die Pose von figure in diesem Augenblick als gehaltenen Stand fest (wie beim ersten drive_node), damit
    ! release_pose danach aus ihr in einen anderen Ablauf oder ein neues Mischprogramm überblendet (ein Graph, der
    ! nach play wieder übernimmt). Wahr, wenn es Entity und Gerüst gibt und der Vorrat reicht.
    function api_pose_keep(figure_handle) result(kept)
        integer(c_int), intent(in) :: figure_handle
        logical(c_bool) :: kept

        type(model), pointer :: shown
        integer :: figure, holder

        kept = .false.
        figure = scene_entities%resolve(int(figure_handle))
        shown => animated_model(int(figure, c_int))
        if (.not. associated(shown)) return
        call keep_pose(figure, shown%skeleton, holder)
        kept = holder > 0
    end function api_pose_keep

    ! Stellt die Entity figure an den Ort x, y, z, um die Hochachse auf yaw gedreht (Bogenmaß) und sonst aufrecht,
    ! ohne dass sich ihre gehaltene Pose in der Welt bewegt: Eine Liegende bleibt liegen, wo sie liegt, aber ihre
    ! Entity steht danach dort, wo sie aufstehen soll.
    subroutine api_place_under_pose(figure_handle, x, y, z, yaw)
        integer(c_int), intent(in) :: figure_handle
        real(c_float), intent(in) :: x, y, z, yaw

        type(model), pointer :: shown
        integer :: figure

        figure = scene_entities%resolve(int(figure_handle))
        shown => animated_model(int(figure, c_int))
        if (associated(shown)) call settle_under(figure, shown%skeleton, [x, y, z], yaw)
    end subroutine api_place_under_pose

    ! Ob die Pose der Entity gerade aus einem gehaltenen Stand kommt (drive_node, eine gefallene Gliederpuppe, auch
    ! während sie in den Ablauf zurückfindet) statt allein aus ihrem Bewegungsablauf.
    function api_pose_held(figure_handle) result(held)
        integer(c_int), intent(in) :: figure_handle
        logical(c_bool) :: held

        integer :: figure

        held = .false.
        figure = scene_entities%resolve(int(figure_handle))
        if (.not. scene_entities%is_alive(figure)) return
        held = held_index(figure) > 0
    end function api_pose_held

    ! Hängt child an den Knoten mit dem Namen node im Gerüst von parent (eine Waffe in die Hand): x, y, z und die
    ! Drehwinkel (um x, y, z im Bogenmaß, wie bei Entities) sind seine Lage im Raum des Knotens; seine Größe behält
    ! es. Es folgt dem Knoten durch alle Bewegungsabläufe und verschwindet mit parent.
    subroutine api_attach_node(child_handle, parent_handle, node, x, y, z, turn_x, turn_y, turn_z)
        integer(c_int), intent(in) :: child_handle, parent_handle
        character(len=*), intent(in) :: node
        real(c_float), intent(in) :: x, y, z, turn_x, turn_y, turn_z

        type(model), pointer :: shown
        real(c_float) :: position(3), rotation(3), scale(3)
        integer :: child, parent, number

        child = scene_entities%resolve(int(child_handle))
        parent = scene_entities%resolve(int(parent_handle))
        if (child == parent .or. .not. scene_entities%is_alive(child)) return
        ! Ein Kreis wird abgewiesen wie bei attach (api_entities.f90).
        if (scene_entities%closes_cycle(child, parent)) then
            print '(a)', "attach_node: Kreis abgewiesen (das Elternteil hängt schon am Kind); alles bleibt, wie es war."
            return
        end if
        shown => animated_model(int(parent, c_int))
        if (.not. associated(shown)) then
            print '(a)', "attach_node: Die Entity hat kein Modell mit Knoten (Bewegungsabläufen)."
            return
        end if
        number = node_find(shown%skeleton, node)
        if (number == 0) then
            print '(3a)', "attach_node: Das Modell hat keinen Knoten „", node, "“."
            return
        end if
        call drop_link(int(child_handle))
        call camera_detach(int(child_handle))
        call decompose(scene_entities%world_matrix(child + 1), position, rotation, scale)
        call attach_at_node(child_handle, parent_handle, child, parent, number, &
                            compose([x, y, z], [turn_x, turn_y, turn_z], scale))
    end subroutine api_attach_node

    subroutine attach_at_node(child_handle, parent_handle, child, parent, number, offset)
        integer(c_int), intent(in) :: child_handle, parent_handle
        integer, intent(in) :: child, parent, number
        real(c_float), intent(in) :: offset(4, 4)

        if (link_count == MAX_NODE_LINKS) then
            print '(a, i0, a)', "attach_node: kein Platz mehr (höchstens ", MAX_NODE_LINKS, ")"
            return
        end if
        call scene_entities%attach(child, parent)
        link_count = link_count + 1
        link_child(link_count) = int(child_handle)
        link_parent(link_count) = int(parent_handle)
        link_node(link_count) = number
        link_offset(:, :, link_count) = offset
        ! Ein Kind in der Welt folgt einem Elternteil auf einer Bühne.
        call stage_follow_parent(child)
        ! Gleich an Ort und Stelle, nicht erst nach dem nächsten Schritt.
        call follow_nodes()
    end subroutine attach_at_node

    function api_attachment_snapshot(index) result(address)
        integer(c_int), intent(in) :: index
        type(c_ptr) :: address

        integer :: child, parent, link, node
        logical :: authored
        real(c_float) :: local(4, 4)

        address = c_loc(attachment_values)
        attachment_values(1) = -1.0_c_double
        if (index < 1 .or. index > scene_entities%attachment_count()) return
        call scene_entities%attachment_handles(int(index), child, parent, local, authored)
        if (child < 0 .or. parent < 0) then
            attachment_values(1) = -2.0_c_double
            return
        end if
        node = 0
        do link = 1, link_count
            if (link_child(link) /= child .or. link_parent(link) /= parent) cycle
            node = link_node(link)
            local = link_offset(:, :, link)
            exit
        end do
        attachment_values(1:4) = real([child, parent, merge(1, 0, authored), node], c_double)
        attachment_values(5:16) = real(reshape(local(1:3, :), [12]), c_double)
    end function api_attachment_snapshot

    function api_attachment_snapshot_node(entity_handle, node) result(name)
        integer(c_int), intent(in) :: entity_handle, node
        type(c_ptr) :: name

        type(model), pointer :: shown

        name = shared_text("")
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (.not. allocated(shown%skeleton%names)) return
        if (node < 1 .or. node > size(shown%skeleton%names)) return
        name = shared_text(trim(shown%skeleton%names(node)))
    end function api_attachment_snapshot_node

    function api_attachment_restore(child_handle, parent_handle, node) result(ok)
        integer(c_int), intent(in) :: child_handle, parent_handle
        character(len=*), intent(in) :: node
        logical(c_bool) :: ok

        type(model), pointer :: shown
        integer :: child, parent, number
        real(c_float) :: local(4, 4)

        ok = .false.
        child = scene_entities%resolve(int(child_handle))
        parent = scene_entities%resolve(int(parent_handle))
        if (child < 0 .or. parent < 0 .or. child == parent) return
        if (scene_entities%closes_cycle(child, parent)) return
        if (.not. all(ieee_is_finite(attachment_values(5:16)))) return
        if (any(abs(attachment_values(5:16)) > 1.0e12_c_double)) return
        local(1:3, :) = reshape(real(attachment_values(5:16), c_float), [3, 4])
        local(4, :) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        if (len(node) > 0) then
            shown => animated_model(int(parent, c_int))
            if (.not. associated(shown)) return
            number = node_find(shown%skeleton, node)
            if (number == 0) return
            if (link_count == MAX_NODE_LINKS .and. .not. any(link_child(1:link_count) == int(child_handle))) return
            call drop_link(int(child_handle))
            call camera_detach(int(child_handle))
            call attach_at_node(child_handle, parent_handle, child, parent, number, local)
        else
            call drop_link(int(child_handle))
            call camera_detach(int(child_handle))
            call scene_entities%attach(child, parent)
            call scene_entities%set_attached_local(child, local)
            call stage_follow_parent(child)
        end if
        ok = .true.
    end function api_attachment_restore

    subroutine api_attachment_mark_authored(child_handle, parent_handle)
        integer(c_int), intent(in) :: child_handle, parent_handle

        call scene_entities%mark_attachment_authored(scene_entities%resolve(int(child_handle)), &
                                                      scene_entities%resolve(int(parent_handle)))
    end subroutine api_attachment_mark_authored

    ! Die alte void-API bleibt unverändert; Erfolg erst am tatsächlich angelegten Eintrag ablesen.
    function api_try_attach_node(child_handle, parent_handle, node, x, y, z, turn_x, turn_y, turn_z) result(attached)
        integer(c_int), intent(in) :: child_handle, parent_handle
        character(len=*), intent(in) :: node
        real(c_float), intent(in) :: x, y, z, turn_x, turn_y, turn_z
        logical(c_bool) :: attached

        type(model), pointer :: shown
        integer :: child, parent, number

        attached = .false.
        child = scene_entities%resolve(int(child_handle))
        parent = scene_entities%resolve(int(parent_handle))
        if (child == parent .or. .not. scene_entities%is_alive(child)) return
        ! Ein Kreis wird abgewiesen wie bei attach (api_entities.f90).
        if (scene_entities%closes_cycle(child, parent)) then
            print '(a)', "attach_node: Kreis abgewiesen (das Elternteil hängt schon am Kind); alles bleibt, wie es war."
            return
        end if
        shown => animated_model(int(parent, c_int))
        if (.not. associated(shown)) return
        number = node_find(shown%skeleton, node)
        if (number == 0) return
        ! Nach den Vorprüfungen kann die alte API nur noch am Vorrat scheitern. Ein vorhandener Eintrag des
        ! Kinds wird dort zuerst freigegeben, sodass auch bei vollem Vorrat dessen Ersetzen gelingt.
        call api_attach_node(child_handle, parent_handle, node, x, y, z, turn_x, turn_y, turn_z)
        attached = any(link_child(1:link_count) == int(child_handle) .and. &
            link_parent(1:link_count) == int(parent_handle) .and. link_node(1:link_count) == number)
    end function api_try_attach_node

    ! Schlüsselzeiten des Knotens node (ab 0) im Ablauf animation (ab 1) des Modells der Entity: alle Zeiten der
    ! Kanäle Ort, Drehung und Größe dieses Knotens, aufsteigend und ohne doppelte. Liefert ihre Zahl (0 ohne Entity,
    ! Gerüst, Ablauf, Knoten oder Kanal); die Zeiten liefert api_animation_node_key_values. Für die Zeitleiste des
    ! Editors (Animationen ansehen), nicht je Bild.
    function api_animation_node_keys(entity_handle, animation, node) result(count)
        integer(c_int), intent(in) :: entity_handle, animation, node
        integer(c_int) :: count

        type(model), pointer :: shown
        integer :: k

        count = 0
        key_count = 0
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (.not. allocated(shown%skeleton%clips)) return
        if (animation < 1 .or. animation > size(shown%skeleton%clips)) return
        k = int(node) + 1
        if (k < 1 .or. k > size(shown%skeleton%parent)) return
        if (clip_shared(shown%skeleton%clips(animation))) then
            if (allocated(shown%skeleton%clips(animation)%shared%channels)) &
                call merge_key_times(shown%skeleton%clips(animation)%shared%channels, k)
        else
            if (allocated(shown%skeleton%clips(animation)%channels)) &
                call merge_key_times(shown%skeleton%clips(animation)%channels, k)
        end if
        count = int(key_count, c_int)
    end function api_animation_node_keys

    ! Adresse der Zeiten aus dem letzten api_animation_node_keys (gültig bis zum nächsten Aufruf).
    function api_animation_node_key_values() result(address)
        type(c_ptr) :: address

        if (.not. allocated(key_times)) allocate(key_times(1), source=0.0_c_float)
        address = c_loc(key_times)
    end function api_animation_node_key_values

    ! Legt die Zeiten aller Kanäle des Knotens k (ohne Gewichte der Verformungen) in key_times zusammen: je Kanal ein
    ! Durchgang wie beim Mischen zweier sortierter Listen, Zeiten näher als KEY_EPSILON am vorigen fallen weg.
    subroutine merge_key_times(channels, k)
        type(channel), intent(in), contiguous :: channels(:)
        integer, intent(in) :: k

        real(c_float), allocatable :: merged(:)
        real(c_float) :: next
        integer :: c, i, j, n, m

        do c = 1, size(channels)
            if (channels(c)%node /= k) cycle
            if (channels(c)%path == PATH_WEIGHTS) cycle
            if (.not. allocated(channels(c)%times)) cycle
            m = size(channels(c)%times)
            if (m == 0) cycle
            allocate(merged(key_count + m))
            i = 1
            j = 1
            n = 0
            do while (i <= key_count .or. j <= m)
                if (j > m) then
                    next = key_times(i)
                    i = i + 1
                else if (i > key_count) then
                    next = channels(c)%times(j)
                    j = j + 1
                else if (key_times(i) <= channels(c)%times(j)) then
                    next = key_times(i)
                    i = i + 1
                else
                    next = channels(c)%times(j)
                    j = j + 1
                end if
                if (n == 0) then
                    n = 1
                    merged(n) = next
                else if (next - merged(n) > KEY_EPSILON) then
                    n = n + 1
                    merged(n) = next
                end if
            end do
            if (allocated(key_times)) then
                if (size(key_times) < n) deallocate(key_times)
            end if
            if (.not. allocated(key_times)) allocate(key_times(max(n, 16)))
            key_times(1:n) = merged(1:n)
            key_count = n
            deallocate(merged)
        end do
    end subroutine merge_key_times

    ! Der Ablauf animation (ab 1) des Modells der Entity mit seinen eigenen Daten (ein geteilter liest die des
    ! Vorrats), sonst nicht zugeordnet.
    function own_clip(entity_handle, animation) result(found)
        integer(c_int), intent(in) :: entity_handle, animation
        type(clip), pointer :: found

        type(model), pointer :: shown

        found => null()
        shown => animated_model(int(scene_entities%resolve(int(entity_handle)), c_int))
        if (.not. associated(shown)) return
        if (.not. allocated(shown%skeleton%clips)) return
        if (animation < 1 .or. animation > size(shown%skeleton%clips)) return
        found => shown%skeleton%clips(animation)
        if (associated(found%shared)) found => found%shared
    end function own_clip

    ! Bits dessen, was der Ablauf aus der Pose nimmt (1 x, 2 y, 4 z, 8 Gier); -1 ohne Entity oder Ablauf.
    function api_animation_root_motion(entity_handle, animation) result(mask)
        integer(c_int), intent(in) :: entity_handle, animation
        integer(c_int) :: mask

        type(clip), pointer :: found

        mask = -1
        found => own_clip(entity_handle, animation)
        if (.not. associated(found)) return
        mask = 0
        if (allocated(found%root_times)) mask = int(found%root_mask, c_int)
    end function api_animation_root_motion

    ! Weg der Wegspur von from bis to (clip_edits%root_delta) in root_values; 1 nur mit Spur, die die Pose
    ! verlässt (eine Spur nur für Abfragen bewegt keinen Körper: Die Pose trägt den Weg dann selbst).
    function api_animation_root_delta(entity_handle, animation, from, to, loop) result(found_trail)
        integer(c_int), intent(in) :: entity_handle, animation
        real(c_float), intent(in) :: from, to
        logical(c_bool), intent(in) :: loop
        integer(c_int) :: found_trail

        type(clip), pointer :: found

        found_trail = 0
        root_values = 0.0_c_float
        found => own_clip(entity_handle, animation)
        if (.not. associated(found)) return
        if (.not. allocated(found%root_times)) return
        if (found%root_mask == 0) return
        call root_delta(found%root_times, found%root_values, found%duration, from, to, logical(loop), root_values)
        found_trail = 1
    end function api_animation_root_delta

    ! Wohin die Wegspur nach seconds ab dem Anfang führt (auch eine Spur nur für Abfragen); 1 mit Spur.
    function api_animation_root_at(entity_handle, animation, seconds, loop) result(found_trail)
        integer(c_int), intent(in) :: entity_handle, animation
        real(c_float), intent(in) :: seconds
        logical(c_bool), intent(in) :: loop
        integer(c_int) :: found_trail

        type(clip), pointer :: found

        found_trail = 0
        root_values = 0.0_c_float
        found => own_clip(entity_handle, animation)
        if (.not. associated(found)) return
        if (.not. allocated(found%root_times)) return
        call root_delta(found%root_times, found%root_values, found%duration, 0.0_c_float, seconds, logical(loop), &
                        root_values)
        found_trail = 1
    end function api_animation_root_at

    function api_animation_root_values() result(address)
        type(c_ptr) :: address

        address = c_loc(root_values)
    end function api_animation_root_values

    ! Tempo in m/s, für das der Ablauf gemacht ist; 0 unbekannt.
    function api_animation_pace(entity_handle, animation) result(pace)
        integer(c_int), intent(in) :: entity_handle, animation
        real(c_float) :: pace

        type(clip), pointer :: found

        pace = 0.0_c_float
        found => own_clip(entity_handle, animation)
        if (associated(found)) pace = found%pace
    end function api_animation_pace

    ! Zahl der Wertkurven des Ablaufs; -1 ohne Entity oder Ablauf.
    function api_animation_curve_count(entity_handle, animation) result(count)
        integer(c_int), intent(in) :: entity_handle, animation
        integer(c_int) :: count

        type(clip), pointer :: found

        count = -1
        found => own_clip(entity_handle, animation)
        if (.not. associated(found)) return
        count = 0
        if (allocated(found%curves)) count = int(size(found%curves), c_int)
    end function api_animation_curve_count

    ! Name der Wertkurve curve (ab 1), "" ohne.
    function api_animation_curve_name(entity_handle, animation, curve) result(name)
        integer(c_int), intent(in) :: entity_handle, animation, curve
        type(c_ptr) :: name

        type(clip), pointer :: found

        name = shared_text("")
        found => own_clip(entity_handle, animation)
        if (.not. associated(found)) return
        if (.not. allocated(found%curves)) return
        if (curve < 1 .or. curve > size(found%curves)) return
        name = shared_text(found%curves(curve)%name)
    end function api_animation_curve_name

    ! Wert der Wertkurve curve (ab 1) zur Zeit seconds im Ablauf (clip_edits%curve_value); 0 ohne.
    function api_animation_curve_value(entity_handle, animation, curve, seconds) result(value)
        integer(c_int), intent(in) :: entity_handle, animation, curve
        real(c_float), intent(in) :: seconds
        real(c_float) :: value

        type(clip), pointer :: found

        value = 0.0_c_float
        found => own_clip(entity_handle, animation)
        if (.not. associated(found)) return
        if (.not. allocated(found%curves)) return
        if (curve < 1 .or. curve > size(found%curves)) return
        ! Ohne Tangente bleibt die Kurve linear (die drei Felder sind dann nicht angelegt).
        if (allocated(found%curves(curve)%tangents)) then
            value = curve_value(found%curves(curve)%times, found%curves(curve)%values, seconds, &
                                found%curves(curve)%tangents, found%curves(curve)%slopes_in, &
                                found%curves(curve)%slopes_out)
        else
            value = curve_value(found%curves(curve)%times, found%curves(curve)%values, seconds)
        end if
    end function api_animation_curve_value

end module api_animation
