! Skript-API: Glieder für Gliederpuppen. Ein Glied ist eine unsichtbare Entity mit einem frei drehenden Körper, die
! an einem Knoten einer Figur entsteht (Maße aus dessen Quader, Lage und Schwung aus der Pose) und der dieser Knoten
! von da an folgt (bind_node in engine_poses). Dazu das Gelenk zwischen zwei Gliedern, dessen Grenzen für die
! Ruhelage des Gerüsts gelten statt für die Pose des Augenblicks, und was die Schicht scripts/puppets.fnl vom Gerüst
! wissen muss (Knoten, Eltern, Eigenschaften aus der Datei).
! Die Engine kennt hier keine Puppe als Ganzes: Welche Knoten Glieder werden, mit welcher Form, Masse und welchen
! Gelenken, entscheidet die Schicht; gerechnet wird in der Körperwelt (bodies) wie für alle anderen Körper.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_puppets
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_int32_t, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: clip_hinges, only: hinge_signature, infer_hinge
    use, intrinsic :: iso_fortran_env, only: int64
    use :: api_physics, only: api_body_remove
    use :: animation, only: matrix_quaternion, node_find, pose_matrices
    use :: api_entities, only: api_despawn, api_detach, api_set_visible, api_spawn
    use :: api_models, only: model_number
    use :: bodies, only: BODY_DYNAMIC, JOINT_BALL, JOINT_CONE, JOINT_HINGE, SHAPE_BOX, SHAPE_CAPSULE
    use :: engine_poses, only: bind_node, clip_boundary, clip_pose, entity_pose, follow_limbs, set_clip_boundary, step_matrix, &
        set_partial_pose, partial_pose_root, guard_partial_carrier
    use :: engine_world, only: animation_duration, animation_loop, animation_speed, animation_time, drive_count, &
        drive_limb, drive_node, drive_offset, drive_owner, held_index, model_files, physics, scene_entities, shared_text, TICK
    use :: math3d, only: inverse_affine
    use :: meshes, only: FLOATS_PER_VERTEX
    use :: model_source, only: ALPHA_OPAQUE, source_model
    use :: models, only: model, offer_model
    use :: project, only: asset_path
    implicit none
    private

    public :: api_puppet_partial, api_puppet_spring
    public :: api_puppet_delay, api_animation_boundary, api_animation_boundary_time, api_hinge_from_clips, api_hinge_values
    real(c_float), target :: hinge_values(5) = 0.0_c_float
    type :: hinge_estimate
        character(len=:), allocatable :: path
        integer(int64) :: signature
        integer :: node, parent, reference
        real(c_float) :: supplied(3), measured(5)
        logical :: ok
    end type hinge_estimate
    type(hinge_estimate), allocatable :: hinge_cache(:)

    public :: api_limb, api_limb_joint, api_node_box, api_node_count, api_node_name, api_node_parent, api_node_properties

    ! Das Modell der Glieder: ein winziges Dreieck, das nie zu sehen ist (die Entity ist ausgeblendet). Entities
    ! brauchen ein Modell; dieses entsteht ohne Datei, damit auch ein gepacktes Spiel es hat.
    character(len=*), parameter :: LIMB_MODEL = "engine/limb"
    logical :: limb_model_made = .false.
    ! Eine Kapsel ist mindestens so lang (halbe Strecke zwischen den Kuppen), ein Glied mindestens so schwer.
    real(c_float), parameter :: SHORTEST = 1.0e-3_c_float, LIGHTEST = 1.0e-3_c_float
    ! Die Figur, deren Pose zuletzt noch aus ihrem Ablauf kam, als ihr erstes Glied entstand, und der Schritt der
    ! Körperwelt dabei: Nur solange beide stimmen, bekommen weitere Glieder ihren Schwung aus dem Ablauf (der
    ! läuft unter einer Puppe unsichtbar weiter und hat später nichts mehr mit ihrer Lage zu tun).
    integer :: fresh_figure = -1, fresh_step = -1
    ! Die Geschwindigkeit dessen, was diese Figur trug, als ihr erstes Glied entstand. Danach steht die Figur am Ort
    ! ihres ersten Glieds; ihr Weg in diesem Schritt wäre dann der Sprung dorthin.
    real(c_float) :: fresh_velocity(3) = 0.0_c_float
    ! Ergebnis von api_node_box: untere Ecke, obere Ecke, und 1, wenn der Knoten einen Quader hat.
    real(c_float), target :: node_box(7) = 0.0_c_float

contains

    ! Teilpose vor dem ersten Glied einschalten; leerer Name übernimmt die aktuelle Pose als ganze Puppe.
    function api_puppet_partial(figure_handle, root_name) result(ok)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: root_name
        logical(c_bool) :: ok
        type(model), pointer :: shown
        integer :: figure, root
        logical :: made

        ok = .false._c_bool
        shown => rigged(figure_handle)
        if (.not. associated(shown)) return
        figure = scene_entities%resolve(int(figure_handle))
        root = 0
        if (len_trim(root_name) > 0) then
            root = node_find(shown%skeleton, root_name)
            if (root == 0) return
        end if
        call set_partial_pose(figure, shown%skeleton, root, made)
        ok = made
    end function api_puppet_partial

    ! Feder zur laufenden Zielpose, einmal je Skriptschritt. Keine Heap-Felder oder Tabellen je Glied.
    ! Der masselose Elternkörper ist der kinematische Anker; die übrigen behalten Stöße und Kontakte.
    subroutine api_puppet_spring(figure_handle, stiffness, damping, seconds)
        integer(c_int), intent(in) :: figure_handle
        real(c_float), intent(in) :: stiffness, damping, seconds
        type(model), pointer :: shown
        real(c_float) :: goal(4, 4), next_goal(4, 4), actual(4, 4), back(4, 4)
        real(c_float) :: speed(3), spin(3), velocity(3), error(3), h, pull, drag, q(4), angle, sine
        integer :: figure, entry, limb, node, slot

        shown => rigged(figure_handle)
        if (.not. associated(shown)) return
        figure = scene_entities%resolve(int(figure_handle))
        if (partial_pose_root(figure) == 0) return
        if (.not. all(ieee_is_finite([stiffness, damping, seconds]))) return
        if (seconds <= 0.0_c_float) return
        h = min(seconds, TICK)
        pull = min(max(stiffness, 0.0_c_float), 0.25_c_float / h**2)
        drag = max(damping, 0.0_c_float)
        ! Automatische Felder einmal pro Aufruf, keine Speicheranforderung pro Glied.
        block
            real(c_float) :: animated(4, 4, size(shown%skeleton%parent)), later(4, 4, size(shown%skeleton%parent))
            call clip_pose(figure, shown%skeleton, animated)
            call clip_pose(figure, shown%skeleton, later, animation_time(figure) + h * animation_speed(figure))
            do entry = 1, drive_count
                if (drive_owner(entry) /= int(figure_handle)) cycle
                limb = scene_entities%resolve(drive_limb(entry))
                if (limb < 0) cycle
                node = drive_node(entry)
                slot = limb + 1
                call guard_partial_carrier(figure, physics%clique(slot))
                back = inverse_affine(drive_offset(:, :, entry))
                goal = matmul(scene_entities%world_matrix(figure + 1), matmul(animated(:, :, node), back))
                next_goal = matmul(scene_entities%world_matrix(figure + 1), matmul(later(:, :, node), back))
                actual = step_matrix(limb)
                speed = carried(figure) + (next_goal(1:3, 4) - goal(1:3, 4)) / h
                spin = turned(unit_axes(goal(1:3, 1:3)), unit_axes(next_goal(1:3, 1:3))) / h
                if (physics%inverse_mass(slot) <= 0.0_c_float) then
                    call scene_entities%set_transform(limb, goal(1:3, 4), [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                                      [1.0_c_float, 1.0_c_float, 1.0_c_float])
                    physics%spin(:, slot) = matrix_quaternion(unit_axes(goal(1:3, 1:3)))
                    physics%previous_spin(:, slot) = physics%spin(:, slot)
                    velocity = speed
                    physics%angular(:, slot) = spin
                else
                    velocity = [physics%velocity_x(slot), physics%velocity_y(slot), physics%velocity_z(slot)]
                    velocity = (velocity + h * (pull * (goal(1:3, 4) - actual(1:3, 4)) + drag * speed)) / &
                               (1.0_c_float + h * drag)
                    ! Quaternion statt Kreuzprodukt: auch ein Fehler von genau 180 Grad hat eine Achse.
                    q = matrix_quaternion(matmul(unit_axes(goal(1:3, 1:3)), transpose(unit_axes(actual(1:3, 1:3)))))
                    if (q(4) < 0.0_c_float) q = -q
                    sine = norm2(q(1:3))
                    error = 0.0_c_float
                    if (sine > 1.0e-7_c_float) then
                        angle = 2.0_c_float * atan2(sine, q(4))
                        error = q(1:3) * (angle / sine)
                    end if
                    physics%angular(:, slot) = (physics%angular(:, slot) + h * (pull * error + drag * spin)) / &
                                              (1.0_c_float + h * drag)
                    angle = norm2(physics%angular(:, slot))
                    if (angle > 30.0_c_float) physics%angular(:, slot) = physics%angular(:, slot) * (30.0_c_float / angle)
                end if
                physics%velocity_x(slot) = velocity(1)
                physics%velocity_y(slot) = velocity(2)
                physics%velocity_z(slot) = velocity(3)
                physics%wake(slot) = .true.
            end do
        end block
    end subroutine api_puppet_spring

    ! Start des ausdrücklichen Übergangs: Modell ohne Ortswechsel lösen, nur eine eigene Spielfigurkapsel
    ! entfernen. Der Ablauf bleibt damit am Trefferort verankert; keine springende oder fallende Kapsel.
    function api_puppet_delay(figure_handle, seconds) result(ok)
        integer(c_int), intent(in) :: figure_handle
        real(c_float), intent(in) :: seconds
        logical(c_bool) :: ok
        integer :: figure, carrier
        type(model), pointer :: shown

        ok = .false._c_bool
        figure = scene_entities%resolve(int(figure_handle))
        shown => rigged(figure_handle)
        if (.not. associated(shown)) return
        if (.not. ieee_is_finite(seconds)) return
        if (seconds < 0.0_c_float .or. seconds > animation_duration(figure)) return
        carrier = scene_entities%parent_of(figure + 1)
        call api_detach(figure_handle)
        if (carrier > 0) then
            if (physics%character(carrier)) call api_body_remove(int(scene_entities%handle_of(carrier - 1), c_int))
        end if
        if (physics%character(figure + 1)) call api_body_remove(figure_handle)
        call set_clip_boundary(figure, seconds)
        ok = .true._c_bool
    end function api_puppet_delay

    ! seconds < 0 gibt die Grenze zurück; sonst gilt sie nur für diesen Grundablauf (kein Neustart).
    subroutine api_animation_boundary(entity_handle, seconds)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: seconds
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. ieee_is_finite(seconds)) return
        call set_clip_boundary(entity, seconds)
    end subroutine api_animation_boundary

    function api_animation_boundary_time(entity_handle) result(seconds)
        integer(c_int), intent(in) :: entity_handle
        real(c_float) :: seconds
        integer :: entity

        seconds = -1.0_c_float
        entity = scene_entities%resolve(int(entity_handle))
        if (scene_entities%is_alive(entity)) seconds = clip_boundary(entity)
    end function api_animation_boundary_time

    ! Scharnier aus allen Abläufen: Ergebnis axis xyz, low, high (Grad), ohne Spielraum. supplied=0: Achse suchen.
    function api_hinge_from_clips(entity_handle, node_name, parent_name, reference, x, y, z) result(ok)
        integer(c_int), intent(in) :: entity_handle, reference
        character(len=*), intent(in) :: node_name, parent_name
        real(c_float), intent(in) :: x, y, z
        logical(c_bool) :: ok
        type(model), pointer :: shown
        integer :: node, parent, entity, entry, count
        integer(int64) :: signature
        character(len=:), allocatable :: path
        type(hinge_estimate), allocatable :: larger(:)
        logical :: found

        ok = .false._c_bool
        hinge_values = 0.0_c_float
        if (.not. all(ieee_is_finite([x, y, z]))) return
        shown => rigged(entity_handle)
        if (.not. associated(shown)) return
        node = node_find(shown%skeleton, node_name)
        parent = node_find(shown%skeleton, parent_name)
        entity = scene_entities%resolve(int(entity_handle))
        path = model_files%path_of(scene_entities%model_of(entity + 1))
        signature = hinge_signature(shown%skeleton)
        count = 0
        if (allocated(hinge_cache)) count = size(hinge_cache)
        do entry = 1, count
            if (hinge_cache(entry)%path /= path .or. hinge_cache(entry)%signature /= signature) cycle
            if (hinge_cache(entry)%node /= node .or. hinge_cache(entry)%parent /= parent &
                .or. hinge_cache(entry)%reference /= reference) cycle
            if (any(hinge_cache(entry)%supplied /= [x, y, z])) cycle
            hinge_values = hinge_cache(entry)%measured
            ok = hinge_cache(entry)%ok
            return
        end do
        call infer_hinge(shown%skeleton, node, parent, int(reference), [x, y, z], &
                         hinge_values(1:3), hinge_values(4), hinge_values(5), found)
        ok = found
        ! Einrichtung, kein Zeitschritt: Der Vorrat wächst nur bei einer neuen Modell/Knoten/Bezug/Achsen-Kombination.
        allocate (larger(count + 1))
        if (count > 0) larger(:count) = hinge_cache
        larger(count + 1) = hinge_estimate(path, signature, node, parent, int(reference), [x, y, z], hinge_values, found)
        call move_alloc(larger, hinge_cache)
    end function api_hinge_from_clips

    function api_hinge_values() result(address)
        type(c_ptr) :: address
        address = c_loc(hinge_values)
    end function api_hinge_values

    ! Verbindet das Glied am Knoten node_name der Figur mit dem am Knoten parent_name durch ein Gelenk (kind 1
    ! Kugelgelenk, 2 Scharnier, 3 Kegelgelenk) am Ursprung des Knotens node_name. axis steht im Raum dieses Knotens:
    ! beim Scharnier die Drehachse, beim Kegelgelenk die Richtung des Glieds. Die Grenzen (joint_set_limits,
    ! joint_set_cone) gelten gegenüber einer Bezugspose, nicht gegenüber der Pose, in der das Gelenk entsteht: Ein
    ! Knie, das mitten im Schritt gebeugt ist, hat seinen Anschlag trotzdem am gestreckten Bein. Die Bezugspose ist
    ! die Ruhelage des Gerüsts (reference 0) oder der Anfang des Bewegungsablaufs mit der Nummer reference (ab 1):
    ! für Dateien, deren Ruhelage keine brauchbare Haltung ist.
    ! Liefert die Nummer des Gelenks (wie joint_ball) oder -1.
    function api_limb_joint(figure_handle, node_name, parent_name, kind, axis_x, axis_y, axis_z, reference) result(joint)
        integer(c_int), intent(in) :: figure_handle, kind, reference
        character(len=*), intent(in) :: node_name, parent_name
        real(c_float), intent(in) :: axis_x, axis_y, axis_z
        integer(c_int) :: joint

        type(model), pointer :: shown
        real(c_float), allocatable :: rest(:, :, :)
        real(c_float) :: node_world(4, 4), axis(3), relative(3, 3)
        integer :: figure, node, parent, entry, other, limb, partner, made, i

        joint = -1
        if (kind /= JOINT_BALL .and. kind /= JOINT_HINGE .and. kind /= JOINT_CONE) return
        figure = scene_entities%resolve(int(figure_handle))
        if (.not. scene_entities%is_alive(figure)) return
        shown => model_files%loaded_model(scene_entities%model_of(figure + 1))
        if (.not. allocated(shown%skeleton)) return
        node = node_find(shown%skeleton, node_name)
        parent = node_find(shown%skeleton, parent_name)
        if (node == 0 .or. parent == 0 .or. node == parent) return
        entry = 0
        other = 0
        do i = 1, drive_count
            if (drive_owner(i) /= scene_entities%handle_of(figure)) cycle
            if (drive_node(i) == node) entry = i
            if (drive_node(i) == parent) other = i
        end do
        if (entry == 0 .or. other == 0) return
        limb = scene_entities%resolve(drive_limb(entry))
        partner = scene_entities%resolve(drive_limb(other))
        if (limb < 0 .or. partner < 0) return

        ! Der Knoten in der Welt, wie sein Glied ihn jetzt hält: sein Ursprung ist der Ort des Gelenks.
        node_world = matmul(step_matrix(limb), drive_offset(:, :, entry))
        axis = [axis_x, axis_y, axis_z]
        if (norm2(axis) < 1.0e-6_c_float) axis = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        axis = matmul(unit_axes(node_world(1:3, 1:3)), axis / norm2(axis))
        made = scene_entities%link_bodies(physics, int(kind), limb, partner, node_world(1:3, 4), axis)
        if (made == 0) return

        ! Die Bezugslage: wie beide Körper in der Ruhelage des Gerüsts zueinander stehen. Der Versatz vom Glied zum
        ! Knoten enthält, wie der Körper im Knoten liegt (eine Kapsel entlang dessen längster Achse).
        allocate (rest(4, 4, size(shown%skeleton%parent)))
        call pose_matrices(shown%skeleton, merge(int(reference), 0, reference >= 1 .and. reference <= size(shown%skeleton%clips)), &
                           0.0_c_float, rest)
        relative = matmul(matmul(unit_axes(drive_offset(1:3, 1:3, other)), transpose(unit_axes(rest(1:3, 1:3, parent)))), &
                          matmul(unit_axes(rest(1:3, 1:3, node)), transpose(unit_axes(drive_offset(1:3, 1:3, entry)))))
        call physics%refer_joint(made, relative)
        joint = int(made - 1, c_int)
    end function api_limb_joint

    ! Legt am Knoten node_name der Figur ein Glied an: eine unsichtbare Entity in der Mitte des Quaders des
    ! Knotens, mit dessen Lage und einem frei drehenden Körper in den Maßen des Quaders (shape 0: Kapsel entlang der
    ! längsten Achse des Quaders, ihr Radius das Mittel der beiden anderen halben Maße; 1: Quader), mit der Masse
    ! mass. Geschwindigkeit und Drehgeschwindigkeit kommen aus der Pose zu dieser und zur vorigen Zeit des Ablaufs,
    ! dazu die Bewegung dessen, woran die Figur hängt (sonst ihre eigene). Der Knoten folgt danach dem Glied.
    ! Liefert die Kennung des Glieds oder -1 (kein bewegtes Modell, kein solcher Knoten, kein Quader, kein Platz).
    function api_limb(figure_handle, node_name, shape, mass) result(id)
        integer(c_int), intent(in) :: figure_handle, shape
        character(len=*), intent(in) :: node_name
        real(c_float), intent(in) :: mass
        integer(c_int) :: id

        type(model), pointer :: shown
        real(c_float), allocatable :: now(:, :, :), moving(:, :, :), earlier(:, :, :)
        real(c_float) :: placed(4, 4), node_world(4, 4), axes(3, 3), stretch(3), middle(3), half(3), body_half(3)
        real(c_float) :: turn(3, 3), center(4), velocity(3), spin(3), before, radius, facing(3, 3), was(4), is(4), sample_step
        integer :: figure, node, zone, long, limb, k, kind
        logical :: ok, swinging

        id = -1
        figure = scene_entities%resolve(int(figure_handle))
        if (.not. scene_entities%is_alive(figure)) return
        shown => model_files%loaded_model(scene_entities%model_of(figure + 1))
        if (.not. allocated(shown%skeleton)) then
            print '(a)', "limb: Die Entity hat kein Modell mit Knoten (Bewegungsabläufen)."
            return
        end if
        node = node_find(shown%skeleton, node_name)
        if (node == 0) return
        zone = shown%node_boxes%find(node)
        if (zone == 0) then
            print '(3a)', "limb: Der Knoten „", node_name, "“ hat keinen Quader, aus dem das Glied seine Maße bekäme."
            return
        end if
        if (any(shown%node_boxes%high(:, zone) < shown%node_boxes%low(:, zone))) return

        ! Solange die Pose noch die des Ablaufs ist, kommt aus ihm auch der Schwung.
        if (held_index(figure) == 0 .or. partial_pose_root(figure) > 0) then
            fresh_figure = int(figure_handle)
            fresh_step = physics%step_number
            fresh_velocity = carried(figure)
        end if
        swinging = fresh_figure == int(figure_handle) .and. fresh_step == physics%step_number

        allocate (now(4, 4, size(shown%skeleton%parent)))
        call entity_pose(figure, shown%skeleton, now)
        placed = scene_entities%world_matrix(figure + 1)
        node_world = matmul(placed, now(:, :, node))
        do k = 1, 3
            stretch(k) = max(norm2(node_world(1:3, k)), 1.0e-6_c_float)
            axes(:, k) = node_world(1:3, k) / stretch(k)
        end do
        middle = 0.5_c_float * (shown%node_boxes%low(:, zone) + shown%node_boxes%high(:, zone))
        half = 0.5_c_float * (shown%node_boxes%high(:, zone) - shown%node_boxes%low(:, zone)) * stretch
        center = matmul(node_world, [middle, 1.0_c_float])

        ! turn: die Achsen des Körpers im Raum des Knotens. Ein Quader liegt wie der Knoten; die Strecke einer
        ! Kapsel (die y-Achse ihrer Lage) kommt auf die längste Achse des Quaders.
        turn = 0.0_c_float
        if (shape == 1) then
            kind = SHAPE_BOX
            body_half = half
            do k = 1, 3
                turn(k, k) = 1.0_c_float
            end do
        else
            kind = SHAPE_CAPSULE
            long = maxloc(half, dim=1)
            radius = 0.5_c_float * (sum(half) - half(long))
            body_half = [radius, max(half(long) - radius, SHORTEST), radius]
            ! Die Achsen reihum getauscht, damit es eine Drehung bleibt: y auf die lange Achse, z auf die nächste.
            turn(long, 2) = 1.0_c_float
            turn(modulo(long, 3) + 1, 3) = 1.0_c_float
            turn(modulo(long + 1, 3) + 1, 1) = 1.0_c_float
        end if

        call make_limb_model()
        id = api_spawn(LIMB_MODEL)
        if (id < 0) return
        limb = scene_entities%resolve(int(id))
        call api_set_visible(id, .false._c_bool)
        call scene_entities%set_transform(limb, center(1:3), [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                          [1.0_c_float, 1.0_c_float, 1.0_c_float])
        call physics%set_body(limb + 1, kind, body_half, .true.)
        physics%inverse_mass(limb + 1) = 1.0_c_float / max(mass, LIGHTEST)
        call physics%set_turning(limb + 1, .true., matrix_quaternion(matmul(axes, turn)))

        ! Schwung: der Weg dessen, woran die Figur hängt, und die Bewegung des Knotens im Ablauf seit dem vorigen
        ! Schritt (Ort der Mitte und Drehung), gedreht wie die Figur.
        velocity = 0.0_c_float
        spin = 0.0_c_float
        if (swinging) then
            velocity = fresh_velocity
            allocate (moving(4, 4, size(now, 3)), earlier(4, 4, size(now, 3)))
            sample_step = TICK
            before = animation_time(figure) - TICK * animation_speed(figure)
            if (clip_boundary(figure) >= 0.0_c_float) then
                ! Der neue Übergang läuft mit Tempo 1. Am Beginn ist nur das vorhandene Teilstück messbar.
                before = max(before, 0.0_c_float)
                sample_step = max(animation_time(figure) - before, tiny(1.0_c_float))
            end if
            if (before < 0.0_c_float) then
                before = merge(before + animation_duration(figure), 0.0_c_float, &
                               animation_loop(figure) .and. animation_duration(figure) > TICK)
            end if
            call clip_pose(figure, shown%skeleton, moving)
            call clip_pose(figure, shown%skeleton, earlier, max(before, 0.0_c_float))
            if (clip_boundary(figure) == 0.0_c_float) then
                ! after=0: Vorwärtsdifferenz aus dem Anfang und dem nächsten festen Zeitpunkt.
                sample_step = min(TICK, animation_duration(figure))
                sample_step = max(sample_step, tiny(1.0_c_float))
                call clip_pose(figure, shown%skeleton, moving, sample_step)
            end if
            is = matmul(moving(:, :, node), [middle, 1.0_c_float])
            was = matmul(earlier(:, :, node), [middle, 1.0_c_float])
            if (clip_boundary(figure) >= 0.0_c_float) then
                velocity = velocity + matmul(placed(1:3, 1:3), is(1:3) - was(1:3)) / sample_step
            else
                velocity = velocity + matmul(placed(1:3, 1:3), is(1:3) - was(1:3)) / TICK
            end if
            do k = 1, 3
                facing(:, k) = placed(1:3, k) / max(norm2(placed(1:3, k)), 1.0e-6_c_float)
            end do
            if (clip_boundary(figure) >= 0.0_c_float) then
                spin = matmul(facing, turned(unit_axes(earlier(1:3, 1:3, node)), &
                              unit_axes(moving(1:3, 1:3, node)))) / sample_step
            else
                spin = matmul(facing, turned(unit_axes(earlier(1:3, 1:3, node)), unit_axes(moving(1:3, 1:3, node)))) / TICK
            end if
        end if
        physics%velocity_x(limb + 1) = velocity(1)
        physics%velocity_y(limb + 1) = velocity(2)
        physics%velocity_z(limb + 1) = velocity(3)
        physics%angular(:, limb + 1) = spin

        call bind_node(figure, shown%skeleton, node, limb, ok)
        if (.not. ok) then
            call api_despawn(id)
            id = -1
            return
        end if
        ! Die Figur steht gleich am Ort ihres ersten Glieds, nicht erst nach dem nächsten Schritt.
        call follow_limbs()
    end function api_limb

    ! Der Quader am Knoten node_name im Raum des Knotens (siehe node_box_set in models): untere Ecke, obere Ecke,
    ! dann 1, wenn es ihn gibt (sonst alles 0). Gültig bis zum nächsten Aufruf.
    function api_node_box(figure_handle, node_name) result(address)
        integer(c_int), intent(in) :: figure_handle
        character(len=*), intent(in) :: node_name
        type(c_ptr) :: address

        type(model), pointer :: shown
        integer :: node, box

        address = c_loc(node_box)
        node_box = 0.0_c_float
        shown => rigged(figure_handle)
        if (.not. associated(shown)) return
        node = node_find(shown%skeleton, node_name)
        if (node == 0) return
        box = shown%node_boxes%find(node)
        if (box == 0) return
        node_box = [shown%node_boxes%low(:, box), shown%node_boxes%high(:, box), 1.0_c_float]
    end function api_node_box

    ! Zahl der Knoten im Gerüst des Modells der Entity; 0 ohne bewegtes Modell.
    function api_node_count(entity_handle) result(count)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: count

        type(model), pointer :: shown

        count = 0
        shown => rigged(entity_handle)
        if (associated(shown)) count = int(size(shown%skeleton%parent), c_int)
    end function api_node_count

    ! Name des Knotens mit der Nummer node (ab 0); NULL, wenn es ihn nicht gibt.
    function api_node_name(entity_handle, node) result(text)
        integer(c_int), intent(in) :: entity_handle, node
        type(c_ptr) :: text

        type(model), pointer :: shown

        text = c_null_ptr
        shown => rigged(entity_handle)
        if (.not. associated(shown)) return
        if (node < 0 .or. node >= size(shown%skeleton%parent) .or. .not. allocated(shown%skeleton%names)) return
        text = shared_text(trim(shown%skeleton%names(node + 1)))
    end function api_node_name

    ! Nummer des Elternknotens (ab 0) oder -1.
    function api_node_parent(entity_handle, node) result(parent)
        integer(c_int), intent(in) :: entity_handle, node
        integer(c_int) :: parent

        type(model), pointer :: shown

        parent = -1
        shown => rigged(entity_handle)
        if (.not. associated(shown)) return
        if (node < 0 .or. node >= size(shown%skeleton%parent)) return
        parent = int(shown%skeleton%parent(node + 1) - 1, c_int)
    end function api_node_parent

    ! Die Eigenschaften des Knotens aus der Datei als Zeilen Name=Wert; NULL, wenn er keine hat.
    function api_node_properties(entity_handle, node) result(text)
        integer(c_int), intent(in) :: entity_handle, node
        type(c_ptr) :: text

        type(model), pointer :: shown

        text = c_null_ptr
        shown => rigged(entity_handle)
        if (.not. associated(shown)) return
        if (node < 0 .or. node >= size(shown%skeleton%parent) .or. .not. allocated(shown%skeleton%properties)) return
        if (len_trim(shown%skeleton%properties(node + 1)) == 0) return
        text = shared_text(trim(shown%skeleton%properties(node + 1)))
    end function api_node_properties

    ! Das Modell der Entity mit dieser Kennung, wenn es ein Gerüst hat; sonst nichts.
    function rigged(entity_handle) result(shown)
        integer(c_int), intent(in) :: entity_handle
        type(model), pointer :: shown

        integer :: entity

        shown => null()
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        shown => model_files%loaded_model(scene_entities%model_of(entity + 1))
        if (.not. allocated(shown%skeleton)) shown => null()
    end function rigged

    ! Die Geschwindigkeit dessen, was die Figur figure (ab 0) trägt: der oberste, an dem sie hängt, sonst sie
    ! selbst. Mit beweglichem Körper dessen Geschwindigkeit, sonst der Weg seit dem Beginn dieses Schritts.
    function carried(figure) result(velocity)
        integer, intent(in) :: figure
        real(c_float) :: velocity(3)

        integer :: slot, parent, climbs

        slot = figure + 1
        do climbs = 1, 8
            parent = scene_entities%parent_of(slot)
            if (parent == 0) exit
            slot = parent
        end do
        if (physics%kind(slot) == BODY_DYNAMIC) then
            velocity = [physics%velocity_x(slot), physics%velocity_y(slot), physics%velocity_z(slot)]
        else
            velocity = scene_entities%step_shift(slot) / TICK
        end if
    end function carried

    ! Die Spalten einer Matrix auf Länge 1 (die Achsen ohne Größe).
    pure function unit_axes(matrix) result(axes)
        real(c_float), intent(in) :: matrix(3, 3)
        real(c_float) :: axes(3, 3)

        integer :: k

        do k = 1, 3
            axes(:, k) = matrix(:, k) / max(norm2(matrix(:, k)), 1.0e-12_c_float)
        end do
    end function unit_axes

    ! Die Drehung von der Lage from zur Lage to (Achsen als Spalten) als Achse mal Winkel im Bogenmaß.
    pure function turned(from, to) result(rotation)
        real(c_float), intent(in) :: from(3, 3), to(3, 3)
        real(c_float) :: rotation(3)

        real(c_float) :: change(3, 3), sine, angle

        change = matmul(to, transpose(from))
        rotation = 0.5_c_float * [change(3, 2) - change(2, 3), change(1, 3) - change(3, 1), change(2, 1) - change(1, 2)]
        sine = norm2(rotation)
        if (sine < 1.0e-7_c_float) then
            rotation = 0.0_c_float
            return
        end if
        angle = atan2(sine, 0.5_c_float * (change(1, 1) + change(2, 2) + change(3, 3) - 1.0_c_float))
        rotation = rotation * (angle / sine)
    end function turned

    ! Legt das Modell der Glieder an, wenn es noch keines gibt (siehe LIMB_MODEL).
    subroutine make_limb_model()
        type(source_model) :: made

        if (limb_model_made) return
        allocate (made%mesh%vertices(FLOATS_PER_VERTEX, 3), made%mesh%indices(3), made%parts(1))
        made%mesh%vertices = 0.0_c_float
        made%mesh%vertices(1, 2) = 1.0e-3_c_float
        made%mesh%vertices(3, 3) = -1.0e-3_c_float
        made%mesh%vertices(5, :) = 1.0_c_float
        made%mesh%indices = int([0, 1, 2], c_int32_t)
        made%parts(1)%material = "Glied"
        made%parts(1)%first_index = 0
        made%parts(1)%index_count = 3
        made%parts(1)%texture_path = ""
        made%parts(1)%alpha_mode = ALPHA_OPAQUE
        call offer_model(asset_path(LIMB_MODEL), made)
        limb_model_made = model_number(LIMB_MODEL) > 0
    end subroutine make_limb_model
end module api_puppets
