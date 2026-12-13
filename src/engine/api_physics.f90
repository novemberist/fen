! Skript-API: feste Körper und Strahlabfragen.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_physics
    use, intrinsic :: iso_c_binding, only: c_bool, c_f_pointer, c_float, c_int, c_int32_t, c_loc, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: impact_events, only: MAX_IMPACTS
    use :: rigid_contacts, only: MAX_POINTS, capsule_box, capsule_capsule, capsule_sphere, capsule_triangle, rotation_matrix
    use :: animation, only: matrix_quaternion
    use :: bodies, only: BODY_NONE, JOINT_BALL, JOINT_CONE, JOINT_HINGE, SHAPE_BOX, SHAPE_CAPSULE, SHAPE_SPHERE, SHAPE_MESH, BODY_DYNAMIC, SLOP, ray_hit, &
        FRICTION_GEOMETRIC, FRICTION_MULTIPLY
    use :: engine_world, only: TICK, last_ray, model_files, physics, scene_entities
    use :: prefetch, only: prefetch_collision_matches
    use :: models, only: model
    use :: engine_particles, only: note_static_change
    use :: query_exclusions, only: QUERY_EXCLUSIONS_LISTED, excluded_place_count, excluded_places, query_exclusions_build, &
        query_exclusions_forget
    implicit none
    private

    public :: api_capsule_clear, api_capsule_clear_hit, api_capsule_clear_body
    integer(c_int), save :: capsule_body = -1
    real(c_float), target, save :: capsule_hit(5) = 0.0_c_float
    public :: api_raycast_part, api_body_ground_part, api_body_ground_body
    public :: api_body_set_impacts, api_impact_count, api_impact_capacity, api_impact_field, api_impact_values, api_impact_dropped
    integer(c_int), save :: last_ray_part = 0

    public :: api_set_active_area, api_body_held
    public :: api_body_set_ccd, api_body_ccd, api_body_set_offset, api_body_offset, api_body_center
    public :: api_body_set_group, api_body_group
    public :: api_body_set_friction_combine
    public :: api_body_set_walkable_slope, api_body_walkable_slope
    public :: api_body_move_to, api_body_move_figure
    public :: api_body_asleep, api_body_set_limits, api_body_set_inertia, api_body_set_damping
    public :: api_ladder, api_ladder_remove, api_body_climbing, api_body_set_surface, api_body_surface, api_body_ground_surface
    public :: api_body_array, api_body_grounded, api_body_remove, api_body_set_box, api_body_set_capsule, &
        api_body_set_character, api_body_set_narrow_steps, api_body_set_gravity_scale, api_body_set_mesh, api_body_set_guided_mesh, api_body_set_mass, api_body_set_material, api_body_set_rolling, api_body_set_sphere, api_raycast, &
        api_body_apply_impulse, api_body_half, api_body_orientation, api_body_set_spin, api_body_set_turning, &
        api_joint_ball, api_joint_cone, api_joint_set_cone, api_joint_set_friction, api_joint_hinge, api_joint_remove, api_joint_set_limits, api_body_set_wind, api_joint_set_motor, api_joint_set_spring, &
        api_raycast_hit, api_raycast_body, api_set_gravity, api_set_bounce_threshold

contains

    ! 0-basierte Gelenkkennung aus api/script_api.txt als 1-basierter Platz des Rechens. Huge(int) liefe beim +1
    ! über; bodies%*_joint weist den Platz 0 ohnehin ab. Alle übrigen Werte bekommen +1.
    pure integer(c_int) function joint_slot(joint) result(slot)
        integer(c_int), intent(in) :: joint

        slot = 0
        if (joint < 0 .or. joint >= huge(joint)) return
        slot = joint + 1
    end function joint_slot

    subroutine api_body_set_ccd(entity_handle, on)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: on
        integer :: entity
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        call physics%set_ccd(entity + 1, logical(on))
    end subroutine api_body_set_ccd

    subroutine api_body_set_offset(entity_handle, x, y, z)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: x, y, z
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        ! Ein unbeweglicher Körper ändert damit seinen Grundriss (Deckung der Partikel).
        call note_static_change(entity + 1)
        call physics%set_offset(entity + 1, [x, y, z])
        call note_static_change(entity + 1)
    end subroutine api_body_set_offset

    function api_body_offset(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        real(c_float), save, target :: shift(3) = 0.0_c_float
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        shift = 0.0_c_float
        if (scene_entities%is_alive(entity)) then
            if (physics%kind(entity + 1) /= BODY_NONE) shift = physics%offset(:, entity + 1)
        end if
        address = c_loc(shift)
    end function api_body_offset

    ! Die Mitte der Form in der Welt (Ort plus Formversatz, wie die Körperwelt sie rechnet: entity_store%body_center);
    ! ohne Körper oder Versatz der Ort der Entity, dreimal 0 für eine Entity, die es nicht gibt.
    function api_body_center(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        real(c_float), save, target :: center(3) = 0.0_c_float
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        center = 0.0_c_float
        if (scene_entities%is_alive(entity)) center = scene_entities%body_center(physics, entity)
        address = c_loc(center)
    end function api_body_center

    function api_body_ccd(entity_handle) result(on)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: on
        integer :: entity
        on = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        on = logical(physics%ccd(entity + 1), c_bool)
    end function api_body_ccd

    subroutine api_body_set_impacts(entity_handle, minimum)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: minimum
        integer :: entity

        if (.not. ieee_is_finite(minimum)) return
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        call physics%set_impacts(entity + 1, minimum)
    end subroutine api_body_set_impacts

    function api_impact_count() result(count)
        integer(c_int) :: count

        count = 0
        if (allocated(physics%impacts)) count = int(physics%impacts%count, c_int)
    end function api_impact_count

    function api_impact_capacity() result(capacity)
        integer(c_int) :: capacity

        capacity = MAX_IMPACTS
    end function api_impact_capacity

    function api_impact_dropped() result(count)
        integer(c_int) :: count

        count = 0
        if (allocated(physics%impacts)) count = int(physics%impacts%dropped, c_int)
    end function api_impact_dropped

    function api_impact_field(index, field) result(value)
        integer(c_int), intent(in) :: index, field
        integer(c_int) :: value

        value = -1
        if (.not. allocated(physics%impacts)) return
        if (index < 0 .or. index >= physics%impacts%count) return
        associate (event => physics%impacts%events(index + 1))
            select case (field)
            case (0); value = int(event%body_handle, c_int)
            case (1); value = int(event%other_handle, c_int)
            case (2); value = int(event%surface, c_int)
            case (3); value = int(event%part, c_int)
            end select
        end associate
    end function api_impact_field

    function api_impact_values(index) result(address)
        integer(c_int), intent(in) :: index
        type(c_ptr) :: address
        real(c_float), save, target :: values(7) = 0.0_c_float

        ! Ein fester Ausgabepuffer, bis zum nächsten Aufruf gültig; keine Zeiger auf optionalen Speicher.
        values = 0.0_c_float
        address = c_loc(values)
        if (.not. allocated(physics%impacts)) return
        if (index < 0 .or. index >= physics%impacts%count) return
        associate (event => physics%impacts%events(index + 1))
            values = [event%speed, event%point, event%normal]
        end associate
    end function api_impact_values

    subroutine api_body_set_sphere(entity_handle, radius, dynamic)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: radius
        logical(c_bool), intent(in) :: dynamic

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        call note_static_change(int(entity) + 1)
        call physics%set_body(int(entity) + 1, SHAPE_SPHERE, [radius, radius, radius], logical(dynamic))
        call note_static_change(int(entity) + 1)
    end subroutine api_body_set_sphere

    subroutine api_body_set_box(entity_handle, half_x, half_y, half_z, dynamic)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: half_x, half_y, half_z
        logical(c_bool), intent(in) :: dynamic

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        call note_static_change(int(entity) + 1)
        call physics%set_body(int(entity) + 1, SHAPE_BOX, [half_x, half_y, half_z], logical(dynamic))
        call note_static_change(int(entity) + 1)
    end subroutine api_body_set_box

    subroutine api_body_set_capsule(entity_handle, radius, height, dynamic)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: radius, height
        logical(c_bool), intent(in) :: dynamic
        integer :: flags, surface
        logical :: narrow

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        ! Wer auf einem Absatz steht, berührt ihn nicht; ohne den Bodenstand fiele die Figur beim Haltungswechsel.
        narrow = physics%narrow_steps(int(entity) + 1)
        if (narrow) then
            flags = physics%footing(int(entity) + 1)
            surface = physics%ground_surface(int(entity) + 1)
        end if
        ! Die Körperwelt führt Radius und halbe Länge der Strecke zwischen den Kuppen.
        call note_static_change(int(entity) + 1)
        call physics%set_body(int(entity) + 1, SHAPE_CAPSULE, &
                              [radius, max(0.5_c_float * height - radius, 0.0_c_float), radius], logical(dynamic))
        call note_static_change(int(entity) + 1)
        if (narrow) call physics%restore_footing(int(entity) + 1, flags, surface)
    end subroutine api_body_set_capsule

    ! Reine Platzprüfung: keine Probe-Entity, keine Änderung an Körpern oder Strahlpuffern.
    ! Berührung zählt als frei; Bodenauflage darf die Duldung des Lösers nutzen, andere Flächen nur 0,1 mm.
    function api_capsule_clear(x, y, z, radius, height, ignore_handle, ignore_group) result(clear)
        real(c_float), intent(in) :: x, y, z, radius, height
        integer(c_int), intent(in) :: ignore_handle, ignore_group
        logical(c_bool) :: clear
        real(c_float), parameter :: UP(3) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        real(c_float), parameter :: SLACK = 1.0e-4_c_float
        real(c_float) :: center(3), other(3), half(3), axes(3, 3), along(3), length, angle
        real(c_float) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS), extent(3), unit(3), distance, allowed
        integer :: slot, ignored, count, net, triangle, axis, sign
        real(c_float), pointer :: scales(:), headings(:)
        logical :: touching, interior, free_turn, struck, back, enclosed

        clear = .false.
        capsule_body = -1
        capsule_hit = 0.0_c_float
        if (.not. all(ieee_is_finite([x, y, z, radius, height]))) return
        if (radius <= 0.0_c_float .or. height < 2.0_c_float * radius) return
        center = [x, y, z]
        extent = [radius, 0.5_c_float * height, radius]
        length = 0.5_c_float * height - radius
        ignored = scene_entities%resolve(int(ignore_handle)) + 1
        call c_f_pointer(scene_entities%array_address(6), scales, [scene_entities%capacity()])
        call c_f_pointer(scene_entities%array_address(4), headings, [scene_entities%capacity()])
        do slot = 1, scene_entities%slot_count()
            if (.not. scene_entities%is_alive(slot - 1)) cycle
            if (slot == ignored .or. physics%kind(slot) == BODY_NONE) cycle
            if (ignore_group > 0) then
                if (physics%clique(slot) == ignore_group) cycle
            end if
            other = scene_entities%body_center(physics, slot - 1)
            half = physics%half(:, slot) * scales(slot)
            count = 0
            if (physics%shape(slot) == SHAPE_MESH) then
                net = physics%mesh_index(slot)
                if (net <= 0) return
                associate (mesh => physics%meshes(net))
                    if (any(center + extent < mesh%low) .or. any(center - extent > mesh%high)) cycle
                    ! Eine Kapsel ganz im Inneren einer geschlossenen Hülle berührt keine Fläche.
                    ! In allen sechs Achsenrichtungen muss der nächste Treffer ein Austritt sein.
                    enclosed = .true.
                    do axis = 1, 3
                        do sign = -1, 1, 2
                            unit = 0.0_c_float
                            unit(axis) = real(sign, c_float)
                            call mesh%raycast(center, unit, norm2(mesh%high - mesh%low) + 1.0_c_float, &
                                              struck, distance, normal, back)
                            if (.not. struck .or. .not. back) enclosed = .false.
                        end do
                    end do
                    if (enclosed) then
                        capsule_body = int(scene_entities%handle_of(slot - 1), c_int)
                        capsule_hit = [-1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float]
                        return
                    end if
                    ! Alle passenden Dreiecke: kein stilles Abschneiden wie bei den Kontaktlisten des Lösers.
                    do triangle = 1, size(mesh%corner, 3)
                        if (any(center + extent < minval(mesh%corner(:, :, triangle), dim=2))) cycle
                        if (any(center - extent > maxval(mesh%corner(:, :, triangle), dim=2))) cycle
                        call capsule_triangle(center, UP, length, radius, mesh%corner(:, :, triangle), &
                                              mesh%normal(:, triangle), 0.0_c_float, count, points, normal, depths, interior)
                        if (count > 0) then
                            allowed = SLACK
                            if (-normal(2) >= cos(0.25_c_float * acos(-1.0_c_float))) allowed = SLOP + SLACK
                            if (any(depths(:count) > allowed)) then
                                capsule_body = int(scene_entities%handle_of(slot - 1), c_int)
                                capsule_hit = [maxval(depths(:count)), normal, real(triangle, c_float)]
                                return
                            end if
                        end if
                    end do
                end associate
                cycle
            end if
            free_turn = physics%turns(slot) .and. physics%kind(slot) == BODY_DYNAMIC &
                        .and. (physics%inverse_mass(slot) > 0.0_c_float .or. physics%posed(slot)) &
                        .and. .not. physics%character(slot)
            along = UP
            if (free_turn) then
                axes = rotation_matrix(physics%spin(:, slot))
                along = axes(:, 2)
            else
                angle = 0.0_c_float
                if (physics%shape(slot) == SHAPE_BOX) then
                    if (physics%kind(slot) /= BODY_DYNAMIC .or. physics%inverse_mass(slot) == 0.0_c_float) &
                        angle = headings(slot)
                end if
                axes = reshape([cos(angle), 0.0_c_float, -sin(angle), 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                                sin(angle), 0.0_c_float, cos(angle)], [3, 3])
            end if
            select case (physics%shape(slot))
            case (SHAPE_BOX)
                call capsule_box(center, UP, length, radius, other, axes, half, 0.0_c_float, count, points, normal, depths)
            case (SHAPE_CAPSULE)
                call capsule_capsule(center, UP, length, radius, other, along, half(2), half(1), 0.0_c_float, &
                                     count, points, normal, depths)
            case (SHAPE_SPHERE)
                call capsule_sphere(center, UP, length, radius, other, half(1), 0.0_c_float, touching, &
                                    points(:, 1), normal, depths(1))
                if (touching) count = 1
            case default
                return
            end select
            if (count > 0) then
                allowed = SLACK
                if (-normal(2) >= cos(0.25_c_float * acos(-1.0_c_float))) allowed = SLOP + SLACK
                if (any(depths(:count) > allowed)) then
                    capsule_body = int(scene_entities%handle_of(slot - 1), c_int)
                    capsule_hit = [maxval(depths(:count)), normal, 0.0_c_float]
                    return
                end if
            end if
        end do
        clear = .true.
    end function api_capsule_clear

    function api_capsule_clear_body() result(entity)
        integer(c_int) :: entity
        entity = capsule_body
    end function api_capsule_clear_body

    function api_capsule_clear_hit() result(address)
        type(c_ptr) :: address
        address = c_loc(capsule_hit)
    end function api_capsule_clear_hit

    function api_body_set_mesh(entity_handle) result(ok)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: ok

        type(model), pointer :: shape
        integer :: entity, k, net
        integer(c_int32_t), allocatable :: parts(:)
        character(len=:), allocatable :: path

        ok = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        shape => model_files%loaded_model(scene_entities%model_of(entity + 1))
        if (.not. allocated(shape%collision_points)) then
            print '(a)', "body_set_mesh: Das Modell der Entity hat kein starres Netz (bewegt oder nicht ladbar)"
            return
        end if
        ! Ohne vollständige Materialbereiche (etwa Gelände ohne Schürze) gilt der bisherige Netzweg.
        parts = shape%collision_parts()
        path = model_files%path_of(scene_entities%model_of(entity + 1))
        call note_static_change(entity + 1)
        if (size(parts) > 0) then
            call physics%set_mesh(entity + 1, shape%collision_points, shape%collision_indices, &
                                  scene_entities%matrix_of(entity), parts, prepared=shape%collision_tree)
        else
            call physics%set_mesh(entity + 1, shape%collision_points, shape%collision_indices, &
                                  scene_entities%matrix_of(entity), prepared=shape%collision_tree)
        end if
        net = physics%mesh_index(entity + 1)
        if(net>0.and..not.allocated(shape%collision_tree)) then
            if(prefetch_collision_matches(path,scene_entities%matrix_of(entity),.false.)) then
                allocate(shape%collision_tree)
                call shape%collision_tree%capture(physics%meshes(net),scene_entities%matrix_of(entity), &
                    .false.,input_triangles=size(shape%collision_indices)/3)
            end if
        end if
        if (net > 0 .and. size(parts) > 0) then
            physics%meshes(net)%model_path = path
            allocate (physics%meshes(net)%materials(size(shape%parts)))
            do k = 1, size(shape%parts)
                physics%meshes(net)%materials(k)%name = shape%parts(k)%material
                physics%meshes(net)%materials(k)%surface = model_files%surface_for(path, shape%parts(k)%material)
            end do
        end if
        call note_static_change(entity + 1)
        ok = .true.
    end function api_body_set_mesh

    ! Geführter Netz-Körper: erst wie body_set_mesh aus dem Modell, so wie die Entity jetzt steht, dann geht das Netz
    ! mit ihr mit (body_world%guide_mesh), mit Ort, Größe und jeder Drehung. Kein eigener Kontaktlöser: Gegen die
    ! mitbewegten Dreiecke rechnen dieselben Kontakte und Strahlen wie gegen ein unbewegliches Netz.
    function api_body_set_guided_mesh(entity_handle) result(ok)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: ok

        integer :: entity, slot
        real(c_float), pointer :: headings(:), scales(:), pitches(:), rolls(:)

        ok = .false.
        if (.not. api_body_set_mesh(entity_handle)) return
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        slot = entity + 1
        call c_f_pointer(scene_entities%array_address(6), scales, [scene_entities%capacity()])
        call c_f_pointer(scene_entities%array_address(4), headings, [scene_entities%capacity()])
        call c_f_pointer(scene_entities%array_address(3), pitches, [scene_entities%capacity()])
        call c_f_pointer(scene_entities%array_address(5), rolls, [scene_entities%capacity()])
        ok = logical(physics%guide_mesh(slot, scene_entities%position_of(entity), headings(slot), scales(slot), &
                                        pitches(slot), rolls(slot)), c_bool)
        ! Der Platz zählt nicht mehr zum Unbeweglichen (Partikel, vorsortierte Spalten).
        call note_static_change(slot)
    end function api_body_set_guided_mesh

    subroutine api_body_set_character(entity_handle, step_height, max_slope_degrees)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: step_height, max_slope_degrees

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        call physics%set_character(int(entity) + 1, step_height, max_slope_degrees * RADIANS)
    end subroutine api_body_set_character

    subroutine api_body_set_narrow_steps(entity_handle, narrow)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: narrow

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        call physics%set_narrow_steps(entity + 1, logical(narrow))
    end subroutine api_body_set_narrow_steps

    subroutine api_body_remove(entity_handle)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (scene_entities%is_alive(int(entity))) then
            call note_static_change(int(entity) + 1)
            call physics%clear(int(entity) + 1)
        end if
    end subroutine api_body_remove

    subroutine api_body_set_mass(entity_handle, mass)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: mass

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        ! Ein geführtes Netz bleibt ohne Masse (body_set_guided_mesh).
        if (physics%kind(entity + 1) == BODY_DYNAMIC .and. physics%shape(entity + 1) == SHAPE_MESH) return
        physics%inverse_mass(entity + 1) = merge(1.0_c_float / max(mass, 1.0e-6_c_float), 0.0_c_float, mass > 0.0_c_float)
        ! Mit Masse folgt ein Körper keinen Posezielen mehr; er dreht frei weiter, wo er steht.
        if (mass > 0.0_c_float .and. physics%posed(entity + 1)) call physics%set_posed(entity + 1, .false.)
    end subroutine api_body_set_mass

    subroutine api_body_set_material(entity_handle, bounce, friction)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: bounce, friction

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. scene_entities%is_alive(int(entity))) return
        physics%bounce(entity + 1) = min(max(bounce, 0.0_c_float), 1.0_c_float)
        physics%friction(entity + 1) = max(friction, 0.0_c_float)
    end subroutine api_body_set_material

    ! Regel des Körpers für die Reibung eines Kontakts (0 geometrisches Mittel, 1 Mittel, 2 Produkt);
    ! andere Zahlen werden auf diesen Bereich gezogen.
    subroutine api_body_set_friction_combine(entity_handle, rule)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int), intent(in) :: rule

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        physics%friction_combine(entity + 1) = min(max(int(rule), FRICTION_GEOMETRIC), FRICTION_MULTIPLY)
    end subroutine api_body_set_friction_combine

    subroutine api_body_set_rolling(entity_handle, rolling)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        logical(c_bool), intent(in) :: rolling

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (scene_entities%is_alive(int(entity))) physics%rolls(entity + 1) = logical(rolling)
    end subroutine api_body_set_rolling

    subroutine api_body_set_turning(entity_handle, turning)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: turning

        real(c_float) :: m(4, 4), axes(3, 3)
        integer :: entity, slot, k

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        slot = entity + 1
        ! Die Lage beginnt mit der Drehung der Entity. Von da an führt sie die Physik; die Entity selbst steht
        ! ungedreht, damit sich beides im Bild nicht überlagert.
        m = scene_entities%matrix_of(entity)
        do k = 1, 3
            axes(:, k) = m(1:3, k) / max(norm2(m(1:3, k)), 1.0e-12_c_float)
        end do
        call physics%set_turning(slot, logical(turning), matrix_quaternion(axes))
        if (.not. physics%turns(slot)) return
        call scene_entities%clear_rotation(entity)
    end subroutine api_body_set_turning

    ! Poseziel. Der erste Aufruf für einen Körper ohne Masse schaltet ihn frei drehend (Lage aus der Drehung der
    ! Entity wie api_body_set_turning) und in den Betrieb mit Posezielen.
    function api_body_move_to(entity_handle, x, y, z, qx, qy, qz, qw) result(ok)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: x, y, z, qx, qy, qz, qw
        logical(c_bool) :: ok

        integer :: entity, slot

        ok = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        slot = entity + 1
        if (.not. physics%posed(slot)) then
            if (physics%kind(slot) /= BODY_DYNAMIC .or. physics%inverse_mass(slot) > 0.0_c_float) return
            if (physics%character(slot) .or. physics%shape(slot) == SHAPE_MESH) return
            if (.not. physics%turns(slot)) call api_body_set_turning(entity_handle, .true._c_bool)
            call physics%set_posed(slot, .true.)
            if (.not. physics%posed(slot)) return
        end if
        ok = logical(physics%pose_to(slot, [x, y, z], [qx, qy, qz, qw]), c_bool)
    end function api_body_move_to

    ! Die Spielfigur synchron um einen Weg bewegen; der Weg gilt in einem Schritt der Spiellogik (TICK).
    function api_body_move_figure(entity_handle, dx, dy, dz) result(flags)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: dx, dy, dz
        integer(c_int) :: flags

        flags = int(scene_entities%sweep_figure(physics, scene_entities%resolve(int(entity_handle)), [dx, dy, dz], TICK), &
                    c_int)
    end function api_body_move_figure

    subroutine api_body_set_spin(entity_handle, x, y, z)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: x, y, z

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. physics%turns(entity + 1)) return
        physics%angular(:, entity + 1) = [x, y, z]
        physics%wake(entity + 1) = .true.
    end subroutine api_body_set_spin

    subroutine api_body_apply_impulse(entity_handle, impulse_x, impulse_y, impulse_z, point_x, point_y, point_z)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: impulse_x, impulse_y, impulse_z, point_x, point_y, point_z

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        call scene_entities%push_body(physics, entity, [impulse_x, impulse_y, impulse_z], [point_x, point_y, point_z])
    end subroutine api_body_apply_impulse

    ! Nur der ausdrücklich angegebene Weltanker wird als -1 an die Körperwelt weitergereicht.
    integer function joint_partner(handle) result(partner)
        integer(c_int), intent(in) :: handle

        partner = -1
        if (handle == -1_c_int) return
        partner = scene_entities%resolve(int(handle))
        if (partner < 0) partner = -2
    end function joint_partner

    function api_joint_ball(entity_handle, other_handle, x, y, z) result(joint)
        integer(c_int), intent(in) :: entity_handle, other_handle
        real(c_float), intent(in) :: x, y, z
        integer(c_int) :: joint

        joint = int(scene_entities%link_bodies(physics, JOINT_BALL, scene_entities%resolve(int(entity_handle)), &
                                               joint_partner(other_handle), [x, y, z], &
                                               [0.0_c_float, 1.0_c_float, 0.0_c_float]) - 1, c_int)
    end function api_joint_ball

    function api_joint_hinge(entity_handle, other_handle, x, y, z, axis_x, axis_y, axis_z) result(joint)
        integer(c_int), intent(in) :: entity_handle, other_handle
        real(c_float), intent(in) :: x, y, z, axis_x, axis_y, axis_z
        integer(c_int) :: joint

        joint = int(scene_entities%link_bodies(physics, JOINT_HINGE, scene_entities%resolve(int(entity_handle)), &
                                               joint_partner(other_handle), [x, y, z], &
                                               [axis_x, axis_y, axis_z]) - 1, c_int)
    end function api_joint_hinge

    function api_joint_cone(entity_handle, other_handle, x, y, z, axis_x, axis_y, axis_z, swing_degrees, twist_degrees) result(joint)
        integer(c_int), intent(in) :: entity_handle, other_handle
        real(c_float), intent(in) :: x, y, z, axis_x, axis_y, axis_z, swing_degrees, twist_degrees
        integer(c_int) :: joint

        joint = int(scene_entities%link_bodies(physics, JOINT_CONE, scene_entities%resolve(int(entity_handle)), &
                                               joint_partner(other_handle), [x, y, z], &
                                               [axis_x, axis_y, axis_z]) - 1, c_int)
        if (joint >= 0) call api_joint_set_cone(joint, swing_degrees, twist_degrees, 0.0_c_float, 0.0_c_float)
    end function api_joint_cone

    subroutine api_joint_set_cone(joint, swing_degrees, twist_degrees, tilt_x_degrees, tilt_z_degrees)
        integer(c_int), intent(in) :: joint
        real(c_float), intent(in) :: swing_degrees, twist_degrees, tilt_x_degrees, tilt_z_degrees

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        call physics%cone_joint(joint_slot(int(joint)), swing_degrees * RADIANS, twist_degrees * RADIANS, tilt_x_degrees * RADIANS, &
                                tilt_z_degrees * RADIANS)
    end subroutine api_joint_set_cone

    subroutine api_joint_set_friction(joint, torque)
        integer(c_int), intent(in) :: joint
        real(c_float), intent(in) :: torque

        call physics%rub_joint(joint_slot(int(joint)), torque)
    end subroutine api_joint_set_friction

    subroutine api_joint_remove(joint)
        integer(c_int), intent(in) :: joint

        call physics%remove_joint(joint_slot(int(joint)))
    end subroutine api_joint_remove

    subroutine api_joint_set_limits(joint, low_degrees, high_degrees)
        integer(c_int), intent(in) :: joint
        real(c_float), intent(in) :: low_degrees, high_degrees

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        call physics%limit_joint(joint_slot(int(joint)), low_degrees * RADIANS, high_degrees * RADIANS)
    end subroutine api_joint_set_limits

    subroutine api_joint_set_spring(joint, rest_degrees, stiffness, damping)
        integer(c_int), intent(in) :: joint
        real(c_float), intent(in) :: rest_degrees, stiffness, damping

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        call physics%spring_joint(joint_slot(int(joint)), rest_degrees * RADIANS, stiffness, damping)
    end subroutine api_joint_set_spring

    subroutine api_joint_set_motor(joint, degrees_per_second, torque)
        integer(c_int), intent(in) :: joint
        real(c_float), intent(in) :: degrees_per_second, torque

        real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float

        call physics%drive_joint(joint_slot(int(joint)), degrees_per_second * RADIANS, torque)
    end subroutine api_joint_set_motor

    function api_body_half(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        real(c_float), save, target :: extent(3) = 0.0_c_float
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        extent = 0.0_c_float
        if (scene_entities%is_alive(entity)) then
            if (physics%kind(entity + 1) /= BODY_NONE) extent = physics%half(:, entity + 1)
        end if
        address = c_loc(extent)
    end function api_body_half

    function api_body_orientation(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        real(c_float), save, target :: orientation(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        orientation = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        if (scene_entities%is_alive(entity)) orientation = physics%spin(:, entity + 1)
        address = c_loc(orientation)
    end function api_body_orientation

    subroutine api_body_set_wind(entity_handle, share)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: share

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        physics%wind_share(entity + 1) = max(share, 0.0_c_float)
        physics%wake(entity + 1) = .true.
    end subroutine api_body_set_wind

    subroutine api_body_set_gravity_scale(entity_handle, factor)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        real(c_float), intent(in) :: factor

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        if (.not. ieee_is_finite(factor)) return
        if (scene_entities%is_alive(int(entity))) physics%gravity_scale(entity + 1) = factor
    end subroutine api_body_set_gravity_scale

    function api_body_grounded(entity_handle) result(grounded)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        logical(c_bool) :: grounded

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        grounded = .false.
        if (scene_entities%is_alive(int(entity))) grounded = physics%grounded(entity + 1)
    end function api_body_grounded

    subroutine api_body_set_surface(entity_handle, surface)
        integer(c_int), intent(in) :: entity_handle, surface

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (scene_entities%is_alive(entity)) physics%surface(entity + 1) = int(surface)
    end subroutine api_body_set_surface

    ! Gruppen der Körperwelt (set_group in bodies): Glieder stoßen nicht aneinander und schlafen, wachen und ruhen
    ! außerhalb des aktiven Bereichs nur gemeinsam.
    subroutine api_body_set_group(entity_handle, group)
        integer(c_int), intent(in) :: entity_handle, group

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (scene_entities%is_alive(entity)) call physics%set_group(entity + 1, int(group))
    end subroutine api_body_set_group

    function api_body_group(entity_handle) result(group)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: group

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        group = 0
        if (scene_entities%is_alive(entity)) group = int(physics%clique(entity + 1), c_int)
    end function api_body_group

    function api_body_asleep(entity_handle) result(asleep)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: asleep

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        asleep = .false.
        if (scene_entities%is_alive(entity)) asleep = physics%asleep(entity + 1)
    end function api_body_asleep

    ! Grenzen für Tempo und Drehgeschwindigkeit (Grad pro Sekunde) des Körpers; 0 oder weniger: keine.
    subroutine api_body_set_limits(entity_handle, speed, spin)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: speed, spin

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        physics%speed_cap(entity + 1) = max(speed, 0.0_c_float)
        physics%spin_cap(entity + 1) = max(spin, 0.0_c_float) * atan(1.0_c_float) / 45.0_c_float
    end subroutine api_body_set_limits

    ! Dämpfung des Körpers: der Anteil seines Tempos und seiner Drehung, den er je Sekunde verliert (0: keine;
    ! Vorgabe 0 und 0,1). Die Winkeldämpfung ersetzt die Vorgabe, sie kommt nicht dazu.
    subroutine api_body_set_damping(entity_handle, linear, angular)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: linear, angular

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        physics%drag(entity + 1) = max(linear, 0.0_c_float)
        physics%spin_drag(entity + 1) = max(angular, 0.0_c_float)
    end subroutine api_body_set_damping

    ! Macht einen frei drehenden Körper um diesen Faktor träger gegen Drehen (1: wie Form und Masse es ergeben);
    ! mit floor ist jede seiner Trägheiten mindestens dieser Anteil der größten (0: wie die Form es ergibt).
    subroutine api_body_set_inertia(entity_handle, factor, floor)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: factor, floor

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        physics%inertia_scale(entity + 1) = merge(factor, 1.0_c_float, factor > 1.0e-3_c_float)
        physics%inertia_floor(entity + 1) = min(max(floor, 0.0_c_float), 1.0_c_float)
        physics%wake(entity + 1) = .true.
    end subroutine api_body_set_inertia

    ! Spielfiguren stehen auf diesem Körper bis zur Neigung degrees, auch wenn ihre eigene Grenze flacher ist
    ! (0 nimmt es zurück). Das Gitter der Wegfindung nimmt seine Flächen bis dahin als Boden: Ändert sich der Wert an
    ! einem unbeweglichen Körper, gilt das für ein Gitter mit watch wie ein neuer Körper (note_static_change).
    subroutine api_body_set_walkable_slope(entity_handle, degrees)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: degrees

        real(c_float), parameter :: RADIANS = acos(-1.0_c_float) / 180.0_c_float
        real(c_float) :: before
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. ieee_is_finite(degrees)) return
        before = physics%slope_override(entity + 1)
        call physics%set_walkable_slope(entity + 1, degrees * RADIANS)
        if (physics%slope_override(entity + 1) /= before) call note_static_change(entity + 1)
    end subroutine api_body_set_walkable_slope

    ! Die eigene begehbare Neigung des Körpers in Grad (0: keine).
    function api_body_walkable_slope(entity_handle) result(degrees)
        integer(c_int), intent(in) :: entity_handle
        real(c_float) :: degrees

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        degrees = 0.0_c_float
        if (.not. scene_entities%is_alive(entity)) return
        if (physics%slope_override(entity + 1) > 1.0_c_float) return
        degrees = acos(physics%slope_override(entity + 1)) * 180.0_c_float / acos(-1.0_c_float)
    end function api_body_walkable_slope

    function api_body_surface(entity_handle) result(surface)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: surface

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        surface = 0
        if (scene_entities%is_alive(entity)) surface = int(physics%surface(entity + 1), c_int)
    end function api_body_surface

    function api_body_ground_surface(entity_handle) result(surface)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: surface

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        surface = -1
        if (.not. scene_entities%is_alive(entity)) return
        if (physics%grounded(entity + 1)) surface = int(physics%ground_surface(entity + 1), c_int)
    end function api_body_ground_surface

    function api_ladder(min_x, min_y, min_z, max_x, max_y, max_z) result(ladder)
        real(c_float), intent(in) :: min_x, min_y, min_z, max_x, max_y, max_z
        integer(c_int) :: ladder

        ladder = int(physics%add_ladder([min_x, min_y, min_z], [max_x, max_y, max_z]), c_int)
    end function api_ladder

    subroutine api_ladder_remove(ladder)
        integer(c_int), intent(in) :: ladder

        call physics%remove_ladder(int(ladder))
    end subroutine api_ladder_remove

    function api_body_climbing(entity_handle) result(climbing)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: climbing

        integer(c_int) :: entity

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        climbing = .false.
        if (scene_entities%is_alive(int(entity))) climbing = physics%climbing(entity + 1)
    end function api_body_climbing

    subroutine api_set_active_area(min_x, min_z, max_x, max_z)
        real(c_float), intent(in) :: min_x, min_z, max_x, max_z

        call physics%set_active_area([min_x, min_z], [max_x, max_z])
    end subroutine api_set_active_area

    function api_body_held(entity_handle) result(held)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool) :: held

        integer(c_int) :: entity

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        held = .false.
        if (scene_entities%is_alive(int(entity))) held = physics%held(entity + 1)
    end function api_body_held

    function api_body_array(component) result(address)
        integer(c_int), intent(in) :: component
        type(c_ptr) :: address

        address = physics%velocity_address(int(component))
    end function api_body_array

    subroutine api_set_gravity(x, y, z)
        real(c_float), intent(in) :: x, y, z

        if (all(ieee_is_finite([x, y, z]))) physics%gravity = [x, y, z]
    end subroutine api_set_gravity

    ! Unter dieser Annäherung (m/s) prallt kein Kontakt zurück; negative Werte gelten als 0.
    subroutine api_set_bounce_threshold(speed)
        real(c_float), intent(in) :: speed

        if (speed /= speed) return ! NaN: Schwelle bleibt (max mit NaN ist bei gfortran nicht festgelegt)
        physics%bounce_threshold = max(speed, 0.0_c_float)
    end subroutine api_set_bounce_threshold

    function api_raycast(origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance, ignore) &
        result(entity)
        real(c_float), intent(in) :: origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance
        integer(c_int), intent(in) :: ignore
        integer(c_int) :: entity

        type(ray_hit) :: hit
        logical :: listed

        listed = int(ignore) == QUERY_EXCLUSIONS_LISTED
        if (listed) then
            ! Die zuletzt gesetzte Ausschlussliste statt einer einzelnen Entity.
            call query_exclusions_build()
            hit = scene_entities%raycast_bodies(physics, [origin_x, origin_y, origin_z], &
                                                [direction_x, direction_y, direction_z], max_distance, &
                                                -1, exclude=excluded_places(:excluded_place_count), visible_only=.true.)
        else
            call query_exclusions_forget()
            hit = scene_entities%raycast_bodies(physics, [origin_x, origin_y, origin_z], &
                                                [direction_x, direction_y, direction_z], max_distance, &
                                                scene_entities%resolve(int(ignore)), visible_only=.true.)
        end if
        entity = int(scene_entities%handle_of(hit%entity), c_int)
        last_ray_part = int(hit%part, c_int)
        last_ray = [hit%distance, hit%point, hit%normal, real(hit%surface, c_float)]
    end function api_raycast

    ! Segmentprüfung gegen genau den Körper dieser Entity: 1 Treffer, 0 kein Treffer, -1 kein Körper (auch
    ! eine vergangene Kennung). Der Treffer steht in raycast_hit wie bei raycast; der Weganteil ist Entfernung durch
    ! die Länge der Richtung. Kein Gitter, keine Trefferliste und keine Änderung der Welt.
    function api_raycast_body(entity_handle, origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, &
                              max_distance) result(status)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance
        integer(c_int) :: status

        type(ray_hit) :: hit
        integer :: place

        status = -1
        last_ray_part = 0
        last_ray = 0.0_c_float
        place = scene_entities%resolve(int(entity_handle))
        if (place < 0) return
        if (physics%kind(place + 1) == BODY_NONE) return
        hit = scene_entities%raycast_body(physics, place + 1, [origin_x, origin_y, origin_z], &
                                          [direction_x, direction_y, direction_z], max_distance)
        last_ray = [hit%distance, hit%point, hit%normal, real(hit%surface, c_float)]
        last_ray_part = int(hit%part, c_int)
        if (hit%entity < 0) then
            status = 0
            return
        end if
        status = 1
    end function api_raycast_body

    function api_raycast_part() result(part)
        integer(c_int) :: part

        part = last_ray_part
    end function api_raycast_part

    function api_body_ground_part(entity_handle) result(part)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: part
        integer :: entity

        part = 0
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. physics%grounded(entity + 1)) return
        if (physics%ground_body(entity + 1) < 1) return
        if (physics%ground_revision(entity + 1) /= physics%body_revision(physics%ground_body(entity + 1))) return
        part = int(physics%ground_part(entity + 1), c_int)
    end function api_body_ground_part

    function api_body_ground_body(entity_handle) result(body)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: body
        integer :: entity, slot

        body = -1
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. physics%grounded(entity + 1)) return
        slot = physics%ground_body(entity + 1)
        if (slot < 1) return
        if (physics%ground_revision(entity + 1) /= physics%body_revision(slot)) return
        body = int(scene_entities%handle_of(slot - 1), c_int)
    end function api_body_ground_body

    function api_raycast_hit() result(address)
        type(c_ptr) :: address

        address = c_loc(last_ray)
    end function api_raycast_hit

end module api_physics
