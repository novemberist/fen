! Wegfindung auf Trägern (Plattform eines Movers): je Träger ein Gitter im Raum seiner Entity (Ort und Drehung, ohne
! Größe), Wege darauf und Übergänge zwischen Deck und Welt, solange der Träger steht. api_nav_path fragt hier zuerst,
! wenn es ein Deck gibt (deck_path); ohne Deck rechnet es nur in der Welt.
module api_nav_decks
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use, intrinsic :: iso_c_binding, only: c_bool, c_double, c_float, c_int, c_loc, c_ptr
    use :: bodies, only: ray_hit, BODY_NONE, BODY_STATIC
    use :: engine_poses, only: step_matrix
    use :: engine_world, only: nav_doors, nav_points, nav_version, navigation, physics, scene_entities, TICK
    use :: nav_grid, only: MAX_LAYERS, MAX_PATH_POINTS, TO_EAST, TO_SOUTH, nav_field
    implicit none
    private

    public :: api_nav_deck, api_nav_deck_remove, api_nav_deck_at, api_nav_deck_count, api_nav_deck_frame
    public :: api_nav_deck_resting, api_nav_deck_walkable, api_nav_path_deck, api_nav_deck_points, api_nav_path_held
    public :: api_nav_deck_carrier, api_nav_deck_of
    public :: deck_path, decks_clear, path_held

    ! Höchstens so viele Träger mit eigenem Gitter, so viele Zellen je Seite (ein Deck ist klein).
    integer, parameter :: MAX_DECKS = 32, MAX_DECK_CELLS = 256
    ! Ein Träger steht, solange er langsamer ist (m/s) und sich langsamer dreht (Bogenmaß je Sekunde). Erfunden.
    real(c_float), parameter :: REST_SPEED = 0.3_c_float, REST_TURN = 0.1_c_float
    ! Übergang: Der Boden gegenüber liegt höchstens CROSS_REACH (gerade Linie) neben der Kante des Decks, höchstens
    ! CROSS_DROP tiefer und nicht über climb höher. Erfunden (zweimal ein Abstand von Kanten plus ein Spalt).
    real(c_float), parameter :: CROSS_REACH = 2.0_c_float, CROSS_DROP = 1.0_c_float
    ! Ein Punkt liegt auf einem Deck, wenn ein Boden des Deck-Gitters höchstens so tief unter ihm liegt (die Mitte der
    ! Kapsel steht rund 0,9 über den Füßen; auch ein Sprung zählt noch).
    real(c_float), parameter :: STAND_REACH = 2.5_c_float

    type :: deck_nav
        ! Kennung der Entity des Trägers; -1: frei.
        integer :: handle = -1
        type(nav_field) :: field
        real(c_float) :: climb = 0.4_c_float
        ! Plätze (ab 1) der Körper, die das Gitter sieht: der Träger und was an ihm hängt.
        integer, allocatable :: slots(:)
    end type deck_nav

    type(deck_nav), save :: decks(MAX_DECKS)
    integer(c_int), save :: deck_key(MAX_DECKS) = 0
    ! Die höchste belegte Nummer (0: kein Deck).
    integer :: deck_top = 0
    ! Zur letzten Suche über deck_path: je Wegpunkt die Nummer des Decks (0: Welt) und sein Ort im Raum des Decks; ob
    ! der Weg vor einem gesperrten Übergang endet oder wegen des Puffers auf einem Zwischenpunkt endet.
    integer(c_int) :: point_decks(MAX_PATH_POINTS) = 0
    real(c_float), target :: deck_spots(3, MAX_PATH_POINTS) = 0.0_c_float
    logical :: path_held = .false.
    ! Ergebnis von api_nav_deck_frame: gültig (1 oder 0), Ort, Achsen x, y, z der Entity in der Welt.
    real(c_float), target :: frame_out(13) = 0.0_c_float

contains

    ! Legt das Gitter eines Trägers an (oder neu): Mitte (x, z) und halbe Kante half im Raum der Entity, Strahlen von
    ! der Höhe top (ebenso) nach unten, sonst wie nav_build. Liefert die Nummer des Decks ab 1, 0, wenn die Entity
    ! kein Träger ist (kein Körper oder ein unbeweglicher), -1, wenn kein Platz mehr frei ist oder der Rahmen keine
    ! Fläche hat.
    function api_nav_deck(entity, x, z, half, top, cell, climb, radius, headroom) result(deck)
        integer(c_int), intent(in) :: entity
        real(c_float), intent(in) :: x, z, half, top, cell, climb, radius, headroom
        integer(c_int) :: deck

        integer :: id, d, free

        deck = 0
        id = scene_entities%resolve(int(entity))
        if (id < 0) return
        if (physics%kind(id + 1) == BODY_NONE .or. physics%kind(id + 1) == BODY_STATIC) return
        deck = -1
        if (.not. all(ieee_is_finite([x, z, half, top, cell, climb, radius, headroom]))) return
        if (.not. (half > 0.0_c_float .and. cell > 0.0_c_float)) return
        if (half > 0.5_c_float * huge(half)) return
        ! Dieselbe Entity bekommt ihre Nummer wieder.
        free = 0
        do d = 1, MAX_DECKS
            if (decks(d)%handle == int(entity)) then
                free = d
                exit
            end if
            if (free == 0 .and. .not. deck_alive(d) .and. deck_key(d) <= huge(deck) - MAX_DECKS) free = d
        end do
        if (free == 0) return
        if (decks(free)%handle /= int(entity)) then
            if (deck_key(free) == 0) then
                deck_key(free) = int(free, c_int)
            else
                deck_key(free) = deck_key(free) + MAX_DECKS
            end if
        end if
        decks(free) = deck_nav()
        decks(free)%handle = int(entity)
        decks(free)%climb = climb
        call gather_slots(id + 1, decks(free)%slots)
        call scan_deck(free, [x, z], half, top, cell, climb, radius, headroom)
        deck_top = max(deck_top, free)
        nav_version = nav_version + 1
        deck = deck_key(free)
    end function api_nav_deck

    ! Entfernt das Gitter des Decks (nav_version steigt).
    subroutine api_nav_deck_remove(deck)
        integer(c_int), intent(in) :: deck
        integer :: slot

        slot = slot_for_key(deck)
        if (slot == 0) return
        decks(slot) = deck_nav()
        do while (deck_top > 0)
            if (decks(deck_top)%handle >= 0) exit
            deck_top = deck_top - 1
        end do
        nav_version = nav_version + 1
    end subroutine api_nav_deck_remove

    ! Wie viele Decks ein Gitter haben, dessen Träger es noch gibt.
    function api_nav_deck_count() result(total)
        integer(c_int) :: total

        integer :: d

        total = 0
        do d = 1, deck_top
            if (deck_alive(d)) total = total + 1
        end do
    end function api_nav_deck_count

    function api_nav_deck_carrier(deck) result(entity)
        integer(c_int), intent(in) :: deck
        integer(c_int) :: entity
        integer :: slot

        entity = -1
        slot = slot_for_key(deck)
        if (deck_alive(slot)) entity = int(decks(slot)%handle, c_int)
    end function api_nav_deck_carrier

    function api_nav_deck_of(entity) result(deck)
        integer(c_int), intent(in) :: entity
        integer(c_int) :: deck
        integer :: slot

        deck = 0
        if (scene_entities%resolve(int(entity)) < 0) return
        do slot = 1, deck_top
            if (decks(slot)%handle /= int(entity)) cycle
            deck = deck_key(slot)
            return
        end do
    end function api_nav_deck_of

    ! Begehbare Böden des Decks (0 ohne Gitter oder Träger).
    function api_nav_deck_walkable(deck) result(walkable)
        integer(c_int), intent(in) :: deck
        integer(c_int) :: walkable
        integer :: slot

        walkable = 0
        slot = slot_for_key(deck)
        if (.not. deck_alive(slot)) return
        walkable = int(count(decks(slot)%field%walkable), c_int)
    end function api_nav_deck_walkable

    ! Das erste Deck mit einem Boden zwischen STAND_REACH unter dem Punkt und climb darüber; 0 für keines.
    function api_nav_deck_at(x, y, z) result(deck)
        real(c_float), intent(in) :: x, y, z
        integer(c_int) :: deck
        integer :: slot

        slot = deck_under([x, y, z])
        deck = 0
        if (slot > 0) deck = deck_key(slot)
    end function api_nav_deck_at

    ! Ob der Träger des Decks gerade steht (dann gehen Wege hinüber und herüber).
    function api_nav_deck_resting(deck) result(resting)
        integer(c_int), intent(in) :: deck
        logical(c_bool) :: resting
        integer :: slot

        if (deck == 0) then
            resting = .true.
        else
            resting = .false.
            slot = slot_for_key(deck)
            if (slot > 0) resting = logical(deck_resting(slot), c_bool)
        end if
    end function api_nav_deck_resting

    ! Lage des Trägers jetzt: dreizehn Zahlen, gültig (1 oder 0), Ort der Entity, ihre Achsen x, y und z in der Welt
    ! (ohne Größe). Ein Punkt p des Decks liegt in der Welt bei Ort + p(1)·x + p(2)·y + p(3)·z. Bis zum nächsten Aufruf.
    function api_nav_deck_frame(deck) result(address)
        integer(c_int), intent(in) :: deck
        type(c_ptr) :: address

        real(c_float) :: origin(3), axes(3, 3)
        integer :: slot

        frame_out = 0.0_c_float
        slot = slot_for_key(deck)
        if (deck_alive(slot)) then
            call frame_of(slot, origin, axes)
            frame_out = [1.0_c_float, origin, axes(:, 1), axes(:, 2), axes(:, 3)]
        end if
        address = c_loc(frame_out)
    end function api_nav_deck_frame

    ! Das Deck, zu dem der Wegpunkt point der letzten Suche (ab 0) gehört; 0 für die Welt.
    function api_nav_path_deck(point) result(deck)
        integer(c_int), intent(in) :: point
        integer(c_int) :: deck
        integer(c_int) :: key

        deck = 0
        if (point < 0 .or. point >= MAX_PATH_POINTS) return
        key = point_decks(point + 1)
        if (deck_alive(slot_for_key(key))) deck = key
    end function api_nav_path_deck

    ! Die Wegpunkte der letzten Suche im Raum ihres Decks (je drei Zahlen wie nav_points; gilt, wo nav_path_deck nicht
    ! 0 ist).
    function api_nav_deck_points() result(address)
        type(c_ptr) :: address

        address = c_loc(deck_spots)
    end function api_nav_deck_points

    ! Ob die letzte Suche unterbrochen ist: Ein gesperrter Übergang oder die Puffergrenze lässt einen Teilweg zurück.
    ! Ein NPC behält sein Ziel und sucht am Ende des Teilwegs weiter.
    function api_nav_path_held() result(held)
        logical(c_bool) :: held

        held = logical(path_held, c_bool)
    end function api_nav_path_held

    ! Beim Leeren der Welt.
    subroutine decks_clear()
        integer :: d

        do d = 1, MAX_DECKS
            decks(d) = deck_nav()
        end do
        deck_top = 0
        point_decks = 0
        path_held = .false.
    end subroutine decks_clear

    ! Sucht den Weg, wenn Anfang oder Ziel auf einem Deck liegen; handled sagt, ob das so war (sonst sucht der
    ! Aufrufer in der Welt, point_decks steht dann auf 0). Wegpunkte in nav_points (Welt, Lage jetzt), Türen
    ! nur auf Stücken in der Welt.
    subroutine deck_path(from, to, count, handled, door_cost)
        real(c_float), intent(in) :: from(3), to(3)
        integer, intent(out) :: count
        logical, intent(out) :: handled
        real(c_float), intent(in), optional :: door_cost

        integer :: source, goal, edge, other
        real(c_float) :: near_spot(3), far_spot(3)
        logical :: found, open, source_side

        count = 0
        point_decks = 0
        path_held = .false.
        handled = .false.
        if (deck_top == 0) return
        nav_doors = 0
        source = deck_under(from)
        goal = deck_under(to)
        handled = source > 0 .or. goal > 0
        if (.not. handled) return
        if (source == goal) then
            call append(source, from, to, count, door_cost)
            return
        end if
        ! Übergang: Die Kanten des Decks auf der einen Seite (bei zwei Decks das, auf dem er steht) gegen das Gitter
        ! drüben.
        if (source > 0) then
            edge = source
            other = goal
        else
            edge = goal
            other = source
        end if
        source_side = edge == source
        call landing(edge, other, source_side, from, to, near_spot, far_spot, found)
        open = found .and. deck_resting(source) .and. deck_resting(goal)
        path_held = .not. open
        if (.not. found) then
            ! Keine Kante in Reichweite des Bodens drüben: Wer auf dem Deck steht, bleibt, wer in der Welt steht, auch.
            return
        end if
        call append(source, from, near_spot, count, door_cost)
        if (count == 0 .or. path_held) return
        if (count >= MAX_PATH_POINTS - 1) then
            path_held = .true.
            return
        end if
        count = count + 1
        call put(count, goal, far_spot)
        block
            integer :: before
            before = count
            call append(goal, far_spot, to, count, door_cost)
            ! Drüben geht es nicht weiter (etwa der Steg am anderen Ende ist noch nicht erreicht): bis an die Kante.
            if (count == before) then
                point_decks(count) = 0
                count = count - 1
                path_held = .true.
            end if
        end block
    end subroutine deck_path

    ! Hängt den Weg von a nach b auf dem Gitter deck (0: Welt) an die count Wegpunkte an.
    subroutine append(deck, a, b, count, door_cost)
        integer, intent(in) :: deck
        real(c_float), intent(in) :: a(3), b(3)
        integer, intent(inout) :: count
        real(c_float), intent(in), optional :: door_cost

        real(c_float) :: points(3, MAX_PATH_POINTS), origin(3), axes(3, 3)
        integer :: doors(MAX_PATH_POINTS)
        integer :: n, k
        logical :: truncated

        doors = 0
        if (deck == 0) then
            if (present(door_cost)) then
                call navigation%find_path(a, b, points, n, door_cost=max(door_cost, 0.0_c_float), doors=doors, &
                                          truncated=truncated)
            else
                call navigation%find_path(a, b, points, n, doors=doors, truncated=truncated)
            end if
            do k = 1, min(n, MAX_PATH_POINTS - count)
                nav_points(:, count + k) = points(:, k)
                nav_doors(count + k) = doors(k)
                point_decks(count + k) = 0
            end do
        else
            call frame_of(deck, origin, axes)
            call decks(deck)%field%find_path(to_local(origin, axes, a), to_local(origin, axes, b), points, n, &
                                             truncated=truncated)
            do k = 1, min(n, MAX_PATH_POINTS - count)
                deck_spots(:, count + k) = points(:, k)
                nav_points(:, count + k) = origin + matmul(axes, points(:, k))
                nav_doors(count + k) = 0
                point_decks(count + k) = deck_key(deck)
            end do
        end if
        path_held = path_held .or. truncated .or. n > MAX_PATH_POINTS - count
        count = count + min(n, MAX_PATH_POINTS - count)
    end subroutine append

    ! Setzt den Wegpunkt k auf den Punkt spot der Welt, auf dem Gitter deck (0: Welt).
    subroutine put(k, deck, spot)
        integer, intent(in) :: k, deck
        real(c_float), intent(in) :: spot(3)

        real(c_float) :: origin(3), axes(3, 3)

        nav_points(:, k) = spot
        nav_doors(k) = 0
        point_decks(k) = 0
        if (deck > 0) then
            point_decks(k) = deck_key(deck)
            call frame_of(deck, origin, axes)
            deck_spots(:, k) = to_local(origin, axes, spot)
        end if
    end subroutine put

    ! Die Stelle für den Übergang zwischen dem Deck edge und dem Gitter other (0: Welt, sonst ein Deck): je Boden am
    ! Rand des Decks (begehbar, mit wenigstens einer geraden Richtung ohne begehbaren Nachbarn) der nächste begehbare
    ! Punkt drüben in CROSS_REACH, nicht über climb höher und höchstens CROSS_DROP tiefer in Richtung des Wegs. Es
    ! gilt die mit der kürzesten geraden Strecke from–Stelle–gegenüber–to; near ist die Stelle auf der Seite von from,
    ! far die drüben (beide in der Welt). source_side: edge ist das Deck von from.
    subroutine landing(edge, other, source_side, from, to, near, far, found)
        integer, intent(in) :: edge, other
        logical, intent(in) :: source_side
        real(c_float), intent(in) :: from(3), to(3)
        real(c_float), intent(out) :: near(3), far(3)
        logical, intent(out) :: found

        integer, parameter :: STEPS(2, 4) = reshape([1, 0, -1, 0, 0, 1, 0, -1], [2, 4])
        real(c_float) :: origin(3), axes(3, 3), there(3), axes_other(3, 3), local(3), spot(3), here(3), rise, score, best
        real(c_float) :: s(3), t(3)
        integer :: i, j, l, k, side
        integer, allocatable :: edge_bodies(:), other_bodies(:)
        logical :: rim, ok

        found = .false.
        near = from
        far = to
        best = huge(1.0_c_float)
        call frame_of(edge, origin, axes)
        call gather_slots(scene_entities%resolve(decks(edge)%handle) + 1, edge_bodies)
        if (other > 0) call frame_of(other, there, axes_other)
        if (other > 0) call gather_slots(scene_entities%resolve(decks(other)%handle) + 1, other_bodies)
        associate (f => decks(edge)%field)
            do j = 1, f%nz
                do i = 1, f%nx
                    do l = 1, f%count(i, j)
                        if (.not. f%walkable(l, i, j)) cycle
                        rim = .false.
                        do k = 1, 4
                            side = f%neighbour(l, i, j, STEPS(1, k), STEPS(2, k))
                            if (side == 0) then
                                rim = .true.
                            else if (.not. f%walkable(side, i + STEPS(1, k), j + STEPS(2, k))) then
                                rim = .true.
                            end if
                        end do
                        if (.not. rim) cycle
                        local = [f%corner(1) + (real(i, c_float) - 0.5_c_float) * f%cell, f%height(l, i, j), &
                                 f%corner(2) + (real(j, c_float) - 0.5_c_float) * f%cell]
                        here = origin + matmul(axes, local)
                        if (other == 0) then
                            call navigation%closest_point(here, CROSS_REACH, spot, ok)
                        else
                            call decks(other)%field%closest_point(to_local(there, axes_other, here), CROSS_REACH, &
                                                                  spot, ok)
                            if (ok) spot = there + matmul(axes_other, spot)
                        end if
                        if (.not. ok) cycle
                        if (source_side) then
                            s = here
                            t = spot
                        else
                            s = spot
                            t = here
                        end if
                        rise = t(2) - s(2)
                        if (rise > decks(edge)%climb .or. rise < -CROSS_DROP) cycle
                        score = norm2(s - from) + norm2(t - s) + norm2(to - t)
                        if (score >= best) cycle
                        if (crossing_blocked(s, t, decks(edge)%climb, edge_bodies, other_bodies)) cycle
                        best = score
                        near = s
                        far = t
                        found = .true.
                    end do
                end do
            end do
        end associate
    end subroutine landing

    logical function crossing_blocked(from, to, climb, edge_bodies, other_bodies) result(blocked)
        real(c_float), intent(in) :: from(3), to(3), climb
        integer, intent(in) :: edge_bodies(:)
        integer, allocatable, intent(in) :: other_bodies(:)

        real(c_float) :: start(3), finish(3), direction(3), length, heights(2)
        type(ray_hit) :: hit
        integer :: level

        blocked = .false.
        heights = [max(0.05_c_float, climb + 0.05_c_float), 1.7_c_float]
        do level = 1, size(heights)
            start = from + [0.0_c_float, heights(level), 0.0_c_float]
            finish = to + [0.0_c_float, heights(level), 0.0_c_float]
            direction = finish - start
            length = norm2(direction)
            hit = scene_entities%raycast_bodies(physics, start, direction, length, -1, static_only=.true., solid=.true.)
            if (hit%entity < 0) then
                hit = scene_entities%raycast_bodies(physics, start, direction, length, -1, solid=.true., among=edge_bodies)
            end if
            if (hit%entity < 0 .and. allocated(other_bodies)) then
                hit = scene_entities%raycast_bodies(physics, start, direction, length, -1, solid=.true., among=other_bodies)
            end if
            if (hit%entity < 0) cycle
            blocked = .true.
            return
        end do
    end function crossing_blocked

    ! Das Deck unter dem Punkt (0: keines); siehe api_nav_deck_at.
    function deck_under(point) result(deck)
        real(c_float), intent(in) :: point(3)
        integer :: deck

        real(c_float) :: origin(3), axes(3, 3), local(3), gap
        integer :: d, i, j, layer
        logical :: inside

        deck = 0
        do d = 1, deck_top
            if (.not. deck_alive(d)) cycle
            if (decks(d)%field%nx == 0) cycle
            call frame_of(d, origin, axes)
            local = to_local(origin, axes, point)
            call decks(d)%field%cell_of(local(1), local(3), i, j, inside)
            if (.not. inside) cycle
            layer = decks(d)%field%layer_at(i, j, local(2))
            if (layer == 0) cycle
            gap = local(2) - decks(d)%field%height(layer, i, j)
            if (.not. (gap >= -decks(d)%field%climb .and. gap <= STAND_REACH)) cycle
            deck = d
            return
        end do
    end function deck_under

    pure function slot_for_key(key) result(slot)
        integer(c_int), intent(in) :: key
        integer :: slot, candidate

        slot = 0
        if (key <= 0) return
        candidate = mod(int(key) - 1, MAX_DECKS) + 1
        if (deck_key(candidate) /= key .or. decks(candidate)%handle < 0) return
        slot = candidate
    end function slot_for_key

    ! Ob es das Deck noch gibt (sein Träger lebt); 0 und ungültige Nummern gelten als nicht.
    function deck_alive(deck) result(alive)
        integer, intent(in) :: deck
        logical :: alive

        alive = .false.
        if (deck < 1 .or. deck > MAX_DECKS) return
        if (decks(deck)%handle < 0) return
        alive = scene_entities%resolve(decks(deck)%handle) >= 0
    end function deck_alive

    ! Ob der Träger steht; die Welt (0) steht immer.
    function deck_resting(deck) result(resting)
        integer, intent(in) :: deck
        logical :: resting

        integer :: slot
        real(c_float) :: pace

        resting = .true.
        if (deck == 0) return
        resting = .false.
        if (.not. deck_alive(deck)) return
        slot = scene_entities%resolve(decks(deck)%handle) + 1
        pace = norm2([physics%velocity_x(slot), physics%velocity_y(slot), physics%velocity_z(slot)])
        resting = pace < REST_SPEED .and. norm2(physics%angular(:, slot)) < REST_TURN
        if (resting) resting = abs(scene_entities%step_yaw_delta(slot)) < REST_TURN * TICK
    end function deck_resting

    ! Ort und Achsen (Spalten, ohne Größe) der Entity des Decks jetzt.
    subroutine frame_of(deck, origin, axes)
        integer, intent(in) :: deck
        real(c_float), intent(out) :: origin(3), axes(3, 3)

        real(c_float) :: m(4, 4), length
        integer :: k

        m = step_matrix(scene_entities%resolve(decks(deck)%handle))
        origin = m(1:3, 4)
        do k = 1, 3
            length = norm2(m(1:3, k))
            axes(:, k) = 0.0_c_float
            axes(k, k) = 1.0_c_float
            if (length > 1.0e-12_c_float) axes(:, k) = m(1:3, k) / length
        end do
    end subroutine frame_of

    pure function to_local(origin, axes, point) result(local)
        real(c_float), intent(in) :: origin(3), axes(3, 3), point(3)
        real(c_float) :: local(3)

        local = matmul(transpose(axes), point - origin)
    end function to_local

    ! Der Platz des Trägers und die Plätze aller Entities mit Körper, die (auch über andere) an ihm hängen; Spielfiguren
    ! nicht (sie sind Fahrgäste, keine Wände).
    subroutine gather_slots(carrier, slots)
        integer, intent(in) :: carrier
        integer, allocatable, intent(out) :: slots(:)

        integer :: slot, above, steps, total
        integer, allocatable :: found(:)

        allocate (found(scene_entities%slot_count()))
        total = 1
        found(1) = carrier
        do slot = 1, scene_entities%slot_count()
            if (slot == carrier) cycle
            if (.not. scene_entities%is_alive(slot - 1)) cycle
            if (physics%kind(slot) == BODY_NONE) cycle
            if (physics%character(slot)) cycle
            above = scene_entities%parent_of(slot)
            steps = 0
            do while (above /= 0 .and. above /= carrier .and. steps < scene_entities%slot_count())
                above = scene_entities%parent_of(above)
                steps = steps + 1
            end do
            if (above /= carrier) cycle
            total = total + 1
            found(total) = slot
        end do
        slots = found(:total)
    end subroutine gather_slots

    ! Tastet das Gitter des Decks ab: je Zelle ein Strahl entlang der Hochachse des Trägers nach unten, der hinter
    ! jedem Treffer weiterläuft (Böden: von oben getroffen, halbwegs eben im Raum des Trägers, Platz darüber), dann je
    ! Verbindung zwei Strahlen in Knie- und Kopfhöhe, dann Abstand von Kanten. Wie scan_chunk und blocked in api_nav,
    ! nur im Raum des Trägers und gegen seine Körper.
    subroutine scan_deck(deck, centre, half, top, cell, climb, radius, headroom)
        integer, intent(in) :: deck
        real(c_float), intent(in) :: centre(2), half, top, cell, climb, radius, headroom

        real(c_float), parameter :: SKIP = 0.02_c_float, LIFT = 0.05_c_float, SAME = 0.1_c_float, FLAT = 0.7_c_float
        integer, parameter :: TRIES = 4 * MAX_LAYERS
        real(c_float), allocatable :: heights(:, :, :)
        integer, allocatable :: counts(:, :)
        real(c_float) :: origin(3), axes(3, 3), corner(2), size, spot(3), down(3), up(3), point(3), room
        type(ray_hit) :: hit, above
        integer :: cells, i, j, try, layer

        cells = max(2, nint(min(real(MAX_DECK_CELLS, c_double), 2.0_c_double * real(half, c_double) / real(cell, c_double))))
        size = 2.0_c_float * half / real(cells, c_float)
        corner = centre - half
        room = max(headroom, 2.0_c_float * LIFT)
        allocate (heights(MAX_LAYERS, cells, cells), counts(cells, cells))
        heights = 0.0_c_float
        counts = 0
        call frame_of(deck, origin, axes)
        down = -axes(:, 2)
        up = axes(:, 2)
        ! Ein gewöhnlicher Strahl stellt die Drehungen der Körper her, die die Strahlen mit among danach lesen.
        hit = scene_entities%raycast_bodies(physics, origin, down, 0.01_c_float, -1)
        associate (slots => decks(deck)%slots)
            do j = 1, cells
                do i = 1, cells
                    spot = origin + matmul(axes, [corner(1) + (real(i, c_float) - 0.5_c_float) * size, top, &
                                                  corner(2) + (real(j, c_float) - 0.5_c_float) * size])
                    do try = 1, TRIES
                        hit = scene_entities%raycast_bodies(physics, spot, down, 1000.0_c_float, -1, &
                                                            static_only=.false., solid=.false., among=slots)
                        if (hit%entity < 0) exit
                        spot = hit%point + SKIP * down
                        if (hit%back) cycle
                        if (dot_product(hit%normal, up) <= FLAT) cycle
                        point = to_local(origin, axes, hit%point)
                        if (counts(i, j) > 0) then
                            if (heights(counts(i, j), i, j) - point(2) < SAME) cycle
                        end if
                        above = scene_entities%raycast_bodies(physics, hit%point + LIFT * up, up, room - LIFT, -1, &
                                                              static_only=.false., solid=.true., among=slots)
                        if (above%entity >= 0) cycle
                        counts(i, j) = counts(i, j) + 1
                        heights(counts(i, j), i, j) = point(2)
                        if (counts(i, j) == MAX_LAYERS) exit
                    end do
                end do
            end do
        end associate
        call decks(deck)%field%build(corner, size, heights, counts, climb)
        do j = 1, cells
            do i = 1, cells
                do layer = 1, decks(deck)%field%count(i, j)
                    if (deck_blocked(deck, origin, axes, layer, i, j, TO_EAST, 1, 0, climb, room)) &
                        call decks(deck)%field%cut(layer, i, j, TO_EAST)
                    if (deck_blocked(deck, origin, axes, layer, i, j, TO_SOUTH, 0, 1, climb, room)) &
                        call decks(deck)%field%cut(layer, i, j, TO_SOUTH)
                end do
            end do
        end do
        call decks(deck)%field%settle(max(0, nint(radius / size)))
    end subroutine scan_deck

    ! Ob zwischen dem Boden (layer, i, j) des Decks und dem in Richtung direction etwas des Trägers steht.
    function deck_blocked(deck, origin, axes, layer, i, j, direction, di, dj, climb, room) result(shut)
        integer, intent(in) :: deck, layer, i, j, direction, di, dj
        real(c_float), intent(in) :: origin(3), axes(3, 3), climb, room
        logical :: shut

        real(c_float), parameter :: LIFT = 0.05_c_float
        real(c_float) :: from(3), to(3), levels(2), a(3), b(3)
        type(ray_hit) :: wall
        integer :: other, k

        shut = .false.
        associate (f => decks(deck)%field)
            other = f%link(direction, layer, i, j)
            if (other == 0) return
            from = [f%corner(1) + (real(i, c_float) - 0.5_c_float) * f%cell, f%height(layer, i, j), &
                    f%corner(2) + (real(j, c_float) - 0.5_c_float) * f%cell]
            to = [from(1) + real(di, c_float) * f%cell, f%height(other, i + di, j + dj), from(3) + real(dj, c_float) * f%cell]
        end associate
        levels = [climb + LIFT, room - 0.1_c_float]
        do k = 1, 2
            a = origin + matmul(axes, from + [0.0_c_float, levels(k), 0.0_c_float])
            b = origin + matmul(axes, to + [0.0_c_float, levels(k), 0.0_c_float])
            wall = scene_entities%raycast_bodies(physics, a, b - a, norm2(b - a), -1, static_only=.false., &
                                                 solid=.true., among=decks(deck)%slots)
            if (wall%entity >= 0) shut = .true.
        end do
    end function deck_blocked

end module api_nav_decks
