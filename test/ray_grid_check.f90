! Area: physics
! Strahlen: linearer Weg gegen Grobphase: vollständige Trefferwerte bitweise, einschließlich Gleichständen, voller Listen,
! ruhender/bewegter Formen, Netzen und Änderungen zwischen Strahlen im selben Schritt. Kein Toleranzvergleich.
program ray_grid_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: bodies
    use :: broadphase, only: ray_grid
    implicit none

    integer, parameter :: N = 640, WORLD_COUNT = 6, RAY_COUNT = 4000, ROOM = 16
    type(body_world) :: world
    type(ray_hit) :: old, fresh
    type(ray_pass) :: before(ROOM), after(ROOM)
    type(ray_grid) :: grid
    real(c_float) :: px(N), py(N), pz(N), scale(N), yaw_values(N), half(3), q(4), origin(3), direction(3), distance
    real(c_float) :: corners(3, 8), transform(4, 4), centers(3, 2), radii(2)
    logical :: alive(N), only_static, solid, usable
    integer(c_int32_t) :: indices(36)
    integer :: state, scene, i, k, skip, count_old, count_new, room_now, failures, queries, ranks(2), query_count, stamp

    state = mod(20261014, 1048573)
    failures = 0
    queries = 0
    transform = 0.0_c_float
    do i = 1, 4
        transform(i, i) = 1.0_c_float
    end do
    indices = int([0, 2, 1, 1, 2, 3, 4, 5, 6, 5, 7, 6, 0, 1, 4, 1, 5, 4, 2, 6, 3, 3, 6, 7, 0, 4, 2, 2, 4, 6, 1, 3, 5, 3, 7, 5], &
                  c_int32_t)
    do scene = 1, WORLD_COUNT
        call world%init(N, 8192)
        world%ray_threshold = 0
        alive = .true.
        do i = 1, N
            px(i) = 100.0_c_float * (roll() - 0.5_c_float)
            py(i) = 20.0_c_float * (roll() - 0.5_c_float)
            pz(i) = 100.0_c_float * (roll() - 0.5_c_float)
            scale(i) = 0.5_c_float + roll()
            yaw_values(i) = 6.0_c_float * roll()
            half = [0.15_c_float + roll(), 0.15_c_float + roll(), 0.15_c_float + roll()]
            select case (mod(i, 7))
            case (0)
                do k = 0, 7
                    corners(:, k + 1) = [real(2 * iand(k, 1) - 1, c_float), real(iand(k, 2) - 1, c_float), &
                                          real(iand(k, 4) / 2 - 1, c_float)] * half + [px(i), py(i), pz(i)]
                end do
                call world%set_mesh(i, corners, indices, transform)
            case (1)
                call world%set_body(i, SHAPE_SPHERE, [half(1), half(1), half(1)], mod(i, 2) == 0)
            case (2, 3)
                call world%set_body(i, SHAPE_CAPSULE, [half(1), half(2), half(1)], mod(i, 2) == 0)
            case default
                call world%set_body(i, SHAPE_BOX, half, mod(i, 2) == 0)
            end select
            if (world%kind(i) == BODY_DYNAMIC) then
                if (mod(i, 3) == 0) then
                    q = [roll() - 0.5_c_float, roll() - 0.5_c_float, roll() - 0.5_c_float, roll() - 0.5_c_float]
                    call world%set_turning(i, .true., q)
                end if
                world%velocity_x(i) = roll() - 0.5_c_float
                world%asleep(i) = mod(i, 5) == 0
                if (world%asleep(i)) then
                    world%velocity_x(i) = 0.0_c_float
                    world%wake(i) = .false.
                    world%rest_place(:, i) = [px(i), py(i), pz(i)]
                end if
            end if
            world%surface(i) = mod(i, 13)
        end do
        ! Duplikate mit exakt derselben Geometrie, ein statischer und ein beweglicher Körper. Nicht nach Platz
        ! sortieren: raycast nimmt bei Gleichstand den letzten in dynamic_list, dann static_list.
        call world%set_body(1, SHAPE_SPHERE, [1.0_c_float, 1.0_c_float, 1.0_c_float], .false.)
        call world%set_body(2, SHAPE_SPHERE, [1.0_c_float, 1.0_c_float, 1.0_c_float], .true.)
        px(:2) = 200.0_c_float
        py(:2) = 0.0_c_float
        pz(:2) = 0.0_c_float
        scale(:2) = 1.0_c_float
        origin = [197.0_c_float, 0.0_c_float, 0.0_c_float]
        direction = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        distance = 2.0_c_float
        skip = 0
        only_static = .false.
        solid = .false.
        room_now = ROOM
        yaw_values(13) = -0.0_c_float
        call compare()
        call check('Gleichstand: statischer Platz 1 folgt auf beweglichen Platz 2', fresh%entity == 0)
        call check('raycast_all: bei gleicher Entfernung kleinerer Platz zuerst', after(1)%entity == 0)
        call check('auch Schlafende stehen in der linearen, teilweise doppelten Prüfliste', &
                    world%static_count > count(world%kind == BODY_STATIC))
        fresh = world%raycast(px, py, pz, scale, alive, origin, direction, distance, 0, among=[1, 2, 1])
        old = world%raycast_linear(px, py, pz, scale, alive, origin, direction, distance, 0, among=[1, 2, 1])
        call check('among: ausdrückliche Reihenfolge und Duplikate bleiben', same_hit(old, fresh) .and. fresh%entity == 0)
        stamp = world%rays%stamp
        q = world%spin(:, 6)
        world%spin(:, 6) = 3.0_c_float
        call compare()
        call check('nicht normierte Lage: linearer Weg statt unzutreffender Hülle', world%rays%stamp == stamp)
        world%spin(:, 6) = q
        do k = 1, RAY_COUNT
            origin = [100.0_c_float * (roll() - 0.5_c_float), 20.0_c_float * (roll() - 0.5_c_float), &
                       100.0_c_float * (roll() - 0.5_c_float)]
            direction = [roll() - 0.5_c_float, roll() - 0.5_c_float, roll() - 0.5_c_float]
            distance = 40.0_c_float * roll()
            skip = int(roll() * N)
            only_static = mod(k, 5) == 0
            solid = mod(k, 3) == 0
            room_now = mod(k, ROOM + 1)
            ! Parallel zu Flächen, sehr kleine Richtungsanteile, keine Richtung, Länge null, Beginn in einer Form.
            if (mod(k, 7) == 0) direction = [1.0_c_float, 0.0_c_float, 0.0_c_float]
            if (mod(k, 11) == 0) direction(2) = 1.0e-10_c_float
            if (mod(k, 17) == 0) distance = 0.0_c_float
            if (mod(k, 19) == 0) origin = [px(skip + 1), py(skip + 1), pz(skip + 1)]
            if (mod(k, 23) == 0) direction = 0.0_c_float
            ! FFI-artige Änderungen: ohne dirty zu setzen. Die nächste Anfrage muss schon den neuen Ort sehen.
            if (mod(k, 101) == 0) then
                px(10) = px(10) + 3.0_c_float
                scale(12) = 0.5_c_float + roll()
                yaw_values(13) = 6.0_c_float * roll()
                world%half(:, 15) = 0.2_c_float + roll()
            end if
            ! Setzen, Entfernen und Wiederverwenden eines Körpers im selben Schritt.
            if (mod(k, 307) == 0) call world%clear(20)
            if (mod(k, 311) == 0) call world%set_body(20, SHAPE_BOX, [0.5_c_float, 1.0_c_float, 0.3_c_float], .false.)
            if (k == RAY_COUNT / 2) call world%step(px, py, pz, scale, alive, 1.0_c_float / 60.0_c_float)
            call compare()
        end do
        call check('Zufallsstrahlen haben tatsächlich das Gitter benutzt', world%rays%stamp > stamp)
        ! Neuer Stand muss auch bei fallenden/gedrehten Körpern nach einem Schritt sofort gelten.
        call world%step(px, py, pz, scale, alive, 1.0_c_float / 60.0_c_float)
        call compare()
        ! Lange Strahlen und große Koordinaten: bewusster Rückfall, keine gekürzte Liste.
        origin = [1.0e8_c_float, 0.0_c_float, 0.0_c_float]
        direction = [-1.0_c_float, 0.0_c_float, 0.0_c_float]
        distance = 2.0e8_c_float
        call compare()
        world%ray_threshold = huge(1)
        origin = [197.0_c_float, 0.0_c_float, 0.0_c_float]
        direction = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        distance = 20.0_c_float
        call compare()
    end do

    ! Gitter direkt: zu kleiner Puffer darf keinen Teil der Kandidaten als vollständiges Ergebnis ausgeben.
    centers = 0.0_c_float
    radii = 0.5_c_float
    call grid%build(centers, radii)
    call grid%query([0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                    1.0_c_float, ranks(:1), query_count, usable)
    call check('zu kleiner Kandidatenpuffer: Rückfall', .not. usable)
    call grid%query([0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                    1.0_c_float, ranks, query_count, usable)
    call check('Gitterkandidaten in linearer Reihenfolge', usable .and. query_count == 2 .and. all(ranks == [1, 2]))
    if (failures /= 0) error stop 'ray_grid_check: Bitvergleich gescheitert'
    print '(a,i0,a)', 'ray_grid_check: ', queries, ' Strahlen bitweise verglichen'
    print '(a)', 'ray_grid_check: alle Prüfungen bestanden'

contains

    function roll() result(value)
        real(c_float) :: value

        state = mod(state * 1103 + 12347, 1048573)
        value = real(state, c_float) / 1048573.0_c_float
    end function roll

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', 'FEHLER: ', label
    end subroutine check

    subroutine compare()
        integer :: j

        fresh = world%raycast(px, py, pz, scale, alive, origin, direction, distance, skip, only_static, solid, &
                              yaw_values=yaw_values)
        call check('Drehungen übernommen, auch das Vorzeichen von null', &
                    all(transfer(world%yaw, [0_c_int32_t], N) == transfer(yaw_values, [0_c_int32_t], N)))
        ! Altes entity_store kopierte alle Drehungen ausdrücklich vor jedem Strahl.
        world%yaw = yaw_values
        old = world%raycast_linear(px, py, pz, scale, alive, origin, direction, distance, skip, only_static, solid)
        if (.not. same_hit(old, fresh)) then
            print '(a,3i8)', 'raycast: Welt, Strahl, neuer Körper ', scene, k, fresh%entity
            call check('raycast: alle Felder haben dieselben Bits', .false.)
            error stop 1
        end if
        before = ray_pass()
        after = ray_pass()
        call world%raycast_all(px, py, pz, scale, alive, origin, direction, distance, skip, after(:room_now), &
                               count_new, only_static, yaw_values)
        call world%raycast_all_linear(px, py, pz, scale, alive, origin, direction, distance, skip, before(:room_now), &
                                      count_old, only_static)
        call check('raycast_all: gleiche Zahl der Treffer', count_new == count_old)
        do j = 1, ROOM
            if (same_hit(before(j)%ray_hit, after(j)%ray_hit) .and. &
                transfer(before(j)%thickness, 0_c_int32_t) == transfer(after(j)%thickness, 0_c_int32_t)) cycle
            print '(a,3i8)', 'raycast_all: Welt, Strahl, Treffer ', scene, k, j
            call check('raycast_all: alle Felder einschließlich Dicke bitgleich', .false.)
            error stop 1
        end do
        queries = queries + 1
    end subroutine compare

    logical function same_hit(a, b) result(same)
        type(ray_hit), intent(in) :: a, b

        same = a%entity == b%entity .and. a%surface == b%surface .and. (a%back .eqv. b%back) &
               .and. transfer(a%distance, 0_c_int32_t) == transfer(b%distance, 0_c_int32_t) &
               .and. all(transfer(a%normal, [0_c_int32_t], 3) == transfer(b%normal, [0_c_int32_t], 3)) &
               .and. all(transfer(a%point, [0_c_int32_t], 3) == transfer(b%point, [0_c_int32_t], 3))
    end function same_hit

end program ray_grid_check
