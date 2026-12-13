! Area: physics
! Aufpralle vor dem Löser: freier Fall, Ruhe, erneuter Stoß, Drehanteil, Netz und voller Vorrat.
program impact_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: bodies, only: body_world, SHAPE_BOX, SHAPE_SPHERE
    use :: impact_events, only: MAX_IMPACTS, impact_store
    implicit none
    real(c_float), parameter :: DT = 1.0_c_float / 60.0_c_float
    real(c_float), parameter :: UPRIGHT(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    integer :: failures = 0

    call falling()
    call zero_threshold()
    call moving_pair()
    call spinning()
    call mesh_floor()
    call overflow()
    call contact_overflow()
    if (failures /= 0) stop 1
    print '(a)', 'impact_check: alle Prüfungen bestanden'
contains
    subroutine check(label, ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok
        if (ok) return
        failures = failures + 1
        print '(a)', 'FEHLER: '//label
    end subroutine check

    subroutine setup(world, px, py, pz, scale, alive)
        type(body_world), intent(out) :: world
        real(c_float), intent(out) :: px(:), py(:), pz(:), scale(:)
        logical, intent(out) :: alive(:)
        integer :: n

        n = size(px)
        call world%init(n, 4 * n)
        px = 0.0_c_float
        py = 0.0_c_float
        pz = 0.0_c_float
        scale = 1.0_c_float
        alive = .true.
        call world%set_body(1, SHAPE_BOX, [3000.0_c_float, 0.5_c_float, 3000.0_c_float], .false.)
        py(1) = -0.5_c_float
        world%surface(1) = 7
        call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        call world%set_turning(2, .true., UPRIGHT)
        world%bounce = 0.0_c_float
        world%drag = 0.0_c_float
        world%spin_drag = 0.0_c_float
    end subroutine setup

    subroutine falling()
        type(body_world) :: world, plain
        real(c_float) :: px(2), py(2), pz(2), scale(2), qx(2), qy(2), qz(2), speed
        logical :: alive(2)
        integer :: i, total

        call setup(world, px, py, pz, scale, alive)
        py(2) = 2.5_c_float
        plain = world
        qx = px
        qy = py
        qz = pz
        call check('ohne Einschaltung kein Vorrat', .not. allocated(world%impacts))
        call world%set_impacts(2, 1.0_c_float)
        total = 0
        speed = 0.0_c_float
        do i = 1, 240
            call world%step(px, py, pz, scale, alive, DT)
            call plain%step(qx, qy, qz, scale, alive, DT)
            call check('Ort mit Erfassung bitgleich', &
                       all(transfer([px, py, pz], [0_c_int32_t], 6) == transfer([qx, qy, qz], [0_c_int32_t], 6)))
            call check('Tempo und Drehung mit Erfassung bitgleich', &
                       all(transfer([world%velocity_y, reshape(world%spin, [8]), reshape(world%angular, [6])], &
                                    [0_c_int32_t], 16) == &
                           transfer([plain%velocity_y, reshape(plain%spin, [8]), reshape(plain%angular, [6])], &
                                    [0_c_int32_t], 16)))
            total = total + world%impacts%count
            if (world%impacts%count == 0) cycle
            speed = world%impacts%events(1)%speed
            call check('Körper und Getroffener', world%impacts%events(1)%body == 2 .and. world%impacts%events(1)%other == 1)
            call check('Untergrund und Teil', world%impacts%events(1)%surface == 7 .and. world%impacts%events(1)%part == 0)
            call check('Ort und Normale am Boden', abs(world%impacts%events(1)%point(2)) < 0.05_c_float .and. &
                       world%impacts%events(1)%normal(2) > 0.99_c_float)
        end do
        call check('aus zwei Metern genau ein Aufschlag, dann Ruhe', total == 1)
        call check('Tempo gegen sqrt(2 g h), Toleranz 0,2 m/s', &
                   abs(speed - sqrt(2.0_c_float * 9.81_c_float * 2.0_c_float)) < 0.2_c_float)
        ! Ein weiterer Stoß direkt in die anliegende Auflage, ohne erneuten freien Fall.
        world%velocity_y(2) = -3.0_c_float
        world%wake(2) = .true.
        call world%step(px, py, pz, scale, alive, DT)
        call check('zweiter Stoß gegen Liegenden meldet', world%impacts%count == 1)
        call world%set_impacts(2, -1.0_c_float)
        world%velocity_y(2) = -3.0_c_float
        call world%step(px, py, pz, scale, alive, DT)
        call check('ausgeschaltet keine Meldung', world%impacts%count == 0)
        call world%clear(2)
        call check('Entfernen vergisst Einstellung', world%impacts%minimum(2) < 0.0_c_float)
    end subroutine falling

    subroutine zero_threshold()
        type(body_world) :: world
        real(c_float) :: px(2), py(2), pz(2), scale(2)
        logical :: alive(2)
        integer :: i, total

        call setup(world, px, py, pz, scale, alive)
        py(2) = 2.5_c_float
        call world%set_impacts(2, 0.0_c_float)
        total = 0
        do i = 1, 240
            call world%step(px, py, pz, scale, alive, DT)
            total = total + world%impacts%count
        end do
        call check('auch mit Mindesttempo null kein Dauerklingen', total == 1)
    end subroutine zero_threshold

    subroutine moving_pair()
        type(body_world) :: world
        real(c_float) :: px(3), py(3), pz(3), scale(3)
        logical :: alive(3)

        call setup(world, px, py, pz, scale, alive)
        call world%set_body(3, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        call world%set_turning(3, .true., UPRIGHT)
        py(2:3) = 5.0_c_float
        px(3) = 0.99_c_float
        world%gravity = 0.0_c_float
        world%velocity_x(2) = 1.0_c_float
        world%velocity_x(3) = -1.0_c_float
        world%surface(2) = 2
        world%surface(3) = 3
        call world%set_impacts(2, 1.0_c_float)
        call world%set_impacts(3, 1.0_c_float)
        call world%step(px, py, pz, scale, alive, DT)
        call check('beide eingeschalteten Körper melden', world%impacts%count == 2)
        if (world%impacts%count /= 2) return
        call check('gegenseitiger Untergrund', world%impacts%events(1)%surface == 3 .and. &
                   world%impacts%events(2)%surface == 2)
        call check('gegenseitige Normalen', world%impacts%events(1)%normal(1) < -0.99_c_float .and. &
                   world%impacts%events(2)%normal(1) > 0.99_c_float)
        call check('relatives Tempo beider Körper', all(abs(world%impacts%events(:2)%speed - 2.0_c_float) < 0.01_c_float))
    end subroutine moving_pair

    subroutine spinning()
        type(body_world) :: world
        real(c_float) :: px(2), py(2), pz(2), scale(2)
        logical :: alive(2)

        call setup(world, px, py, pz, scale, alive)
        call world%set_body(2, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        call world%set_turning(2, .true., UPRIGHT)
        py(2) = 0.49_c_float
        world%gravity = 0.0_c_float
        world%angular(3, 2) = 4.0_c_float
        call world%set_impacts(2, 1.0_c_float)
        call world%step(px, py, pz, scale, alive, 1.0e-5_c_float)
        call check('reine Drehung meldet einmal', world%impacts%count == 1)
        if (world%impacts%count == 1) call check('Drehanteil am Auflagepunkt', &
                                               abs(world%impacts%events(1)%speed - 2.0_c_float) < 0.02_c_float)
    end subroutine spinning

    subroutine mesh_floor()
        type(body_world) :: world
        real(c_float) :: px(2), py(2), pz(2), scale(2), corners(3, 4), matrix(4, 4)
        logical :: alive(2)
        integer(c_int32_t) :: indices(6)

        call setup(world, px, py, pz, scale, alive)
        corners(:, 1) = [-5.0_c_float, 0.0_c_float, -5.0_c_float]
        corners(:, 2) = [-5.0_c_float, 0.0_c_float, 5.0_c_float]
        corners(:, 3) = [5.0_c_float, 0.0_c_float, 5.0_c_float]
        corners(:, 4) = [5.0_c_float, 0.0_c_float, -5.0_c_float]
        indices = [0, 1, 2, 0, 2, 3]
        matrix = 0.0_c_float
        matrix(1, 1) = 1.0_c_float
        matrix(2, 2) = 1.0_c_float
        matrix(3, 3) = 1.0_c_float
        matrix(4, 4) = 1.0_c_float
        call world%set_mesh(1, corners, indices, matrix)
        world%surface(1) = 9
        px(2) = -1.0_c_float
        py(2) = 0.49_c_float
        world%velocity_y(2) = -2.0_c_float
        call world%set_impacts(2, 1.0_c_float)
        call world%step(px, py, pz, scale, alive, DT)
        call check('Netzkontakt meldet einmal', world%impacts%count == 1)
        if (world%impacts%count == 1) call check('Netz-Untergrund und Dreiecknummer', &
            world%impacts%events(1)%surface == 9 .and. world%impacts%events(1)%part > 0)
    end subroutine mesh_floor

    subroutine contact_overflow()
        type(impact_store) :: store
        logical, allocatable :: asleep(:)
        integer :: n, i

        n = size(store%contacts) + 2
        call store%init(n)
        allocate (asleep(n))
        asleep = .false.
        store%minimum = 1.0_c_float
        store%sample%speed = 0.0_c_float
        do i = 2, n
            call store%accept(i, 1, 7, .false.)
        end do
        call check('Kontaktvorrat meldet Überlauf', store%history_warned)
        call check('langsame Kontakte erzeugen keine Ereignisse', store%count == 0)
        call store%begin_contacts()
        call store%end_contacts(asleep)
        call store%begin_step()
        store%sample%speed = 2.0_c_float
        call store%accept(n, 1, 7, .false.)
        call check('nach Trennung Kontaktplätze wiederverwendbar', store%count == 1 .and. .not. store%history_warned)
    end subroutine contact_overflow

    subroutine overflow()
        integer, parameter :: N = MAX_IMPACTS + 2
        type(body_world) :: world
        real(c_float) :: px(N), py(N), pz(N), scale(N)
        logical :: alive(N)
        integer :: i

        call setup(world, px, py, pz, scale, alive)
        do i = 2, N
            call world%set_body(i, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
            call world%set_turning(i, .true., UPRIGHT)
            px(i) = 2.0_c_float * real(i - 2, c_float)
            py(i) = 0.49_c_float
            world%velocity_y(i) = -2.0_c_float
            call world%set_impacts(i, 1.0_c_float)
        end do
        call world%step(px, py, pz, scale, alive, DT)
        call check('feste Obergrenze', world%impacts%count == MAX_IMPACTS)
        call check('genau eine überzählige Meldung', world%impacts%dropped == 1)
    end subroutine overflow
end program impact_check
