! Area: physics
! Prüfstein der Körperwelt: eine kleine Szene auf einem Netz als Boden, einige Sekunden lang. Ein Stapel aus vier
! frei drehenden Kisten bleibt stehen, eine Spielfigur geht eine Rampe hinauf und steht oben, und ein Schwarm
! kleiner Kugeln in Reihen, Kugel an Kugel, kommt auf dem Boden zur Ruhe. Der Schwarm hat genug Körper und
! Berührungen untereinander, dass Bewegen und Auflösen der Paare in mehrere Stücke fallen (bodies: BODIES_PER_THREAD,
! PAIRS_PER_THREAD). Das Ergebnis hängt nicht von der Zahl der Threads ab: Derselbe Lauf mit 1 und 4 Threads ist
! bitgleich.
program physics_scene_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: bodies
    use :: parallel, only: set_thread_count
    implicit none

    integer, parameter :: SWARM = 2048, ROW = 64, FIGURE = 6, FIRST_BALL = 7, N = FIRST_BALL + SWARM - 1, FRAMES = 210
    real(c_float), parameter :: DT = 1.0_c_float / 60.0_c_float
    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float], [4, 4])
    type(body_world) :: world
    real(c_float) :: px(N), py(N), pz(N), scale(N), single(4, N), threaded(4, N)
    logical :: alive(N), figure_grounded
    integer :: failures, run, ball_pairs, awake

    failures = 0
    do run = 1, 2
        call set_thread_count(merge(1, 4, run == 1))
        call stage()
        call simulate()
        if (run == 1) then
            single(1, :) = px
            single(2, :) = py
            single(3, :) = pz
            single(4, :) = world%velocity_y(:N)
        else
            threaded(1, :) = px
            threaded(2, :) = py
            threaded(3, :) = pz
            threaded(4, :) = world%velocity_y(:N)
        end if
    end do
    call set_thread_count(1)

    call check("Stapel aus vier Kisten steht auf dem Netz", all(abs(px(2:5)) < 0.02_c_float) .and. &
               all(abs(pz(2:5)) < 0.02_c_float) .and. abs(py(5) - 3.5_c_float) < 0.06_c_float)
    call check("Spielfigur ist die Rampe hinauf gegangen und steht oben", px(FIGURE) > 8.5_c_float .and. &
               abs(py(FIGURE) - (2.0_c_float + 0.9_c_float)) < 0.05_c_float .and. figure_grounded)
    call check("Schwarm liegt auf dem Boden", all(py(FIRST_BALL:) > 0.05_c_float .and. py(FIRST_BALL:) < 1.0_c_float))
    call check("nach einer halben Sekunde ist der Schwarm wach, jede Kugel berührt ihre Nachbarn in der Reihe", &
               awake >= SWARM .and. ball_pairs == SWARM - SWARM / ROW)
    call check("Schwarm ruht", maxval(abs(world%velocity_y(FIRST_BALL:N))) < 0.1_c_float)
    call check("1 und 4 Threads: Orte und Tempo bitgleich", all(transfer(single, 0_c_int32_t, size(single)) == &
                                                               transfer(threaded, 0_c_int32_t, size(threaded))))

    if (failures > 0) then
        print '(a, i0, a)', "physics_scene_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "physics_scene_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

    ! Boden (Platz 1): ein Netz aus einer Ebene von -20 bis 4 in x, einer Rampe von 4 bis 8 auf die Höhe 2 und einem
    ! Absatz bis 14. Darauf der Stapel (Plätze 2 bis 5), die Figur und der Schwarm: 32 Reihen zu 64 Kugeln entlang x,
    ! Kugel an Kugel, die Reihen mit Abstand.
    subroutine stage()
        real(c_float) :: corners(3, 12)
        integer(c_int32_t) :: indices(18)
        integer :: i

        call world%init(N, 16384)
        alive = .true.
        px = 0.0_c_float
        py = 0.0_c_float
        pz = 0.0_c_float
        scale = 1.0_c_float
        corners = reshape([-20.0, 0.0, -20.0, -20.0, 0.0, 20.0, 4.0, 0.0, 20.0, 4.0, 0.0, -20.0, &
                           4.0, 0.0, -20.0, 4.0, 0.0, 20.0, 8.0, 2.0, 20.0, 8.0, 2.0, -20.0, &
                           8.0, 2.0, -20.0, 8.0, 2.0, 20.0, 14.0, 2.0, 20.0, 14.0, 2.0, -20.0], [3, 12])
        indices = int([0, 1, 2, 0, 2, 3, 4, 5, 6, 4, 6, 7, 8, 9, 10, 8, 10, 11], c_int32_t)
        call world%set_mesh(1, corners, indices, IDENTITY)
        do i = 2, 5
            call world%set_body(i, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
            call world%set_turning(i, .true., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
            py(i) = 0.5_c_float + 1.01_c_float * real(i - 2, c_float)
        end do
        call world%set_body(FIGURE, SHAPE_CAPSULE, [0.3_c_float, 0.6_c_float, 0.3_c_float], .true.)
        call world%set_character(FIGURE, 0.35_c_float, 0.7854_c_float)
        px(FIGURE) = 2.0_c_float
        py(FIGURE) = 0.9_c_float
        do i = FIRST_BALL, N
            call world%set_body(i, SHAPE_SPHERE, [0.15_c_float, 0.15_c_float, 0.15_c_float], .true.)
            px(i) = -19.8_c_float + 0.3_c_float * real(mod(i - FIRST_BALL, ROW), c_float)
            pz(i) = -19.0_c_float + 0.55_c_float * real((i - FIRST_BALL) / ROW, c_float)
            py(i) = 0.2_c_float
        end do
    end subroutine stage

    ! Dreieinhalb Sekunden; die Figur geht die ersten drei mit 2,5 m/s nach +x.
    subroutine simulate()
        integer :: frame

        do frame = 1, FRAMES
            if (frame <= 180) world%velocity_x(FIGURE) = 2.5_c_float
            if (frame == 181) world%velocity_x(FIGURE) = 0.0_c_float
            call world%step(px, py, pz, scale, alive, DT)
            if (frame == 30) then
                ball_pairs = count(world%pair_first(:world%pair_count) >= FIRST_BALL - 1)
                awake = world%active_count
            end if
        end do
        figure_grounded = world%grounded(FIGURE)
    end subroutine simulate
end program physics_scene_check
