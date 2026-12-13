! Area: physics
! Formversatz der Körper (bodies_offsets.f90) über den Entity-Speicher, wie das Spiel ihn ruft: Eine Form mit
! Versatz o an einer Entity bei p verhält sich bitgleich wie eine Form ohne Versatz bei p + o; der Ort der Entity ist
! danach Mitte − o. Ruhende Körper wandern nicht, Strahlen und Abfragen treffen die Form an der Mitte, Körper ohne
! Versatz bleiben bitgleich, Neuanlegen setzt zurück, und das Ergebnis hängt nicht an der Zahl der Threads.
program body_offset_check
    use, intrinsic :: iso_c_binding, only: c_float, c_f_pointer
    use, intrinsic :: iso_fortran_env, only: real64
    use :: bodies, only: body_world, ray_hit, ray_pass, SHAPE_BOX, SHAPE_CAPSULE, SHAPE_SPHERE
    use :: body_filters, only: body_filter
    use :: bodies_queries, only: query_result
    use :: entities, only: entity_store
    use :: parallel, only: set_thread_count
    use :: rigid_contacts, only: rotation_matrix
    implicit none

    real(c_float), parameter :: TICK = 1.0_c_float / 60.0_c_float
    real(c_float), parameter :: HALF_PI = 1.5707963267948966_c_float
    real(c_float), parameter :: O(3) = [0.0_c_float, 0.75_c_float, 0.5_c_float]
    integer, parameter :: SHAPES(3) = [SHAPE_SPHERE, SHAPE_BOX, SHAPE_CAPSULE]
    character(len=*), parameter :: SHAPE_NAMES(3) = ["Kugel  ", "Quader ", "Kapsel "]
    type(entity_store), target :: store_a, store_b
    type(body_world) :: world_a, world_b
    integer :: failures, k, i, id
    logical :: same

    failures = 0

    ! 1. Gleichwertigkeit je Form, auch frei drehend: Mitte und Tempo bitgleich über 300 Schritte.
    do k = 1, 3
        call equivalence(SHAPES(k), .false., trim(SHAPE_NAMES(k)))
    end do
    call equivalence(SHAPE_BOX, .true., "frei drehender Quader")
    call equivalence(SHAPE_CAPSULE, .true., "frei drehende Kapsel")

    ! 2. Ruhe: ein gedrehter unbeweglicher Quader mit Versatz und eine liegende Kiste behalten ihren Ort bitgleich.
    call fresh(store_a, world_a, 3)
    call ground(store_a, world_a)
    id = add(store_a, world_a, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .false., [3.1_c_float, 0.0_c_float, 0.37_c_float])
    call put(store_a, 4, id, 0.7_c_float)
    call world_a%set_offset(id + 1, [0.3_c_float, 0.7_c_float, -0.11_c_float])
    i = add(store_a, world_a, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true., [-3.3_c_float, 0.2_c_float, 0.71_c_float])
    call put(store_a, 4, i, 0.4_c_float)
    call world_a%set_offset(i + 1, [0.13_c_float, 0.5_c_float, 0.07_c_float])
    do k = 1, 120
        call store_a%step_bodies(world_a, TICK)
    end do
    block
        real(c_float) :: still(3), lying(3)
        still = [3.1_c_float, 0.0_c_float, 0.37_c_float]
        lying = store_a%position_of(i)
        call check(abs(lying(2)) < 0.01_c_float, "die Kiste mit Versatz 0,5 liegt mit dem Ursprung am Boden")
        call check(world_a%asleep(i + 1), "die Kiste mit Versatz schläft ein")
        do k = 1, 600
            call store_a%step_bodies(world_a, TICK)
        end do
        call check(all(store_a%position_of(id) == still), "der unbewegliche gedrehte Quader steht nach 720 Schritten bitgleich am Anfang")
        call check(all(store_a%position_of(i) == lying), "die schlafende Kiste wandert nicht")
    end block

    ! 3. Strahlen und Abfragen treffen die Form an der Mitte (Hochachse 90 Grad: Versatz x wird -z).
    call fresh(store_a, world_a, 2)
    id = add(store_a, world_a, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .false., [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call put(store_a, 4, id, HALF_PI)
    call world_a%set_offset(id + 1, [4.0_c_float, 0.0_c_float, 0.0_c_float])
    block
        type(ray_hit) :: hit
        type(ray_pass) :: passes(4)
        type(query_result) :: results(4)
        integer :: count, total, error, work(3)
        real(c_float) :: center(3)

        center = store_a%body_center(world_a, id)
        call check(abs(center(1)) < 1.0e-5_c_float .and. abs(center(3) + 4.0_c_float) < 1.0e-5_c_float, &
                   "Mitte des gedrehten Versatzes bei z = -4")
        hit = store_a%raycast_bodies(world_a, [0.0_c_float, 5.0_c_float, -4.0_c_float], &
                                     [0.0_c_float, -1.0_c_float, 0.0_c_float], 20.0_c_float, -1)
        call check(hit%entity == id .and. abs(hit%distance - 4.5_c_float) < 1.0e-4_c_float, "raycast trifft die versetzte Form")
        hit = store_a%raycast_bodies(world_a, [0.0_c_float, 5.0_c_float, 0.0_c_float], &
                                     [0.0_c_float, -1.0_c_float, 0.0_c_float], 20.0_c_float, -1)
        call check(hit%entity < 0, "raycast am Ursprung der Entity geht vorbei")
        hit = store_a%raycast_body(world_a, id + 1, [0.0_c_float, 5.0_c_float, -4.0_c_float], &
                                   [0.0_c_float, -1.0_c_float, 0.0_c_float], 20.0_c_float)
        call check(hit%entity == id, "raycast_body trifft die versetzte Form")
        call store_a%raycast_bodies_all(world_a, [0.0_c_float, 5.0_c_float, -4.0_c_float], &
                                        [0.0_c_float, -1.0_c_float, 0.0_c_float], 20.0_c_float, -1, passes, count)
        call check(count == 1, "raycast_all findet die versetzte Form")
        call store_a%query_bodies(world_a, 0, [0.0_real64, 0.0_real64, -4.0_real64], [0.0_real64, 0.0_real64, -4.0_real64], &
                                  0.1_real64, [0.0_real64, 0.0_real64, 0.0_real64], 0.0_real64, body_filter(), -1, .false., &
                                  results, count, total, error, work)
        call check(error == 0 .and. count == 1, "eine Volumenabfrage an der Mitte findet die Form")
        call store_a%query_bodies(world_a, 0, [0.0_real64, 0.0_real64, 0.0_real64], [0.0_real64, 0.0_real64, 0.0_real64], &
                                  0.1_real64, [0.0_real64, 0.0_real64, 0.0_real64], 0.0_real64, body_filter(), -1, .false., &
                                  results, count, total, error, work)
        call check(error == 0 .and. count == 0, "eine Volumenabfrage am Ursprung der Entity findet nichts")
    end block

    ! 4. Frei drehend: Der Ursprung kreist um die Mitte (Abstand bleibt |o|), die Mitte ist der Drehpunkt.
    call fresh(store_a, world_a, 2)
    id = add(store_a, world_a, SHAPE_BOX, [0.5_c_float, 0.25_c_float, 0.5_c_float], .true., [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call world_a%set_turning(id + 1, .true., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call world_a%set_offset(id + 1, [1.0_c_float, 0.0_c_float, 0.0_c_float])
    world_a%gravity = 0.0_c_float
    world_a%angular(:, id + 1) = [0.0_c_float, 2.0_c_float, 0.0_c_float]
    world_a%spin_drag(id + 1) = 0.0_c_float
    do k = 1, 60
        call store_a%step_bodies(world_a, TICK)
    end do
    block
        real(c_float) :: center(3), place(3)
        center = store_a%body_center(world_a, id)
        place = store_a%position_of(id)
        ! Die Entity steht im Ursprung, die Mitte also bei x = 1; dort bleibt sie, der Ursprung wandert auf dem Kreis.
        call check(norm2(center - [1.0_c_float, 0.0_c_float, 0.0_c_float]) < 1.0e-4_c_float, &
                   "die Mitte bleibt beim Drehen am Ort")
        call check(abs(norm2(place - center) - 1.0_c_float) < 1.0e-4_c_float .and. norm2(place) > 0.5_c_float, &
                   "der Ursprung der Entity kreist um die Mitte")
    end block

    ! 4b. Rollende Kugel mit Hochachse: erst um die Hochachse, dann mit spin gedreht (wie das Bild).
    call fresh(store_a, world_a, 2)
    id = add(store_a, world_a, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true., [0.0_c_float, 2.0_c_float, 0.0_c_float])
    call put(store_a, 4, id, HALF_PI)
    world_a%rolls(id + 1) = .true.
    world_a%spin(:, id + 1) = [0.0_c_float, 0.0_c_float, sin(0.25_c_float), cos(0.25_c_float)]
    call world_a%set_offset(id + 1, [1.0_c_float, 0.0_c_float, 0.0_c_float])
    block
        real(c_float) :: expected(3)
        expected = [0.0_c_float, 2.0_c_float, 0.0_c_float] + &
                   matmul(rotation_matrix(world_a%spin(:, id + 1)), [0.0_c_float, 0.0_c_float, -1.0_c_float])
        call check(norm2(store_a%body_center(world_a, id) - expected) < 1.0e-5_c_float, &
                   "rollende Kugel: Versatz erst um die Hochachse, dann mit der Lage gedreht")
    end block

    ! 5. Körper ohne Versatz bleiben bitgleich, wenn anderswo einer einen hat; Neuanlegen setzt zurück; Netze und
    ! leere Plätze nehmen keinen Versatz.
    call fresh(store_a, world_a, 4)
    call fresh(store_b, world_b, 4)
    call ground(store_a, world_a)
    call ground(store_b, world_b)
    id = add(store_a, world_a, SHAPE_BOX, [0.4_c_float, 0.4_c_float, 0.4_c_float], .true., [0.0_c_float, 3.0_c_float, 0.0_c_float])
    i = add(store_b, world_b, SHAPE_BOX, [0.4_c_float, 0.4_c_float, 0.4_c_float], .true., [0.0_c_float, 3.0_c_float, 0.0_c_float])
    k = add(store_a, world_a, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true., [50.0_c_float, 3.0_c_float, 0.0_c_float])
    k = add(store_b, world_b, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true., [50.0_c_float, 3.0_c_float, 0.0_c_float])
    call world_a%set_offset(k + 1, [0.0_c_float, 0.5_c_float, 0.0_c_float])
    same = .true.
    do k = 1, 200
        call store_a%step_bodies(world_a, TICK)
        call store_b%step_bodies(world_b, TICK)
        same = same .and. all(store_a%position_of(id) == store_b%position_of(i))
    end do
    call check(same, "ein Körper ohne Versatz läuft bitgleich, auch wenn ein anderer einen hat")
    call world_a%set_body(3, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true.)
    call check(world_a%offset_count == 0 .and. all(world_a%offset(:, 3) == 0.0_c_float), "Neuanlegen der Form setzt den Versatz zurück")
    call world_a%set_offset(4, [1.0_c_float, 0.0_c_float, 0.0_c_float])
    call check(world_a%offset_count == 0, "ein Platz ohne Körper nimmt keinen Versatz")

    ! 6. Viele Körper mit und ohne Versatz: 1 und 4 Threads bitgleich.
    call threads_alike()

    if (failures > 0) then
        write (*, '(a, i0, a)') "body_offset_check: ", failures, " Fehler"
        stop 1
    end if
    print '(a)', "body_offset_check: alle Prüfungen bestanden"

contains

    ! Ein Feld der Entities (component wie entity_store%array_address: 0..2 Ort, 4 Hochachse), erste n Plätze.
    function field(store, component, n) result(values)
        type(entity_store), intent(in), target :: store
        integer, intent(in) :: component, n
        real(c_float) :: values(n)
        real(c_float), pointer :: all_values(:)

        call c_f_pointer(store%array_address(component), all_values, [store%capacity()])
        values = all_values(:n)
    end function field

    subroutine put(store, component, id, value)
        type(entity_store), intent(inout), target :: store
        integer, intent(in) :: component, id
        real(c_float), intent(in) :: value
        real(c_float), pointer :: all_values(:)

        call c_f_pointer(store%array_address(component), all_values, [store%capacity()])
        all_values(id + 1) = value
    end subroutine put

    subroutine fresh(store, world, capacity)
        type(entity_store), intent(inout), target :: store
        type(body_world), intent(inout) :: world
        integer, intent(in) :: capacity

        call store%init(capacity)
        call world%init(capacity, 4 * capacity + 64)
    end subroutine fresh

    subroutine ground(store, world)
        type(entity_store), intent(inout), target :: store
        type(body_world), intent(inout) :: world
        integer :: id
        id = add(store, world, SHAPE_BOX, [100.0_c_float, 0.5_c_float, 100.0_c_float], .false., &
                 [0.0_c_float, -0.5_c_float, 0.0_c_float])
    end subroutine ground

    function add(store, world, shape, half, dynamic, place) result(id)
        type(entity_store), intent(inout), target :: store
        type(body_world), intent(inout) :: world
        integer, intent(in) :: shape
        real(c_float), intent(in) :: half(3), place(3)
        logical, intent(in) :: dynamic
        integer :: id

        id = store%spawn(0)
        call world%clear(id + 1)
        call world%set_body(id + 1, shape, half, dynamic)
        call put(store, 0, id, place(1))
        call put(store, 1, id, place(2))
        call put(store, 2, id, place(3))
    end function add

    ! Welt a: Form ohne Versatz bei p + o; Welt b: dieselbe Form mit Versatz o bei p. Ein Hindernis schräg darunter,
    ! damit Berührungen, Gleiten und (frei drehend) Kippen vorkommen.
    subroutine equivalence(shape, turning, name)
        integer, intent(in) :: shape
        logical, intent(in) :: turning
        character(len=*), intent(in) :: name

        real(c_float), parameter :: P(3) = [0.25_c_float, 2.0_c_float, -0.5_c_float]
        real(c_float) :: half(3), center_b(3)
        integer :: a, b, step
        logical :: centers, origins, paces

        half = [0.3_c_float, 0.4_c_float, 0.3_c_float]
        if (shape == SHAPE_SPHERE) half = 0.3_c_float
        call fresh(store_a, world_a, 4)
        call fresh(store_b, world_b, 4)
        call ground(store_a, world_a)
        call ground(store_b, world_b)
        a = add(store_a, world_a, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .false., [0.5_c_float, 0.25_c_float, 0.25_c_float])
        b = add(store_b, world_b, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .false., [0.5_c_float, 0.25_c_float, 0.25_c_float])
        a = add(store_a, world_a, shape, half, .true., P + O)
        b = add(store_b, world_b, shape, half, .true., P)
        if (turning) then
            call world_a%set_turning(a + 1, .true., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
            call world_b%set_turning(b + 1, .true., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
        end if
        call world_b%set_offset(b + 1, O)
        if (turning) then
            world_a%angular(:, a + 1) = [1.5_c_float, 0.5_c_float, -2.0_c_float]
            world_b%angular(:, b + 1) = [1.5_c_float, 0.5_c_float, -2.0_c_float]
        end if
        centers = .true.
        origins = .true.
        paces = .true.
        do step = 1, 300
            call store_a%step_bodies(world_a, TICK)
            call store_b%step_bodies(world_b, TICK)
            center_b = store_b%body_center(world_b, b)
            centers = centers .and. all(center_b == store_a%position_of(a))
            if (.not. turning) origins = origins .and. all(store_b%position_of(b) == store_a%position_of(a) - O)
            paces = paces .and. world_a%velocity_x(a + 1) == world_b%velocity_x(b + 1) .and. &
                    world_a%velocity_y(a + 1) == world_b%velocity_y(b + 1) .and. &
                    world_a%velocity_z(a + 1) == world_b%velocity_z(b + 1)
        end do
        call check(centers .and. paces, name // ": Mitte und Tempo wie ohne Versatz an der Mitte (300 Schritte bitgleich)")
        if (.not. turning) call check(origins, name // ": Ort der Entity ist Mitte minus Versatz")
        if (turning) then
            call check(norm2(store_b%position_of(b) - (center_b - matmul(rotation_matrix(world_b%spin(:, b + 1)), O))) &
                       < 1.0e-5_c_float, name // ": Ursprung = Mitte − R(Lage) · Versatz")
            call check(any(abs(world_b%spin(1:3, b + 1)) > 1.0e-3_c_float), name // ": hat sich gedreht (Voraussetzung)")
            ! Ohne Masse dreht spin den Versatz nicht mehr: Die gemerkte Mitte gilt dann nicht weiter.
            world_b%inverse_mass(b + 1) = 0.0_c_float
            center_b = store_b%body_center(world_b, b)
            call check(all(center_b == store_b%position_of(b) + O), &
                       name // ": nach Masse 0 gilt die Mitte neu aus dem Ort (spin zählt nicht mehr)")
        end if
    end subroutine equivalence

    subroutine threads_alike()
        integer, parameter :: COUNT = 2400
        real(c_float), allocatable :: first(:, :)
        integer :: run, n, id, step

        do run = 1, 2
            call set_thread_count(merge(1, 4, run == 1))
            call fresh(store_a, world_a, COUNT + 1)
            call ground(store_a, world_a)
            do n = 1, COUNT
                id = add(store_a, world_a, merge(SHAPE_BOX, SHAPE_SPHERE, mod(n, 2) == 0), &
                         [0.2_c_float, 0.2_c_float, 0.2_c_float], .true., &
                         [real(mod(n, 40), c_float) * 0.5_c_float, 0.3_c_float + real(n / 40, c_float) * 0.45_c_float, &
                          real(mod(n * 7, 13), c_float) * 0.03_c_float])
                if (mod(n, 3) == 0) call world_a%set_offset(id + 1, [0.0_c_float, 0.1_c_float, 0.05_c_float])
                if (mod(n, 4) == 0) call world_a%set_turning(id + 1, .true., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
            end do
            do step = 1, 20
                call store_a%step_bodies(world_a, TICK)
            end do
            n = store_a%slot_count()
            if (run == 1) then
                first = reshape([field(store_a, 0, n), field(store_a, 1, n), field(store_a, 2, n)], [n, 3])
            else
                call check(all(first == reshape([field(store_a, 0, n), field(store_a, 1, n), field(store_a, 2, n)], &
                                                [n, 3])), "2400 Körper, ein Drittel mit Versatz: 1 und 4 Threads bitgleich")
            end if
        end do
        call set_thread_count(1)
    end subroutine threads_alike

    subroutine check(condition, label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label

        if (condition) then
            print '(2a)', "  ok   ", label
        else
            print '(2a)', "  FEHLER (body_offset_check) ", label
            failures = failures + 1
        end if
    end subroutine check

end program body_offset_check
