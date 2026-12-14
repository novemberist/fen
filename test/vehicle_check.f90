! Area: physics
! Modultest für Fahrzeuge in bodies: Stehen auf den Federn, Anfahren, Höchsttempo, Bremsen, Lenken, Halten am Hang,
! Stand für Spielstände (vehicle_state, restore_vehicle).
program vehicle_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_quiet_nan, ieee_value
    use :: bodies
    use :: rigid_contacts, only: rotation_matrix
    implicit none

    integer, parameter :: N = 4
    real(c_float), parameter :: DT = 1.0_c_float / 60.0_c_float, PI = acos(-1.0_c_float)
    real(c_float), parameter :: UPRIGHT(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float], [4, 4])
    type(body_world) :: world
    real(c_float) :: px(N), py(N), pz(N), scale(N), axes(3, 3), rest, speed, fastest, start, pose(3, 4), slope
    real(c_float) :: corners(3, 4)
    integer(c_int32_t) :: indices(6)
    logical :: alive(N)
    integer :: failures, car, i
    integer, parameter :: TRACED = 90
    real(c_float) :: snapshot(VEHICLE_STATE_FLOATS), other(VEHICLE_STATE_FLOATS), bad(VEHICLE_STATE_FLOATS)
    real(c_float) :: body(13), course(17, TRACED), now(17)
    integer :: stated, apart

    failures = 0

    ! Der Wagen wird knapp über seiner Ruhelage abgesetzt und pendelt sich auf den Federn ein: Jedes Rad trägt ein
    ! Viertel, die Feder ist dabei um g durch (2 Pi mal Eigenfrequenz) zum Quadrat zusammengedrückt.
    call scene()
    rest = 0.3_c_float + 0.35_c_float + 0.35_c_float - 9.81_c_float / (2.0_c_float * PI * 1.6_c_float)**2
    call run(240)
    axes = rotation_matrix(world%spin(:, 2))
    call check("der Wagen steht auf seinen Federn in der berechneten Höhe", abs(py(2) - rest) < 0.015_c_float)
    call check("gerade und ohne zu kriechen", axes(2, 2) > 0.9995_c_float .and. abs(px(2)) < 0.02_c_float &
               .and. abs(pz(2)) < 0.02_c_float)
    call check("alle vier Räder stehen auf, der Aufbau schläft nicht", all(world%vehicles(car)%grounded(:4)) &
               .and. .not. world%asleep(2))
    call world%wheel_pose(car, 1, [px(2), py(2), pz(2)], pose, speed)
    call check("das Rad steht mit seiner Unterkante auf dem Boden", abs(pose(2, 4) - 0.35_c_float) < 0.02_c_float &
               .and. abs(pose(1, 4) - 0.8_c_float) < 0.02_c_float .and. abs(speed) < 0.05_c_float)

    ! Gas: Er fährt geradeaus nach vorn (+z) an, mit ungefähr der eingestellten Beschleunigung.
    world%vehicles(car)%throttle = 1.0_c_float
    call run(120)
    speed = world%velocity_z(2)
    call check("Gas: fährt nach vorn an, etwa mit der eingestellten Beschleunigung", speed > 8.0_c_float .and. speed < 12.5_c_float)
    call check("geradeaus, ohne auszubrechen oder zu kippen", abs(px(2)) < 0.1_c_float .and. abs(world%velocity_x(2)) < 0.1_c_float &
               .and. axes_up() > 0.99_c_float)
    ! Höchsttempo.
    fastest = 0.0_c_float
    do i = 1, 600
        call world%step(px, py, pz, scale, alive, DT)
        fastest = max(fastest, world%velocity_z(2))
        ! Der Boden ist endlich: zurücksetzen, bevor er zu Ende ist.
        if (pz(2) > 150.0_c_float) pz(2) = pz(2) - 300.0_c_float
    end do
    call check("über das Höchsttempo hinaus beschleunigt er nicht", fastest > 28.0_c_float .and. fastest < 31.5_c_float)

    ! Bremsen: kommt zum Stehen und bleibt stehen.
    world%vehicles(car)%throttle = 0.0_c_float
    world%vehicles(car)%brake = 1.0_c_float
    pz(2) = -100.0_c_float
    start = pz(2)
    call run(360)
    call check("Bremse: steht nach angemessenem Weg", abs(world%velocity_z(2)) < 0.05_c_float .and. pz(2) - start > 25.0_c_float &
               .and. pz(2) - start < 60.0_c_float)
    call check("und hat sich dabei nicht überschlagen", axes_up() > 0.98_c_float)

    ! Lenken: Mit Lenkung nach links (positiver Winkel) fährt er einen Bogen nach links (+x bei Fahrt nach +z).
    call scene()
    call run(60)
    world%vehicles(car)%throttle = 0.6_c_float
    world%vehicles(car)%steer = 0.3_c_float
    call run(180)
    axes = rotation_matrix(world%spin(:, 2))
    call check("Lenken nach links: Der Wagen dreht nach links und fährt einen Bogen", axes(1, 3) > 0.5_c_float &
               .and. px(2) > 1.0_c_float)
    call check("er bleibt dabei auf den Rädern", axes(2, 2) > 0.95_c_float .and. count(world%vehicles(car)%grounded(:4)) >= 3)

    ! Stand für Spielstände: mitten im Bogen festgehalten (nach einer ungeraden Zahl von Schritten), 90 Schritte
    ! weiter aufgezeichnet, dann Aufbau und Fahrzeug zurückgesetzt, wenn die Welt eine ungerade Zahl von Schritten
    ! weiter ist: Der Verlauf danach ist bitgleich, auch der Takt, in dem die Reifen gerechnet werden.
    call scene()
    call run(60)
    world%vehicles(car)%throttle = 0.6_c_float
    world%vehicles(car)%steer = 0.3_c_float
    call run(121)
    call world%vehicle_state(car, snapshot, stated)
    body = [px(2), py(2), pz(2), world%velocity_x(2), world%velocity_y(2), world%velocity_z(2), world%spin(:, 2), &
            world%angular(:, 2)]
    call check("der Stand nennt Fassung, vier Räder, Gas, Lenkung und Bremse und je Rad drei Zahlen", stated == 18 &
               .and. snapshot(1) == 1.0_c_float .and. snapshot(2) == 4.0_c_float .and. snapshot(3) == 0.6_c_float &
               .and. snapshot(4) == 0.3_c_float .and. snapshot(5) == 0.0_c_float .and. snapshot(7) == world%vehicles(car)%roll(1) &
               .and. snapshot(7) > 0.0_c_float .and. all(snapshot(19:) == 0.0_c_float))
    do i = 1, TRACED
        call world%step(px, py, pz, scale, alive, DT)
        course(:, i) = followed()
    end do
    call run(1)
    world%vehicles(car)%throttle = 0.0_c_float
    world%vehicles(car)%steer = 0.0_c_float
    world%vehicles(car)%roll = 0.0_c_float
    px(2) = body(1)
    py(2) = body(2)
    pz(2) = body(3)
    world%velocity_x(2) = body(4)
    world%velocity_y(2) = body(5)
    world%velocity_z(2) = body(6)
    world%spin(:, 2) = body(7:10)
    world%previous_spin(:, 2) = body(7:10)
    world%angular(:, 2) = body(11:13)
    call check("der Stand lässt sich zurücksetzen", world%restore_vehicle(car, snapshot))
    call world%vehicle_state(car, other, stated)
    call check("danach liest sich derselbe Stand", stated == 18 .and. all(other == snapshot))
    apart = 0
    do i = 1, TRACED
        call world%step(px, py, pz, scale, alive, DT)
        now = followed()
        apart = apart + count(now /= course(:, i))
    end do
    call check("nach dem Zurücksetzen ist der Verlauf 90 Schritte lang bitgleich (1530 Zahlen)", apart == 0)
    ! Was nicht passt, ändert nichts: andere Zahl von Rädern, andere Fassung, zu kurz, eine Zahl, die keine ist.
    call world%vehicle_state(car, snapshot, stated)
    bad = snapshot
    bad(2) = 3.0_c_float
    call check("ein Stand für drei Räder wird abgelehnt", .not. world%restore_vehicle(car, bad))
    bad = snapshot
    bad(1) = 9.0_c_float
    call check("eine andere Fassung wird abgelehnt", .not. world%restore_vehicle(car, bad))
    call check("eine zu kurze Reihe wird abgelehnt", .not. world%restore_vehicle(car, snapshot(:17)) &
               .and. .not. world%restore_vehicle(car, snapshot(:3)))
    bad = snapshot
    bad(8) = ieee_value(1.0_c_float, ieee_quiet_nan)
    call check("eine Zahl, die keine ist, wird abgelehnt", .not. world%restore_vehicle(car, bad))
    bad = snapshot
    bad(4) = huge(1.0_c_float)
    call check("eine riesige Zahl wird abgelehnt", .not. world%restore_vehicle(car, bad))
    call check("ein Fahrzeug, das es nicht gibt, hat keinen Stand", .not. world%restore_vehicle(car + 1, snapshot) &
               .and. .not. world%restore_vehicle(0, snapshot))
    call world%vehicle_state(car, other, stated)
    call check("abgelehnte Stände haben nichts geändert", all(other == snapshot))
    call world%vehicle_state(car + 1, other, stated)
    call check("vehicle_state liefert für ein fehlendes Fahrzeug nichts", stated == 0 .and. all(other == 0.0_c_float))
    bad = snapshot
    bad(3) = 7.0_c_float
    bad(5) = -2.0_c_float
    bad(8) = 5.0_c_float
    call check("Gas, Bremse und Federlänge außerhalb ihres Bereichs werden hineingeholt", world%restore_vehicle(car, bad) &
               .and. world%vehicles(car)%throttle == 1.0_c_float .and. world%vehicles(car)%brake == 0.0_c_float &
               .and. world%vehicles(car)%length(1) == world%vehicles(car)%travel(1))

    ! Am Hang (15 Grad): Mit gezogener Bremse steht er; ohne rollt er hinab.
    slope = 15.0_c_float * PI / 180.0_c_float
    call scene()
    corners = reshape([-10.0, 0.0, -30.0, -10.0, 0.0, 30.0, 10.0, 0.0, 30.0, 10.0, 0.0, -30.0], [3, 4])
    corners(2, :) = -corners(3, :) * tan(slope)
    indices = [0, 1, 2, 0, 2, 3]
    call world%set_mesh(1, corners, indices, IDENTITY)
    call world%set_turning(2, .true., [sin(0.5_c_float * slope), 0.0_c_float, 0.0_c_float, cos(0.5_c_float * slope)])
    py(2) = 1.1_c_float
    world%vehicles(car)%brake = 1.0_c_float
    call run(240)
    start = pz(2)
    call run(180)
    call check("am Hang mit gezogener Bremse steht er", abs(pz(2) - start) < 0.05_c_float)
    world%vehicles(car)%brake = 0.0_c_float
    call run(180)
    call check("ohne Bremse rollt er hinab", pz(2) - start > 2.0_c_float)

    call world%remove_vehicle(car)
    call check("ohne Fahrzeug ist der Aufbau wieder ein gewöhnlicher Körper", .not. world%rides(2) .and. world%vehicle_count == 0)

    if (failures == 0) then
        print '(a)', "vehicle_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "vehicle_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    ! Ebener Boden (600 lang) und darauf ein Wagen: Aufbau 1,8 mal 0,6 mal 4, Masse 20, vier Räder mit Radius und
    ! Federweg 0,35, die vorderen lenken, alle treiben an.
    subroutine scene()
        call world%init(N, 64)
        px = 0.0_c_float
        py = 0.0_c_float
        pz = 0.0_c_float
        scale = 1.0_c_float
        alive = .true.
        alive(3:) = .false.
        py(1) = -0.5_c_float
        call world%set_body(1, SHAPE_BOX, [300.0_c_float, 0.5_c_float, 300.0_c_float], .false.)
        call world%set_body(2, SHAPE_BOX, [0.9_c_float, 0.3_c_float, 2.0_c_float], .true.)
        world%inverse_mass(2) = 1.0_c_float / 20.0_c_float
        call world%set_turning(2, .true., UPRIGHT)
        py(2) = 1.0_c_float
        car = world%add_vehicle(2)
        associate (v => world%vehicles(car))
            v%wheels = 4
            v%anchor(:, 1) = [0.8_c_float, -0.3_c_float, 1.4_c_float]
            v%anchor(:, 2) = [-0.8_c_float, -0.3_c_float, 1.4_c_float]
            v%anchor(:, 3) = [0.8_c_float, -0.3_c_float, -1.4_c_float]
            v%anchor(:, 4) = [-0.8_c_float, -0.3_c_float, -1.4_c_float]
            v%radius(:4) = 0.35_c_float
            v%travel(:4) = 0.35_c_float
            v%steers(:4) = [.true., .true., .false., .false.]
            v%drives(:4) = .true.
            v%acceleration = 5.0_c_float
        end associate
    end subroutine scene

    ! Was den Verlauf eines Fahrzeugs ausmacht: Ort, Tempo, Lage und Drehung des Aufbaus, Drehwinkel der Räder.
    function followed() result(numbers)
        real(c_float) :: numbers(17)

        numbers = [px(2), py(2), pz(2), world%velocity_x(2), world%velocity_y(2), world%velocity_z(2), world%spin(:, 2), &
                   world%angular(:, 2), world%vehicles(car)%roll(:4)]
    end function followed

    function axes_up() result(up)
        real(c_float) :: up

        real(c_float) :: r(3, 3)

        r = rotation_matrix(world%spin(:, 2))
        up = r(2, 2)
    end function axes_up

    subroutine run(steps)
        integer, intent(in) :: steps

        integer :: k

        do k = 1, steps
            call world%step(px, py, pz, scale, alive, DT)
        end do
    end subroutine run

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program vehicle_check
