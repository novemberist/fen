! Skript-API für Fahrzeuge (src/physics/bodies_vehicles.f90).
module api_vehicles
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_loc, c_ptr
    use :: physics_diagnostics, only: LIMIT_WHEELS
    use :: bodies, only: MAX_VEHICLES, MAX_WHEELS, VEHICLE_STATE_FLOATS
    use :: engine_world, only: physics, scene_entities
    use :: math3d, only: decompose
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: api_vehicle_add_wheel, api_vehicle_control, api_vehicle_create, api_vehicle_remove, api_vehicle_restore, &
        api_vehicle_set_engine, api_vehicle_set_grip, api_vehicle_set_suspension, api_vehicle_speed, api_vehicle_state, &
        api_vehicle_wheel

    real(c_float), parameter :: RADIANS = atan(1.0_c_float) / 45.0_c_float
    ! Die Zahlenreihe für den Stand eines Fahrzeugs (vehicle_state schreibt sie, vehicle_restore liest sie). Skripte
    ! halten ihre Adresse: Sie wechselt nie.
    real(c_float), save, target :: state_values(VEHICLE_STATE_FLOATS) = 0.0_c_float

contains

    function known(id) result(ok)
        integer(c_int), intent(in) :: id
        logical :: ok

        ok = id >= 0 .and. id < MAX_VEHICLES
        if (ok) ok = physics%vehicles(id + 1)%used
    end function known

    function api_vehicle_create(entity_handle) result(id)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: id

        integer :: entity

        id = -1
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        id = int(physics%add_vehicle(entity + 1) - 1, c_int)
        if (id < 0) print '(a)', "vehicle_create: kein beweglicher Körper, schon ein Fahrzeug oder zu viele Fahrzeuge"
    end function api_vehicle_create

    function api_vehicle_add_wheel(id, x, y, z, radius, travel, steers, drives) result(wheel)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y, z, radius, travel
        logical(c_bool), intent(in) :: steers, drives
        integer(c_int) :: wheel

        wheel = -1
        if (.not. known(id)) return
        associate (car => physics%vehicles(id + 1))
            if (car%wheels == MAX_WHEELS) then
                call physics%diagnostics%overflow(LIMIT_WHEELS)
                call limit_miss("Räder je Fahrzeug", 1, MAX_WHEELS)
                return
            end if
            car%wheels = car%wheels + 1
            car%anchor(:, car%wheels) = [x, y, z]
            car%radius(car%wheels) = max(radius, 0.01_c_float)
            car%travel(car%wheels) = max(travel, 0.01_c_float)
            car%length(car%wheels) = car%travel(car%wheels)
            car%steers(car%wheels) = logical(steers)
            car%drives(car%wheels) = logical(drives)
            wheel = int(car%wheels - 1, c_int)
        end associate
    end function api_vehicle_add_wheel

    subroutine api_vehicle_set_suspension(id, frequency, damping)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: frequency, damping

        if (.not. known(id)) return
        physics%vehicles(id + 1)%frequency = max(frequency, 0.1_c_float)
        physics%vehicles(id + 1)%damping = max(damping, 0.0_c_float)
    end subroutine api_vehicle_set_suspension

    subroutine api_vehicle_set_engine(id, acceleration, braking, top_speed)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: acceleration, braking, top_speed

        if (.not. known(id)) return
        physics%vehicles(id + 1)%acceleration = max(acceleration, 0.0_c_float)
        physics%vehicles(id + 1)%braking = max(braking, 0.0_c_float)
        physics%vehicles(id + 1)%top_speed = max(top_speed, 0.0_c_float)
    end subroutine api_vehicle_set_engine

    subroutine api_vehicle_set_grip(id, side, forward, lean)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: side, forward, lean

        if (.not. known(id)) return
        physics%vehicles(id + 1)%grip_side = max(side, 0.0_c_float)
        physics%vehicles(id + 1)%grip_forward = max(forward, 0.0_c_float)
        physics%vehicles(id + 1)%lean = min(max(lean, 0.0_c_float), 1.0_c_float)
    end subroutine api_vehicle_set_grip

    subroutine api_vehicle_control(id, throttle, steer_degrees, brake)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: throttle, steer_degrees, brake

        if (.not. known(id)) return
        physics%vehicles(id + 1)%throttle = min(max(throttle, -1.0_c_float), 1.0_c_float)
        physics%vehicles(id + 1)%steer = min(max(steer_degrees, -60.0_c_float), 60.0_c_float) * RADIANS
        physics%vehicles(id + 1)%brake = min(max(brake, 0.0_c_float), 1.0_c_float)
    end subroutine api_vehicle_control

    function api_vehicle_wheel(id, wheel) result(address)
        integer(c_int), intent(in) :: id, wheel
        type(c_ptr) :: address

        real(c_float), save, target :: state(8) = 0.0_c_float
        real(c_float) :: pose(3, 4), m(4, 4), position(3), rotation(3), size(3), speed

        state = 0.0_c_float
        address = c_loc(state)
        if (.not. known(id)) return
        associate (car => physics%vehicles(id + 1))
            if (wheel < 0 .or. wheel >= car%wheels) return
            call physics%wheel_pose(int(id) + 1, int(wheel) + 1, scene_entities%body_center(physics, car%body - 1), pose, speed)
            m = 0.0_c_float
            m(1:3, 1:3) = pose(:, 1:3)
            m(1:3, 4) = pose(:, 4)
            m(4, 4) = 1.0_c_float
            call decompose(m, position, rotation, size)
            state(1:3) = position
            state(4:6) = rotation
            state(7) = merge(1.0_c_float, 0.0_c_float, car%grounded(wheel + 1))
            state(8) = 1.0_c_float - car%length(wheel + 1) / car%travel(wheel + 1)
        end associate
    end function api_vehicle_wheel

    ! Schreibt den Stand des Fahrzeugs (Aufbau der Reihe: vehicle_state in bodies_vehicles.f90) in die gemeinsame
    ! Zahlenreihe und liefert deren Adresse. Gibt es das Fahrzeug nicht, steht als Fassung 0 darin.
    function api_vehicle_state(id) result(address)
        integer(c_int), intent(in) :: id
        type(c_ptr) :: address

        integer :: count

        address = c_loc(state_values)
        state_values = 0.0_c_float
        if (known(id)) call physics%vehicle_state(int(id) + 1, state_values, count)
    end function api_vehicle_state

    ! Setzt das Fahrzeug auf den Stand, den das Skript vorher in die Zahlenreihe geschrieben hat. .false. und keine
    ! Änderung, wenn es das Fahrzeug nicht gibt oder der Stand nicht zu ihm passt.
    function api_vehicle_restore(id) result(ok)
        integer(c_int), intent(in) :: id
        logical(c_bool) :: ok

        ok = .false._c_bool
        if (known(id)) ok = logical(physics%restore_vehicle(int(id) + 1, state_values), c_bool)
    end function api_vehicle_restore

    function api_vehicle_speed(id) result(speed)
        integer(c_int), intent(in) :: id
        real(c_float) :: speed

        speed = 0.0_c_float
        if (.not. known(id)) return
        speed = physics%forward_speed(int(id) + 1)
    end function api_vehicle_speed

    subroutine api_vehicle_remove(id)
        integer(c_int), intent(in) :: id

        if (known(id)) call physics%remove_vehicle(int(id) + 1)
    end subroutine api_vehicle_remove

end module api_vehicles
