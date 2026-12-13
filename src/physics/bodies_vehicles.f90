! Körperwelt, vierter Teil: Fahrzeuge. Ein Fahrzeug ist ein frei drehender Quader (der Aufbau) mit Rädern, die
! keine Körper sind: Von jedem Aufhängepunkt fällt ein Strahl im Sinn des Aufbaus nach unten. Wo er etwas trifft,
! steht das Rad auf; die Feder drückt den Aufbau entlang der Bodennormale hoch, und der Reifen überträgt am
! Aufstandspunkt Seitenführung, Antrieb und Bremse, jeweils höchstens im Verhältnis zur Last des Rads.
! Alles wirkt als Stoß auf den Aufbau, einmal je Teilschritt vor dem Bewegen.
submodule (bodies) bodies_vehicles
    implicit none

    real(c_float), parameter :: TWO_PI = 6.2831853_c_float
    ! Ohne Gas und Bremse bremst der Motor leicht mit (Beschleunigung); so rollt ein Wagen auf ebener Strecke aus
    ! und steht dann.
    real(c_float), parameter :: ENGINE_DRAG = 0.6_c_float
    ! Fassung des Stands eines Fahrzeugs (vehicle_state); wer dessen Aufbau ändert, erhöht sie.
    real(c_float), parameter :: VEHICLE_STATE_VERSION = 1.0_c_float
    ! Knapp über dem größten Lenkwinkel, den vehicle_control zulässt (60 Grad), im Bogenmaß.
    real(c_float), parameter :: STEER_LIMIT = 1.05_c_float

contains

    ! Macht den beweglichen, frei drehenden Quader auf dem Platz body zum Aufbau eines Fahrzeugs (noch ohne
    ! Räder); liefert dessen Nummer oder 0.
    module function add_vehicle(self, body) result(id)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: body
        integer :: id

        integer :: i

        id = 0
        if (self%kind(body) /= BODY_DYNAMIC .or. self%rides(body)) return
        do i = 1, MAX_VEHICLES
            if (.not. self%vehicles(i)%used) then
                id = i
                exit
            end if
        end do
        if (id == 0) then
            call self%diagnostics%overflow(LIMIT_VEHICLES)
            return
        end if
        self%vehicles(id) = vehicle(used=.true., body=body)
        self%vehicle_count = max(self%vehicle_count, id)
        self%rides(body) = .true.
        self%wake(body) = .true.
    end function add_vehicle

    module subroutine remove_vehicle(self, id)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: id

        if (id < 1 .or. id > MAX_VEHICLES) return
        if (.not. self%vehicles(id)%used) return
        self%rides(self%vehicles(id)%body) = .false.
        self%vehicles(id) = vehicle()
        do while (self%vehicle_count > 0)
            if (self%vehicles(self%vehicle_count)%used) exit
            self%vehicle_count = self%vehicle_count - 1
        end do
    end subroutine remove_vehicle

    ! Ein Teilschritt für alle Fahrzeuge.
    module subroutine drive_vehicles(self, px, py, pz, scale, alive, h, substep)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: h
        integer, intent(in) :: substep

        type(ray_hit) :: hit
        real(c_float) :: axes(3, 3), inertia(3, 3), center(3), velocity(3), spin(3), mass, share, stiffness, damper
        real(c_float) :: origin(3), down(3), arm(3), normal(3), at_point(3), load, push, ahead(3), aside(3), turned(3)
        real(c_float) :: grip_arm(3), along, across, limit, wanted, weight, angle, change(3), twist(3), falling(3)
        real(c_float) :: pushes(MAX_WHEELS), normals(3, MAX_WHEELS), arms(3, MAX_WHEELS)
        integer :: id, a, wheel, driven, turn

        do id = 1, self%vehicle_count
            associate (car => self%vehicles(id))
                if (.not. car%used .or. car%wheels == 0) cycle
                a = car%body
                if (a > size(px)) cycle
                if (.not. alive(a) .or. .not. rigid(self, a)) cycle
                ! Außerhalb des aktiven Bereichs steht es fest.
                if (self%held(a)) cycle
                ! Ein Fahrzeug schläft nicht; war sein Aufbau es noch, ist er ab dem nächsten Schritt wach.
                if (self%asleep(a)) then
                    self%wake(a) = .true.
                    cycle
                end if
                axes = orientation(self, a)
                inertia = world_inertia(self, a, scale(a))
                center = [px(a), py(a), pz(a)]
                velocity = [self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)]
                spin = self%angular(:, a)
                weight = self%inverse_mass(a)
                mass = 1.0_c_float / weight
                ! Jedes Rad trägt seinen Anteil des Aufbaus. Härte und Dämpfung folgen aus Eigenfrequenz und
                ! Dämpfungsmaß und sind so begrenzt, dass ein Teilschritt nicht über das Ziel hinausschießt.
                share = mass / real(car%wheels, c_float)
                stiffness = min(share * (TWO_PI * car%frequency)**2, 0.5_c_float * share / h**2)
                damper = min(2.0_c_float * car%damping * sqrt(stiffness * share), 0.5_c_float * share / h)
                driven = max(count(car%drives(:car%wheels)), 1)
                down = -axes(:, 2)

                ! Erst alle Federn aus demselben Stand, dann zusammen aufbringen: Nacheinander gerechnet sähe jedes
                ! Rad schon den Stoß der vorigen, und der Aufbau bekäme mit jedem Schritt einen kleinen Drall zur
                ! Seite der ersten (so kroch ein stehender Wagen seitwärts).
                change = 0.0_c_float
                twist = 0.0_c_float
                do wheel = 1, car%wheels
                    origin = center + matmul(axes, car%anchor(:, wheel))
                    hit = raycast(self, px, py, pz, scale, alive, origin, down, car%travel(wheel) + car%radius(wheel), a)
                    car%grounded(wheel) = hit%entity >= 0
                    pushes(wheel) = 0.0_c_float
                    if (.not. car%grounded(wheel)) then
                        car%length(wheel) = car%travel(wheel)
                        cycle
                    end if
                    car%length(wheel) = max(hit%distance - car%radius(wheel), 0.0_c_float)
                    normals(:, wheel) = hit%normal
                    arms(:, wheel) = hit%point - center
                    ! Feder und Dämpfer: drücken entlang der Bodennormale, nie ziehen.
                    at_point = velocity + cross_product(spin, arms(:, wheel))
                    load = max(stiffness * (car%travel(wheel) - car%length(wheel)) &
                               - damper * dot_product(at_point, hit%normal), 0.0_c_float)
                    pushes(wheel) = load * h
                    change = change + weight * pushes(wheel) * hit%normal
                    twist = twist + matmul(inertia, cross_product(arms(:, wheel), pushes(wheel) * hit%normal))
                end do
                velocity = velocity + change
                spin = spin + twist
                ! Die Schwerkraft dieses Teilschritts kommt erst beim Bewegen dazu. Die Reifen rechnen schon mit ihr:
                ! Sonst liefe ein Wagen am Hang in jedem Schritt ein Stück los, bevor die Bremse es merkt.
                falling = merge(self%gravity * self%gravity_scale(a) * h, [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                self%inverse_mass(a) > 0.0_c_float)

                ! Dann die Reifen, Rad für Rad, abwechselnd von vorn und von hinten durch die Liste.
                do turn = 1, car%wheels
                    wheel = merge(turn, car%wheels + 1 - turn, modulo(self%step_number + car%phase + substep, 2) == 0)
                    if (.not. car%grounded(wheel)) cycle
                    normal = normals(:, wheel)
                    arm = arms(:, wheel)
                    ! Richtung, in die das Rad rollt (gelenkt um die Hochachse des Aufbaus), in der Ebene des Bodens,
                    ! und quer dazu.
                    angle = merge(car%steer, 0.0_c_float, car%steers(wheel))
                    turned = matmul(axes, [sin(angle), 0.0_c_float, cos(angle)])
                    ahead = turned - dot_product(turned, normal) * normal
                    if (norm2(ahead) < 1.0e-4_c_float) cycle
                    ahead = ahead / norm2(ahead)
                    aside = cross_product(normal, ahead)
                    ! Die Reifenkräfte greifen ein Stück über dem Boden an (lean), damit der Aufbau in Kurven und beim
                    ! Bremsen nicht stärker kippt und nickt, als man es einem Wagen abnimmt.
                    grip_arm = arm + normal * car%lean * dot_product(-arm, normal)
                    limit = pushes(wheel)

                    ! Seitenführung: nimmt die Bewegung quer zum Rad heraus.
                    at_point = velocity + falling + cross_product(spin, grip_arm)
                    across = -dot_product(at_point, aside) / (weight + lever_of(inertia, grip_arm, aside))
                    across = min(max(across, -car%grip_side * limit), car%grip_side * limit)
                    velocity = velocity + weight * across * aside
                    spin = spin + matmul(inertia, cross_product(grip_arm, across * aside))

                    ! Längs: Antrieb bis zum Höchsttempo, Bremse und Mitbremsen des Motors gegen das Rollen.
                    at_point = velocity + falling + cross_product(spin, grip_arm)
                    along = dot_product(at_point, ahead)
                    car%roll(wheel) = modulo(car%roll(wheel) + along / car%radius(wheel) * h, TWO_PI)
                    wanted = 0.0_c_float
                    if (car%drives(wheel) .and. abs(car%throttle) > 1.0e-3_c_float) then
                        if (along * sign(1.0_c_float, car%throttle) < car%top_speed) then
                            wanted = car%throttle * car%acceleration * mass * h / real(driven, c_float)
                        end if
                    end if
                    push = (car%brake * car%braking + merge(ENGINE_DRAG, 0.0_c_float, abs(car%throttle) < 1.0e-3_c_float)) &
                           * mass * h / real(car%wheels, c_float)
                    wanted = wanted + min(max(-along / (weight + lever_of(inertia, grip_arm, ahead)), -push), push)
                    wanted = min(max(wanted, -car%grip_forward * limit), car%grip_forward * limit)
                    velocity = velocity + weight * wanted * ahead
                    spin = spin + matmul(inertia, cross_product(grip_arm, wanted * ahead))
                end do

                self%velocity_x(a) = velocity(1)
                self%velocity_y(a) = velocity(2)
                self%velocity_z(a) = velocity(3)
                self%angular(:, a) = spin
            end associate
        end do
    end subroutine drive_vehicles

    ! Tempo des Fahrzeugs nach vorn (+z des Aufbaus), rückwärts negativ; 0, wenn es das Fahrzeug nicht gibt.
    module function forward_speed(self, id) result(speed)
        class(body_world), intent(in) :: self
        integer, intent(in) :: id
        real(c_float) :: speed

        real(c_float) :: axes(3, 3)

        speed = 0.0_c_float
        if (id < 1 .or. id > MAX_VEHICLES) return
        if (.not. self%vehicles(id)%used) return
        associate (a => self%vehicles(id)%body)
            axes = orientation(self, a)
            speed = dot_product([self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)], axes(:, 3))
        end associate
    end function forward_speed

    ! Der Stand eines Fahrzeugs als Zahlenreihe für Spielstände: alles, was drive_vehicles von Schritt zu Schritt
    ! mitführt und was nicht aus den Einstellungen des Anlegens folgt. Den Aufbau (Ort, Lage, Tempo, Drehung) trägt
    ! der Abzug seiner Entity (api_snapshot.f90). count nennt die belegten Zahlen (0: Das Fahrzeug gibt es nicht).
    !   1      Fassung (VEHICLE_STATE_VERSION)
    !   2      Zahl der Räder
    !   3      Gas, wie der Fahrer es zuletzt gesetzt hat (-1 bis 1)
    !   4      Lenkwinkel im Bogenmaß
    !   5      Bremse (0 bis 1)
    !   6      Takt der Reifen im nächsten Schritt (0 oder 1): ob sie im ersten Teilschritt von hinten gerechnet werden
    !   7..    je Rad drei Zahlen: Drehwinkel (0 bis 2 Pi), Länge der Feder, steht auf (1 oder 0)
    ! Die Federn führen über die Schritte nichts mit: Ihr Druck folgt in jedem Teilschritt aus Lage und Tempo des
    ! Aufbaus. Länge und Aufstehen stehen dennoch im Stand, damit das Bild der Räder (wheel_pose) gleich nach dem
    ! Laden stimmt, bevor der erste Schritt sie neu bestimmt.
    module subroutine vehicle_state(self, id, values, count)
        class(body_world), intent(in) :: self
        integer, intent(in) :: id
        real(c_float), intent(out) :: values(VEHICLE_STATE_FLOATS)
        integer, intent(out) :: count

        integer :: wheel

        values = 0.0_c_float
        count = 0
        if (id < 1 .or. id > MAX_VEHICLES) return
        associate (car => self%vehicles(id))
            if (.not. car%used) return
            values(1) = VEHICLE_STATE_VERSION
            values(2) = real(car%wheels, c_float)
            values(3) = car%throttle
            values(4) = car%steer
            values(5) = car%brake
            ! drive_vehicles sieht im nächsten Schritt die Schrittnummer plus eins.
            values(6) = real(modulo(self%step_number + 1 + car%phase, 2), c_float)
            do wheel = 1, car%wheels
                values(4 + 3 * wheel) = car%roll(wheel)
                values(5 + 3 * wheel) = car%length(wheel)
                values(6 + 3 * wheel) = merge(1.0_c_float, 0.0_c_float, car%grounded(wheel))
            end do
            count = 6 + 3 * car%wheels
        end associate
    end subroutine vehicle_state

    ! Setzt ein frisch angelegtes Fahrzeug auf den Stand aus vehicle_state. .false. und keine Änderung, wenn es das
    ! Fahrzeug nicht gibt, die Fassung oder die Zahl der Räder nicht passt, die Reihe zu kurz ist oder eine Zahl
    ! darin nicht endlich ist (Zahlen aus einer Datei). Was außerhalb seines Bereichs liegt, wird hineingeholt.
    module function restore_vehicle(self, id, values) result(ok)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: values(:)
        logical :: ok

        integer :: wheel, wheels

        ok = .false.
        if (id < 1 .or. id > MAX_VEHICLES .or. size(values) < 6) return
        if (.not. self%vehicles(id)%used) return
        if (values(1) /= VEHICLE_STATE_VERSION) return
        wheels = self%vehicles(id)%wheels
        ! Der Vergleich scheitert auch für eine Zahl, die keine ist.
        if (.not. values(2) == real(wheels, c_float)) return
        if (size(values) < 6 + 3 * wheels) return
        if (.not. all(abs(values(:6 + 3 * wheels)) < 1.0e6_c_float)) return
        associate (car => self%vehicles(id))
            car%throttle = min(max(values(3), -1.0_c_float), 1.0_c_float)
            car%steer = min(max(values(4), -STEER_LIMIT), STEER_LIMIT)
            car%brake = min(max(values(5), 0.0_c_float), 1.0_c_float)
            car%phase = modulo(merge(1, 0, values(6) > 0.5_c_float) - (self%step_number + 1), 2)
            do wheel = 1, wheels
                car%roll(wheel) = modulo(values(4 + 3 * wheel), TWO_PI)
                car%length(wheel) = min(max(values(5 + 3 * wheel), 0.0_c_float), car%travel(wheel))
                car%grounded(wheel) = values(6 + 3 * wheel) > 0.5_c_float
            end do
            self%wake(car%body) = .true.
        end associate
        ok = .true.
    end function restore_vehicle

    ! Wie leicht ein Stoß entlang direction am Hebel arm den Aufbau dreht (wie lever in bodies_contacts).
    pure function lever_of(inertia, arm, direction) result(share)
        real(c_float), intent(in) :: inertia(3, 3), arm(3), direction(3)
        real(c_float) :: share

        share = dot_product(cross_product(matmul(inertia, cross_product(arm, direction)), arm), direction)
    end function lever_of

    ! Lage eines Rads für das Bild: pose(:, 4) ist seine Mitte in der Welt, pose(:, 1:3) sind seine Achsen (quer,
    ! hoch, vorwärts; gelenkt und um seine Achse gedreht). center ist der Ort des Aufbaus. forward_speed: Tempo des
    ! Fahrzeugs nach vorn.
    module subroutine wheel_pose(self, id, wheel, center, pose, forward_speed)
        class(body_world), intent(in) :: self
        integer, intent(in) :: id, wheel
        real(c_float), intent(in) :: center(3)
        real(c_float), intent(out) :: pose(3, 4), forward_speed

        real(c_float) :: axes(3, 3), steering(3, 3), rolling(3, 3), angle

        pose = 0.0_c_float
        forward_speed = 0.0_c_float
        if (id < 1 .or. id > MAX_VEHICLES) return
        associate (car => self%vehicles(id))
            if (.not. car%used .or. wheel < 1 .or. wheel > car%wheels) return
            axes = orientation(self, car%body)
            angle = merge(car%steer, 0.0_c_float, car%steers(wheel))
            steering = reshape([cos(angle), 0.0_c_float, -sin(angle), 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                                sin(angle), 0.0_c_float, cos(angle)], [3, 3])
            angle = car%roll(wheel)
            rolling = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, cos(angle), sin(angle), &
                               0.0_c_float, -sin(angle), cos(angle)], [3, 3])
            pose(:, 1:3) = matmul(axes, matmul(steering, rolling))
            pose(:, 4) = center + matmul(axes, car%anchor(:, wheel) - [0.0_c_float, car%length(wheel), 0.0_c_float])
            forward_speed = dot_product([self%velocity_x(car%body), self%velocity_y(car%body), self%velocity_z(car%body)], &
                                        axes(:, 3))
        end associate
    end subroutine wheel_pose

end submodule bodies_vehicles
