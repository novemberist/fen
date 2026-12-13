! Area: physics
! Gelenke und passive Gliederpuppen: Was an Gelenken hängt und aufliegt, kommt zur Ruhe und kriecht nicht.
!
! Geprüft wird an kleinen Anordnungen (ein Quader auf dem Boden, daran eine Kapsel, die ein Scharnier am Anschlag
! in der Luft hält, auch auf einem Netz als Boden; zwei Quader mit einer Kapsel in der Luft dazwischen; zwei
! aufliegende Glieder) und an einer Gliederpuppe aus einem Abzug der Körperwelt (test/reference/puppet_creep.txt).
! Der Schlaf ist dabei abgestellt (die Ruhezeiten werden vor jedem Schritt gelöscht), weil er das Kriechen verdeckt;
! zuletzt schläft dieselbe Puppe mit Schlaf ein.
program puppet_creep_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: bodies
    implicit none

    real(c_float), parameter :: DT = 1.0_c_float / 60.0_c_float
    character(len=*), parameter :: ONE = "test/reference/puppet_creep.txt"
    type(body_world) :: world
    real(c_float), allocatable :: px(:), py(:), pz(:), scale(:)
    logical, allocatable :: alive(:)
    character(len=32) :: text
    integer :: failures, slots, k
    real(c_float) :: way, fastest

    failures = 0

    ! Zwei Glieder, beide liegen auf.
    call arrange("flat")
    call drift(5, way, fastest)
    call check("zwei aufliegende Glieder mit Gelenk ruhen", way < 1.0e-4_c_float .and. fastest < 1.0e-3_c_float)

    ! Die kleinsten Anordnungen, die kriechen könnten, mit und ohne Dämpfung der Glieder.
    do k = 1, 4
        text = merge("cantilever      ", "bridge          ", k <= 2)
        if (mod(k, 2) == 0) text = trim(text) // "-plain"
        call arrange(trim(text))
        call drift(5, way, fastest)
        call check(trim(text) // ": ruht", way < 1.0e-4_c_float .and. fastest < 1.0e-3_c_float)
    end do

    ! Dasselbe auf einem Netz als Boden: Dort bringt der Löser keinen Druck vom vorigen Teilschritt mit, die Ruhe ist
    ! deshalb nicht genau, aber begrenzt.
    call arrange("cantilever-mesh")
    call drift(5, way, fastest)
    call check("cantilever-mesh: in der fünften Sekunde höchstens 5 mm Weg", way < 5.0e-3_c_float)

    ! Eine Gliederpuppe: ohne Schlaf zehn Sekunden.
    call load(ONE)
    call drift(10, way, fastest)
    call check("eine Puppe: ohne Schlaf kommt in der zehnten Sekunde kein Glied weiter als 1,5 cm", way < 0.015_c_float)

    ! Dieselbe Puppe mit Schlaf: Innerhalb von 5 s schlafen alle Glieder.
    call load(ONE)
    do k = 1, 300
        call world%step(px, py, pz, scale, alive, DT)
        if (all(world%asleep(:slots) .or. .not. alive .or. world%kind(:slots) /= BODY_DYNAMIC)) exit
    end do
    call check("eine Puppe: mit Schlaf schläft sie innerhalb von 5 s ein", k <= 300)

    if (failures == 0) then
        print '(a)', "puppet_creep_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "puppet_creep_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

    ! Ein Schritt der Körperwelt; es kommt keine Ruhezeit zusammen, und nichts schläft ein.
    subroutine advance()
        world%rest_time = 0.0_c_float
        world%still_time = 0.0_c_float
        call world%step(px, py, pz, scale, alive, DT)
    end subroutine advance

    ! Rechnet seconds Sekunden ohne Schlaf und nennt für die letzte den weitesten Weg eines Glieds und das größte
    ! Tempo am Ende.
    subroutine drift(seconds, far, pace)
        integer, intent(in) :: seconds
        real(c_float), intent(out) :: far, pace

        integer :: tick, i
        real(c_float), allocatable :: before(:, :)

        do tick = 1, 60 * (seconds - 1)
            call advance()
        end do
        allocate (before(3, slots))
        before(1, :) = px
        before(2, :) = py
        before(3, :) = pz
        do tick = 1, 60
            call advance()
        end do
        far = 0.0_c_float
        pace = 0.0_c_float
        do i = 1, slots
            if (.not. alive(i)) cycle
            if (world%kind(i) /= BODY_DYNAMIC) cycle
            far = max(far, norm2([px(i), py(i), pz(i)] - before(:, i)))
            pace = max(pace, norm2([world%velocity_x(i), world%velocity_y(i), world%velocity_z(i)]))
        end do
    end subroutine drift

    subroutine clear_scene(count)
        integer, intent(in) :: count

        if (allocated(px)) deallocate (px, py, pz, scale, alive)
        slots = count
        allocate (px(slots), py(slots), pz(slots), scale(slots), alive(slots))
        px = 0.0_c_float
        py = 0.0_c_float
        pz = 0.0_c_float
        scale = 1.0_c_float
        alive = .false.
        call world%init(slots, 256)
    end subroutine clear_scene

    ! Kleine Anordnungen: flat (zwei Kapseln mit Kugelgelenk, beide liegen auf), bridge (zwei Quader auf dem Boden,
    ! dazwischen eine Kapsel in der Luft an zwei Kugelgelenken), cantilever (ein Quader auf dem Boden, daran eine
    ! Kapsel, die ein Scharnier am Anschlag waagerecht in der Luft hält). Mit dem Zusatz "-plain" ohne die Dämpfung
    ! und Trägheit der Puppenglieder, mit "-mesh" auf einem Netz aus zwei Dreiecken statt auf einem Quader.
    subroutine arrange(name)
        character(len=*), intent(in) :: name

        real(c_float), parameter :: LYING(4) = [0.0_c_float, 0.0_c_float, sqrt(0.5_c_float), sqrt(0.5_c_float)]
        real(c_float), parameter :: UPRIGHT(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                               0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                               0.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                                                               0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float], [4, 4])
        real(c_float) :: corners(3, 4)
        integer(c_int32_t) :: indices(6)
        integer :: joint, i

        call clear_scene(4)
        alive = .true.
        if (index(name, "-mesh") > 0) then
            corners = reshape([-7.5, 0.0, -7.5, -7.5, 0.0, 7.5, 7.5, 0.0, 7.5, 7.5, 0.0, -7.5], [3, 4])
            indices = [0, 1, 2, 0, 2, 3]
            call world%set_mesh(1, corners, indices, IDENTITY)
        else
            py(1) = -0.5_c_float
            call world%set_body(1, SHAPE_BOX, [7.5_c_float, 0.5_c_float, 7.5_c_float], .false.)
        end if
        if (index(name, "flat") > 0) then
            alive(4) = .false.
            call part(2, SHAPE_CAPSULE, [0.06_c_float, 0.2_c_float, 0.06_c_float], [0.0_c_float, 0.06_c_float, 0.0_c_float], LYING, 6.0_c_float)
            call part(3, SHAPE_CAPSULE, [0.05_c_float, 0.2_c_float, 0.05_c_float], [0.53_c_float, 0.06_c_float, 0.0_c_float], LYING, 3.0_c_float)
            joint = world%add_joint(JOINT_BALL, 3, 2, [px(3), py(3), pz(3)], [px(2), py(2), pz(2)], &
                                    [0.27_c_float, 0.06_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float])
        else if (index(name, "bridge") > 0) then
            call part(2, SHAPE_BOX, [0.15_c_float, 0.15_c_float, 0.15_c_float], [0.0_c_float, 0.15_c_float, 0.0_c_float], UPRIGHT, 12.0_c_float)
            call part(3, SHAPE_CAPSULE, [0.05_c_float, 0.2_c_float, 0.05_c_float], [0.4_c_float, 0.15_c_float, 0.0_c_float], LYING, 4.0_c_float)
            call part(4, SHAPE_BOX, [0.1_c_float, 0.15_c_float, 0.1_c_float], [0.75_c_float, 0.15_c_float, 0.0_c_float], UPRIGHT, 5.0_c_float)
            joint = world%add_joint(JOINT_BALL, 3, 2, [px(3), py(3), pz(3)], [px(2), py(2), pz(2)], &
                                    [0.15_c_float, 0.15_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float])
            joint = world%add_joint(JOINT_BALL, 4, 3, [px(4), py(4), pz(4)], [px(3), py(3), pz(3)], &
                                    [0.65_c_float, 0.15_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float])
        else
            alive(4) = .false.
            call part(2, SHAPE_BOX, [0.15_c_float, 0.15_c_float, 0.15_c_float], [0.0_c_float, 0.15_c_float, 0.0_c_float], UPRIGHT, 12.0_c_float)
            call part(3, SHAPE_CAPSULE, [0.05_c_float, 0.2_c_float, 0.05_c_float], [0.4_c_float, 0.15_c_float, 0.0_c_float], LYING, 3.0_c_float)
            joint = world%add_joint(JOINT_HINGE, 3, 2, [px(3), py(3), pz(3)], [px(2), py(2), pz(2)], &
                                    [0.15_c_float, 0.15_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 1.0_c_float])
            call world%limit_joint(joint, 0.0_c_float, 2.0_c_float)
        end if
        do i = 2, slots
            if (.not. alive(i)) cycle
            call world%set_group(i, 1)
            if (index(name, "-plain") > 0) cycle
            world%friction(i) = 0.8_c_float
            world%speed_cap(i) = 12.0_c_float
            world%spin_cap(i) = 30.0_c_float
            world%inertia_scale(i) = 2.0_c_float
            world%inertia_floor(i) = 0.5_c_float
            world%drag(i) = 0.3_c_float
            world%spin_drag(i) = 3.0_c_float
        end do
    end subroutine arrange

    subroutine part(slot, shape, half, place, lie, mass)
        integer, intent(in) :: slot, shape
        real(c_float), intent(in) :: half(3), place(3), lie(4), mass

        call world%set_body(slot, shape, half, .true.)
        call world%set_turning(slot, .true., lie)
        world%inverse_mass(slot) = 1.0_c_float / mass
        px(slot) = place(1)
        py(slot) = place(2)
        pz(slot) = place(3)
    end subroutine part

    ! Lädt einen Abzug der Körperwelt. Aufbau: eine Zeile mit der Zahl der Körper und der Gelenke; je Körper vier
    ! Zeilen (Platz, Art, Form, Gruppe, ob er frei dreht; halbe Maße, Ort, Skalierung; Geschwindigkeit,
    ! Drehgeschwindigkeit, Lage; Kehrwert der Masse, Rückprall, Reibung, Anteil der Schwerkraft, Grenzen für Tempo
    ! und Drehung, Faktor und Boden der Trägheit, Dämpfung von Tempo und Drehung); je Gelenk vier Zeilen (Art und
    ! die beiden Plätze; Anker und Achsen in beiden Körpern; die Marken und die Kegelachse; Anschläge, Schwenk,
    ! Reibung). Die Gruppen der Schicht zählen von 131072 herab und werden hier zu 1, 2, 3.
    subroutine load(file)
        character(len=*), intent(in) :: file

        integer :: unit, count, joints, i, slot, kind, shape, group, a, b, most
        logical :: turning
        real(c_float) :: half(3), place(3), size, velocity(3), angular(3), spin(4), rest(10), row(12)

        open (newunit=unit, file=file, status='old', action='read')
        read (unit, *) count, joints
        most = 0
        do i = 1, count
            read (unit, *) slot
            read (unit, *)
            read (unit, *)
            read (unit, *)
            most = max(most, slot)
        end do
        rewind (unit)
        read (unit, *) count, joints
        call clear_scene(most)
        do i = 1, count
            read (unit, *) slot, kind, shape, group, turning
            read (unit, *) half, place, size
            read (unit, *) velocity, angular, spin
            read (unit, *) rest
            alive(slot) = .true.
            px(slot) = place(1)
            py(slot) = place(2)
            pz(slot) = place(3)
            scale(slot) = size
            call world%set_body(slot, shape, half, kind == BODY_DYNAMIC)
            if (turning) call world%set_turning(slot, .true., spin)
            world%velocity_x(slot) = velocity(1)
            world%velocity_y(slot) = velocity(2)
            world%velocity_z(slot) = velocity(3)
            world%angular(:, slot) = angular
            world%inverse_mass(slot) = rest(1)
            world%bounce(slot) = rest(2)
            world%friction(slot) = rest(3)
            world%gravity_scale(slot) = rest(4)
            world%speed_cap(slot) = rest(5)
            world%spin_cap(slot) = rest(6)
            world%inertia_scale(slot) = rest(7)
            world%inertia_floor(slot) = rest(8)
            world%drag(slot) = rest(9)
            world%spin_drag(slot) = rest(10)
            if (group > 0) call world%set_group(slot, 131073 - group)
        end do
        do i = 1, joints
            read (unit, *) kind, a, b
            world%joint_kind(i) = kind
            world%joint_a(i) = a
            world%joint_b(i) = b
            read (unit, *) row
            world%joint_at_a(:, i) = row(1:3)
            world%joint_at_b(:, i) = row(4:6)
            world%joint_axis_a(:, i) = row(7:9)
            world%joint_axis_b(:, i) = row(10:12)
            read (unit, *) row
            world%joint_mark_a(:, i) = row(1:3)
            world%joint_mark_b(:, i) = row(4:6)
            world%joint_mark_c(:, i) = row(7:9)
            world%joint_cone_b(:, i) = row(10:12)
            read (unit, *) row(1:4)
            world%joint_low(i) = row(1)
            world%joint_high(i) = row(2)
            world%joint_swing(i) = row(3)
            world%joint_friction(i) = row(4)
            world%joint_rest(i) = 0.0_c_float
            world%joint_speed(i) = 0.0_c_float
            if (kind /= JOINT_NONE) then
                world%jointed(a) = .true.
                if (b > 0) world%jointed(b) = .true.
            end if
        end do
        world%joint_count = joints
        close (unit)
    end subroutine load
end program puppet_creep_check
