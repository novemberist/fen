! Area: light
! Von Hand gerechnete Keil-/Empfängerfälle, Randvorbehalte und derselbe Kern mit 1/4 Threads.
program shadow_culling_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use :: shadow_culling, only: sun_receiver_planes, spot_receiver_planes, shadow_receivers, shadow_receiver_ranges
    use :: parallel, only: set_thread_count
    implicit none
    integer, parameter :: N = 16384
    real(c_float) :: rays(3, 4), eye(3), toward(3), camera_planes(4, 6)
    real(real64) :: planes(4, 4), point(3), distance
    real(c_float), allocatable :: matrices(:, :, :)
    real(c_float) :: centers(3, 2), bounds(2)
    integer(c_int32_t) :: entries(N)
    integer :: models(N), i, k, threads, yaw, tilt
    integer :: range_first(4), range_count(4)
    logical :: safe(2), spared(N), keep(N), expected(N)
    real(c_float) :: angle, pitch, forward(3), right(3), up(3)
    real(c_float), parameter :: SIGNS(2, 4) = reshape([-1.0_c_float, -1.0_c_float, 1.0_c_float, -1.0_c_float, &
                                                     1.0_c_float, 1.0_c_float, -1.0_c_float, 1.0_c_float], [2, 4])

    allocate(matrices(4, 4, N))
    matrices = 0.0_c_float
    matrices(1, 1, :) = 1.0_c_float
    matrices(2, 2, :) = 1.0_c_float
    matrices(3, 3, :) = 1.0_c_float
    matrices(4, 4, :) = 1.0_c_float
    centers = 0.0_c_float
    bounds = 0.1_c_float
    safe = [.true., .false.]
    spared = .false.
    models = 1
    do i = 1, N
        entries(i) = int(i - 1, c_int32_t)
    end do
    eye = 0.0_c_float
    ! Kamera blickt -z, halbe Öffnung je Achse 45 Grad; Sonne +y. Der projizierte Keil ist |x| <= -z.
    do i = 1, 4
        rays(:, i) = [SIGNS(1, i), SIGNS(2, i), -1.0_c_float]
    end do
    toward = [0.0_c_float, 1.0_c_float, 0.0_c_float]
    call sun_receiver_planes(rays, toward, eye, planes)
    ! Zwei Ecken je Rand ergeben dieselbe Ebene. Streifende Fälle werden bewusst ganz zurückgenommen:
    ! bei symmetrischer Sonne parallel zur Bildhochachse dürfen alle Null bleiben.
    call require(all(planes == 0.0_real64), 'entartete doppelte Keilkanten bleiben konservativ')
    toward = [0.0_c_float, 1.0_c_float, 0.3_c_float]
    call sun_receiver_planes(rays, toward, eye, planes)
    call require(any(planes /= 0.0_real64), 'schräger Sonnenkeil entsteht')
    do i = 1, N
        select case (mod(i - 1, 4))
        case (0)
            matrices(1:3, 4, i) = [0.0_c_float, 0.0_c_float, -10.0_c_float]
        case (1)
            ! Derselbe sichtbare Empfänger, in Richtung Sonne verschoben: möglicher Werfer außerhalb des Bilds.
            matrices(1:3, 4, i) = [0.0_c_float, 100.0_c_float, 20.0_c_float]
        case (2)
            matrices(1:3, 4, i) = [100.0_c_float, 0.0_c_float, -10.0_c_float]
        case (3)
            matrices(1:3, 4, i) = [0.0_c_float, -100.0_c_float, 10.0_c_float]
        end select
    end do
    models(3) = 2
    spared(7) = .true.
    do threads = 1, 4, 3
        call set_thread_count(threads)
        call shadow_receivers(entries, models, matrices, centers, bounds, safe, spared, planes, &
                              0.1_real64, 250.0_real64, keep)
        call require(keep(1) .and. keep(2), 'Teil im Bild und hoher Werfer außerhalb des Bilds')
        call require(keep(3) .and. keep(7), 'Gerüst und später versetzter Knoten bleiben')
        call require(.not. keep(4) .and. .not. keep(11), 'Teil hinter Empfängern und außerhalb des Keils')
        if (threads == 1) then
            expected = keep
        else
            call require(all(keep .eqv. expected), '1 gegen 4 Threads bitgleich, vier echte Stücke')
        end if
    end do
    ! Sonne entlang und entgegen dem Blick: kein sicherer Keil.
    do k = -1, 1, 2
        toward = [0.0_c_float, 0.0_c_float, real(k, c_float)]
        call sun_receiver_planes(rays, toward, eye, planes)
        call require(all(planes == 0.0_real64), 'Sonne im/gegen den Sichtkegel')
    end do

    ! 16 Richtungen, drei Neigungen: Jede angenommene Keilebene enthält jeden Empfängerstrahl und die
    ! gesamte Linie zur Sonne. Unabhängige Punkte im Inneren statt nur der verwendeten vier Ecken.
    toward = [0.2_c_float, 0.8_c_float, 0.4_c_float]
    do yaw = 0, 15
        angle = real(yaw, c_float) * 8.0_c_float * atan(1.0_c_float) / 16.0_c_float
        right = [cos(angle), 0.0_c_float, sin(angle)]
        do tilt = -1, 1
            pitch = 0.6_c_float * real(tilt, c_float)
            forward = [sin(angle) * cos(pitch), sin(pitch), -cos(angle) * cos(pitch)]
            up = [-sin(angle) * sin(pitch), cos(pitch), cos(angle) * sin(pitch)]
            do i = 1, 4
                ! Auch eine gerollte Kamera; die Innenpunkte unten benutzen weiterhin dieselbe Blickachse.
                rays(:, i) = forward + 0.8_c_float * SIGNS(1, i) * (cos(0.7_c_float) * right + sin(0.7_c_float) * up) &
                                    + 0.5_c_float * SIGNS(2, i) * (-sin(0.7_c_float) * right + cos(0.7_c_float) * up)
            end do
            eye = [20000.0_c_float, 7.0_c_float, -3000.0_c_float]
            call sun_receiver_planes(rays, toward, eye, planes)
            do i = 1, 4
                point = real(eye, real64) + 80.0_real64 * real(0.7_c_float * rays(:, i) + 0.3_c_float * forward, real64) &
                        + 200.0_real64 * real(toward, real64)
                do k = 1, 4
                    distance = dot_product(planes(1:3, k), point) + planes(4, k)
                    call require(distance >= -1.0e-8_real64, 'alle Empfänger samt Weg zur Sonne liegen innen')
                end do
            end do
        end do
    end do

    ! Strahler vor der Kamera: Kameraebenen x-z, -x-z, y-z, -y-z; Licht (0,0,-2) innen.
    camera_planes = 0.0_c_float
    camera_planes(1:3, 1) = [1.0_c_float, 0.0_c_float, -1.0_c_float]
    camera_planes(1:3, 2) = [-1.0_c_float, 0.0_c_float, -1.0_c_float]
    camera_planes(1:3, 3) = [0.0_c_float, 1.0_c_float, -1.0_c_float]
    camera_planes(1:3, 4) = [0.0_c_float, -1.0_c_float, -1.0_c_float]
    call spot_receiver_planes(camera_planes, [0.0_c_float, 0.0_c_float, -2.0_c_float], planes)
    call require(all(sum(abs(planes), dim=1) > 0.0_real64), 'vier sichere Strahlerebenen')
    matrices(1:3, 4, 1) = [0.0_c_float, 0.0_c_float, -4.0_c_float]
    matrices(1:3, 4, 2) = [0.0_c_float, 0.0_c_float, 4.0_c_float]
    matrices(1:3, 4, 3) = [10.0_c_float, 0.0_c_float, -4.0_c_float]
    models(:3) = 1
    call shadow_receivers(entries(:3), models(:3), matrices, centers, bounds, safe, spared, planes, &
                          0.1_real64, 10.0_real64, keep(:3))
    call require(keep(1) .and. .not. keep(2) .and. .not. keep(3), 'Strahler: im Schatten, hinter Licht, außerhalb')
    call spot_receiver_planes(camera_planes, [0.0_c_float, 0.0_c_float, 2.0_c_float], planes)
    call require(all(planes == 0.0_real64), 'Licht außerhalb: unsichere Kameraebenen entfallen')

    ! Grenzfälle einer Kaskadenkante: eine Ebene x>=0, Kugelradius 1, Rand 0,1.
    planes = 0.0_real64
    planes(1, 1) = 1.0_real64
    bounds = 1.0_c_float
    matrices(1:3, 4, 1) = [-1.1_c_float, 0.0_c_float, 0.0_c_float]
    matrices(1:3, 4, 2) = [-2.0_c_float, 0.0_c_float, 0.0_c_float]
    matrices(1:3, 4, 3) = [0.0_c_float, 0.0_c_float, 0.0_c_float]
    call shadow_receivers(entries(:3), models(:3), matrices, centers, bounds, safe, spared, planes, &
                          0.1_real64, 250.0_real64, keep(:3))
    call require(keep(1) .and. .not. keep(2) .and. keep(3), 'Tangente samt Probenrand bleibt, klar außen entfällt')
    ! Scherung: max(Spaltenlänge) ist sqrt(2), die Stützweite entlang x aber sqrt(3).
    matrices(1, 2, 1) = 1.0_c_float
    matrices(1, 3, 1) = 1.0_c_float
    matrices(1:3, 4, 1) = [-1.8_c_float, 0.0_c_float, 0.0_c_float]
    call shadow_receivers(entries(:1), models(:1), matrices, centers, bounds, safe, spared, planes, &
                          0.1_real64, 250.0_real64, keep(:1))
    call require(keep(1), 'Scherung der Weltmatrix konservativ umschlossen')
    centers(:, 1) = [4.0_c_float, 0.0_c_float, 0.0_c_float]
    matrices(1:3, 4, 1) = [-4.0_c_float, 0.0_c_float, 0.0_c_float]
    call shadow_receivers(entries(:1), models(:1), matrices, centers, bounds, safe, spared, planes, &
                          0.1_real64, 250.0_real64, keep(:1))
    call require(keep(1), 'Modellmitte wird mit der gesamten Weltmatrix transformiert')
    centers = 0.0_c_float
    planes(4, 1) = -20000.0_real64
    matrices(1:3, 4, 1) = [19997.9_c_float, 0.0_c_float, 0.0_c_float]
    call shadow_receivers(entries(:1), models(:1), matrices, centers, bounds, safe, spared, planes, &
                          0.1_real64, 250.0_real64, keep(:1))
    call require(keep(1), 'Rundungsvorbehalt bei großen Weltkoordinaten')
    ! Reservierte Liste bleibt unverändert: zwei getrennte Überlebende begrenzen einen zusammenhängenden
    ! Zeichenbereich, die Lücke darin bleibt konservativ. Ganz ausgeschiedene und leere Modelle zeichnen nichts.
    keep(:9) = [.false., .true., .false., .true., .false., .false., .false., .false., .true.]
    expected = keep
    range_first = [0, 5, 8, 9]
    range_count = [5, 3, 1, 0]
    call shadow_receiver_ranges(keep(:9), range_first, range_count)
    call require(all(range_first == [1, 5, 8, 9]), 'Bereiche zeigen in die vollständige reservierte Liste')
    call require(all(range_count == [3, 0, 1, 0]), 'nur Ränder kürzen, innere Lücke und spätere Plätze bleiben')
    call require(all(keep .eqv. expected), 'Bereichskürzung verändert die vollständige Maske nicht')
    print '(a)', 'shadow_culling_check: alle Prüfungen bestanden'
contains
    subroutine require(ok, label)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: label
        if (ok) return
        print '(2a)', 'FEHLER: ', label
        error stop 1
    end subroutine require
end program shadow_culling_check
