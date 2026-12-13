! Scharnierachse und gezeigter Winkelbereich aus Abläufen. Nur beim Einrichten, niemals je Bild.
! 121 gleichmäßig verteilte Zeitpunkte je Ablauf, beide Enden eingeschlossen. Abläufe nach Namen geordnet;
! Kovarianz seriell in doppelter Genauigkeit, fester Jacobi-Takt und eindeutiges Vorzeichen der Hauptachse.
module clip_hinges
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: animation, only: rig, channel, pose_matrices, matrix_quaternion
    use :: math3d, only: inverse_affine
    implicit none
    private
    public :: infer_hinge, hinge_signature
    integer, parameter :: SAMPLES = 120
    real(real64), parameter :: PI = acos(-1.0_real64)
    ! Pose, Elterninverse und Bezugsdrehung entstehen in float. Deren Rundungsreste sind keine Bewegung.
    ! Etwa 0,00044 Grad: je Probe filtern, damit mehr Abläufe nicht mehr vermeintlichen Schwung ergeben.
    real(real64), parameter :: MIN_ROTATION = 64.0_real64 * real(epsilon(1.0_c_float), real64)

contains

    ! Inhalt statt Dateiuhr: Neuladen, freigegebene Modellplätze und unveränderte glTF-Dateien mit neuem .bin
    ! dürfen keine alten Messungen erben. Reine Bitmischung ohne Integer-Überlauf; nur beim Einrichten.
    function hinge_signature(skeleton) result(signature)
        type(rig), intent(in) :: skeleton
        integer(int64) :: signature
        integer :: i, j, n

        signature = 0_int64
        call mix(int(size(skeleton%parent), int64))
        call mix(int(size(skeleton%clips), int64))
        do i = 1, size(skeleton%parent)
            call mix(int(skeleton%parent(i), int64))
            do j = 1, 3
                call mix(int(transfer(skeleton%translation(j, i), 0), int64))
                call mix(int(transfer(skeleton%scale(j, i), 0), int64))
            end do
            do j = 1, 4
                call mix(int(transfer(skeleton%rotation(j, i), 0), int64))
            end do
        end do
        do i = 1, size(skeleton%clips)
            call mix(int(len(skeleton%clips(i)%name), int64))
            do n = 1, len(skeleton%clips(i)%name)
                call mix(int(iachar(skeleton%clips(i)%name(n:n)), int64))
            end do
            call mix(int(transfer(skeleton%clips(i)%duration, 0), int64))
            ! Ein geteilter Ablauf aus einer Animationsquelle hat keine eigenen Kanäle; sie liegen im Vorrat
            ! (shared). Ohne sie wäre die Kennung für zwei verschiedene Bibliotheksstände gleich, und
            ! api_hinge_from_clips gäbe nach einer Änderung der Quelle alte Achsen und Anschläge zurück.
            if (associated(skeleton%clips(i)%shared)) then
                if (allocated(skeleton%clips(i)%shared%channels)) call mix_channels(skeleton%clips(i)%shared%channels)
            else if (allocated(skeleton%clips(i)%channels)) then
                call mix_channels(skeleton%clips(i)%channels)
            end if
        end do
    contains
        subroutine mix_channels(channels)
            type(channel), intent(in) :: channels(:)

            integer :: j, k, n

            do j = 1, size(channels)
                associate (stream => channels(j))
                    call mix(int(size(stream%times), int64))
                    call mix(int(size(stream%values, 1), int64))
                    call mix(int(size(stream%values, 2), int64))
                    call mix(int(stream%node, int64))
                    call mix(int(stream%path, int64))
                    call mix(merge(1_int64, 0_int64, stream%stepped))
                    do k = 1, size(stream%times)
                        call mix(int(transfer(stream%times(k), 0), int64))
                    end do
                    do k = 1, size(stream%values, 2)
                        do n = 1, size(stream%values, 1)
                            call mix(int(transfer(stream%values(n, k), 0), int64))
                        end do
                    end do
                end associate
            end do
        end subroutine mix_channels

        subroutine mix(bits)
            integer(int64), intent(in) :: bits
            signature = ieor(ishftc(signature, 7), bits)
            signature = ieor(signature, shiftr(signature, 23))
        end subroutine mix
    end function hinge_signature

    ! Achse im Raum des Knotens, Anschläge in Grad gegenüber reference (0: Ruhelage, sonst Ablaufanfang).
    ! supplied /= 0 benutzt diese Achse für die Anschläge. Ohne messbare Drehung: ok falsch, keine erfundene Achse.
    subroutine infer_hinge(skeleton, node, parent, reference, supplied, axis, low, high, ok)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: node, parent, reference
        real(c_float), intent(in) :: supplied(3)
        real(c_float), intent(out) :: axis(3), low, high
        logical, intent(out) :: ok

        real(c_float) :: pose(4, 4, size(skeleton%parent)), relative(4, 4), rest(3, 3), turn(3, 3), q(4)
        real(real64), allocatable :: rotations(:, :, :)
        real(real64) :: covariance(3, 3), vectors(3, 3), v(3), magnitude, angle, previous, unwrapped
        real(real64) :: chosen(3), lower, upper
        integer :: order(size(skeleton%clips)), i, j, track, sample, a, b, winner, ref

        ok = .false.
        axis = 0.0_c_float
        low = 0.0_c_float
        high = 0.0_c_float
        if (node < 1 .or. node > size(skeleton%parent)) return
        if (parent < 1 .or. parent > size(skeleton%parent) .or. parent == node) return
        if (size(skeleton%clips) == 0) return
        ref = 0
        if (reference >= 1 .and. reference <= size(skeleton%clips)) ref = reference
        call pose_matrices(skeleton, ref, 0.0_c_float, pose)
        relative = matmul(inverse_affine(pose(:, :, parent)), pose(:, :, node))
        rest = axes_of(relative(1:3, 1:3))
        do i = 1, size(order)
            order(i) = i
        end do
        ! Stabil nach den Ablaufnamen sortiert; mehrdeutige Namen werden anschließend abgelehnt.
        do i = 2, size(order)
            track = order(i)
            j = i - 1
            do while (j >= 1)
                if (skeleton%clips(order(j))%name <= skeleton%clips(track)%name) exit
                order(j + 1) = order(j)
                j = j - 1
            end do
            order(j + 1) = track
        end do
        ! Doppelte Namen würden die Ordnung bei umgestellten Abläufen mehrdeutig machen.
        do i = 2, size(order)
            if (skeleton%clips(order(i))%name == skeleton%clips(order(i - 1))%name) return
        end do
        allocate (rotations(4, 0:SAMPLES, size(order)))
        covariance = 0.0_real64
        do i = 1, size(order)
            track = order(i)
            do sample = 0, SAMPLES
                call pose_matrices(skeleton, track, skeleton%clips(track)%duration * real(sample, c_float) &
                                   / real(SAMPLES, c_float), pose)
                relative = matmul(inverse_affine(pose(:, :, parent)), pose(:, :, node))
                ! Die Differenz in den Achsen der Bezugslage des Kindknotens (wie axis bei limb_joint).
                turn = matmul(transpose(rest), axes_of(relative(1:3, 1:3)))
                q = matrix_quaternion(turn)
                if (q(4) < 0.0_c_float) q = -q
                rotations(:, sample, i) = real(q, real64)
                v = real(q(1:3), real64)
                magnitude = norm2(v)
                angle = 2.0_real64 * atan2(magnitude, real(q(4), real64))
                if (angle <= MIN_ROTATION) then
                    ! Auch die spätere Anschlagmessung darf diese Rundungsdrehung nicht entfalten.
                    rotations(:, sample, i) = [0.0_real64, 0.0_real64, 0.0_real64, 1.0_real64]
                    cycle
                end if
                v = v / magnitude
                do b = 1, 3
                    do a = 1, 3
                        covariance(a, b) = covariance(a, b) + angle * v(a) * v(b)
                    end do
                end do
            end do
        end do
        ! Jeder Beitrag liegt bereits über der Winkelschwelle; eine leere Kovarianz hat keine Hauptachse.
        if (sum(abs(covariance)) == 0.0_real64) return
        if (norm2(supplied) > 1.0e-6_c_float) then
            chosen = real(supplied, real64) / norm2(real(supplied, real64))
        else
            call principal_axes(covariance, vectors)
            winner = 1
            do i = 2, 3
                if (covariance(i, i) > covariance(winner, winner)) winner = i
            end do
            chosen = vectors(:, winner)
            winner = maxloc(abs(chosen), dim=1)
            if (chosen(winner) < 0.0_real64) chosen = -chosen
        end if
        lower = 0.0_real64
        upper = 0.0_real64
        do i = 1, size(order)
            previous = 0.0_real64
            unwrapped = 0.0_real64
            do sample = 0, SAMPLES
                v = rotations(1:3, sample, i)
                magnitude = dot_product(v, chosen)
                if (abs(magnitude) + abs(rotations(4, sample, i)) < 1.0e-10_real64) cycle
                angle = 2.0_real64 * atan2(magnitude, rotations(4, sample, i))
                if (sample == 0) then
                    unwrapped = angle
                else
                    unwrapped = unwrapped + modulo(angle - previous + PI, 2.0_real64 * PI) - PI
                end if
                previous = angle
                lower = min(lower, unwrapped)
                upper = max(upper, unwrapped)
            end do
        end do
        axis = real(chosen, c_float)
        low = real(lower * 180.0_real64 / PI, c_float)
        high = real(upper * 180.0_real64 / PI, c_float)
        ok = .true.
    end subroutine infer_hinge

    pure function axes_of(matrix) result(axes)
        real(c_float), intent(in) :: matrix(3, 3)
        real(c_float) :: axes(3, 3)
        integer :: i

        do i = 1, 3
            axes(:, i) = matrix(:, i) / max(norm2(matrix(:, i)), 1.0e-12_c_float)
        end do
    end function axes_of

    ! Symmetrische 3×3-Matrix diagonalisiert, Eigenvektoren als Spalten; gleiche Folge auf jedem Thread.
    pure subroutine principal_axes(matrix, vectors)
        real(real64), intent(inout) :: matrix(3, 3)
        real(real64), intent(out) :: vectors(3, 3)
        real(real64) :: rotation(3, 3), angle, cosine, sine
        integer :: sweep, a, b, k

        vectors = 0.0_real64
        do k = 1, 3
            vectors(k, k) = 1.0_real64
        end do
        do sweep = 1, 24
            do a = 1, 2
                do b = a + 1, 3
                    if (abs(matrix(a, b)) < 1.0e-14_real64) cycle
                    angle = 0.5_real64 * atan2(2.0_real64 * matrix(a, b), matrix(b, b) - matrix(a, a))
                    cosine = cos(angle)
                    sine = sin(angle)
                    rotation = 0.0_real64
                    do k = 1, 3
                        rotation(k, k) = 1.0_real64
                    end do
                    rotation(a, a) = cosine
                    rotation(b, b) = cosine
                    rotation(a, b) = sine
                    rotation(b, a) = -sine
                    matrix = matmul(transpose(rotation), matmul(matrix, rotation))
                    vectors = matmul(vectors, rotation)
                end do
            end do
        end do
    end subroutine principal_axes
end module clip_hinges
