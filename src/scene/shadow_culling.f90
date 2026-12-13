! Engere Schattenlisten ohne Verdeckung: nur Werfer behalten, die einen sichtbaren Empfänger erreichen können.
! Die Ebenen enthalten einen Oberbereich aller Empfängerstrahlen; Nullspalten schränken nichts ein.
module shadow_culling
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: parallel, only: chunk_count, chunk_range
    implicit none
    private
    public :: sun_receiver_planes, spot_receiver_planes, shadow_receivers, shadow_receiver_ranges

    ! Vorbehalt für einfach genaue Kamera-/Modell-/Schattenrechnungen der GPU; wächst mit Weltkoordinaten und Tiefe.
    real(real64), parameter :: ROUNDING = 128.0_real64 * real(epsilon(1.0_c_float), real64)
    real(real64), parameter :: ANGLE_GUARD = 1.0e-5_real64

contains

    ! Kürzt nur die Ränder jeder Modellliste. Der gemeinsame Exemplarbuffer bleibt vollständig und bytegleich;
    ! seine Reservierung hängt weder vom Listentest noch von einer aktiven Nebenansicht ab. Zwischen dem ersten
    ! und letzten verbliebenen Exemplar werden auch ausgeschlossene Einträge konservativ weitergezeichnet.
    pure subroutine shadow_receiver_ranges(keep, first, counts)
        logical, intent(in) :: keep(:)
        integer, intent(inout) :: first(:), counts(:)
        integer :: m, i, begin, retained_first, retained_last

        do m = 1, size(first)
            begin = first(m)
            retained_first = 0
            retained_last = 0
            do i = begin + 1, begin + counts(m)
                if (.not. keep(i)) cycle
                if (retained_first == 0) retained_first = i
                retained_last = i
            end do
            counts(m) = 0
            if (retained_first == 0) cycle
            first(m) = retained_first - 1
            counts(m) = retained_last - retained_first + 1
        end do
    end subroutine shadow_receiver_ranges

    ! Jede Eckrichtung ray und die Sonne spannen eine mögliche Keilebene auf. Sie gilt nur, wenn alle anderen
    ! Eckrichtungen eindeutig auf derselben Seite liegen. Bei Sonne im/gegen den Kegel gibt es keine Ebene.
    pure subroutine sun_receiver_planes(rays, toward, eye, planes)
        real(c_float), intent(in) :: rays(3, 4), toward(3), eye(3)
        real(real64), intent(out) :: planes(4, 4)
        real(real64) :: normal(3), light(3), ray(3), sides(4), length
        integer :: i, k

        planes = 0.0_real64
        light = real(toward, real64)
        if (.not. all(ieee_is_finite(light))) return
        if (norm2(light) < ANGLE_GUARD) return
        light = light / norm2(light)
        do i = 1, 4
            ray = real(rays(:, i), real64)
            normal = [light(2) * ray(3) - light(3) * ray(2), light(3) * ray(1) - light(1) * ray(3), &
                      light(1) * ray(2) - light(2) * ray(1)]
            length = norm2(normal)
            if (.not. ieee_is_finite(length)) return
            if (length < ANGLE_GUARD * max(1.0_real64, norm2(ray))) cycle
            normal = normal / length
            do k = 1, 4
                sides(k) = dot_product(normal, real(rays(:, k), real64))
            end do
            ! Die eigene Eckrichtung liegt definitionsgemäß auf der Ebene. Alle übrigen müssen klar innen sein;
            ! streifende, gegenüberliegende und entartete Fälle bekommen keine Ebene (Nullspalte).
            sides(i) = huge(1.0_real64)
            if (all(sides > ANGLE_GUARD)) then
                planes(1:3, i) = normal
            else
                sides(i) = -huge(1.0_real64)
                if (all(sides < -ANGLE_GUARD)) planes(1:3, i) = -normal
            end if
            planes(4, i) = -dot_product(planes(1:3, i), real(eye, real64))
        end do
    end subroutine sun_receiver_planes

    ! Jeder Schattenwerfer eines Strahlers liegt zwischen Licht und Empfänger. Eine seitliche Kameraebene,
    ! auf deren Innenseite auch das Licht liegt, enthält daher alle möglichen Werfer. Nah/fern werden nicht
    ! benutzt: Dunst liest schon vor der Nah-Ebene, und die Schattenprojektion prüft ihre eigene Tiefe.
    pure subroutine spot_receiver_planes(camera_planes, light, planes)
        real(c_float), intent(in) :: camera_planes(4, 6), light(3)
        real(real64), intent(out) :: planes(4, 4)
        real(real64) :: candidate(4), distance, guard, length
        integer :: i

        planes = 0.0_real64
        do i = 1, 4
            candidate = real(camera_planes(:, i), real64)
            length = norm2(candidate(1:3))
            if (.not. ieee_is_finite(length)) cycle
            if (length < ANGLE_GUARD) cycle
            candidate = candidate / length
            distance = dot_product(candidate(1:3), real(light, real64)) + candidate(4)
            guard = ROUNDING * (1.0_real64 + sum(abs(real(light, real64))) + abs(candidate(4)))
            if (distance > guard) planes(:, i) = candidate
        end do
    end subroutine spot_receiver_planes

    ! Über die ganze Ansicht verteilen, nicht je Modell: Große Szenen haben viele Modelle mit nur einem Exemplar.
    ! Es gilt die Schwelle von parallel.
    subroutine shadow_receivers(entries, models, matrices, centers, bounds, safe, spared, planes, margin, span, keep)
        integer(c_int32_t), contiguous, intent(in) :: entries(:)
        integer, contiguous, intent(in) :: models(:)
        real(c_float), contiguous, intent(in) :: matrices(:, :, :)
        real(c_float), intent(in) :: centers(:, :), bounds(:)
        logical, intent(in) :: safe(:), spared(:)
        real(real64), intent(in) :: planes(4, 4), margin, span
        logical, contiguous, intent(out) :: keep(:)
        integer :: chunks, chunk, first, last

        chunks = chunk_count(size(entries))
        !$omp parallel do schedule(static) private(first, last) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(size(entries), chunks, chunk, first, last)
            call receivers_kernel(entries(first:last), models(first:last), matrices, centers, bounds, safe, spared, &
                                  planes, margin, span, keep(first:last))
        end do
    end subroutine shadow_receivers

    pure subroutine receivers_kernel(entries, models, matrices, centers, bounds, safe, spared, planes, margin, span, keep)
        integer(c_int32_t), contiguous, intent(in) :: entries(:)
        integer, contiguous, intent(in) :: models(:)
        real(c_float), contiguous, intent(in) :: matrices(:, :, :)
        real(c_float), intent(in) :: centers(:, :), bounds(:)
        logical, intent(in) :: safe(:), spared(:)
        real(real64), intent(in) :: planes(4, 4), margin, span
        logical, contiguous, intent(out) :: keep(:)
        real(real64) :: transform(3, 3), center(3), magnitude(3), reach, plane_reach, guard, distance
        integer :: i, e, m, p

        do concurrent (i = 1:size(entries)) local(e, m, p, transform, center, magnitude, reach, plane_reach, guard, distance)
            keep(i) = .true.
            e = int(entries(i)) + 1
            m = models(i)
            if (.not. safe(m) .or. spared(e)) cycle
            transform = real(matrices(1:3, 1:3, e), real64)
            center = matmul(transform, real(centers(:, m), real64)) + real(matrices(1:3, 4, e), real64)
            ! Für den Rundungsvorbehalt begrenzt die Frobeniusnorm auch Scherung sicher.
            reach = real(bounds(m), real64) * sqrt(sum(transform**2))
            magnitude = matmul(abs(transform), abs(real(centers(:, m), real64))) + abs(real(matrices(1:3, 4, e), real64))
            if (.not. all(ieee_is_finite(center)) .or. .not. ieee_is_finite(reach)) cycle
            do p = 1, 4
                guard = ROUNDING * (1.0_real64 + sum(magnitude) + reach + abs(planes(4, p)) + abs(span))
                ! Stützweite der transformierten Modellkugel in Richtung dieser Ebene: R*|A^T*n|.
                ! Gilt auch bei Scherung und Spiegelung, ohne die Kugel pauschal um sqrt(3) aufzublähen.
                plane_reach = real(bounds(m), real64) * norm2(matmul(transpose(transform), planes(1:3, p)))
                distance = dot_product(planes(1:3, p), center) + planes(4, p)
                if (distance < -(plane_reach + margin + guard)) keep(i) = .false.
            end do
        end do
    end subroutine receivers_kernel

end module shadow_culling
