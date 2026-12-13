! Sichtbarkeitsprüfung und Gruppierung für das Zeichnen vieler Entities.
! Aus der Kameramatrix entstehen sechs Ebenen des Sichtkegels; eine Kugel ist sichtbar, wenn sie hinter keiner
! davon ganz verschwindet. Die sichtbaren Entities werden danach nach Modell geordnet, damit jedes Modell mit
! einem Aufruf für alle seine Exemplare gezeichnet werden kann.
module culling
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    implicit none
    private

    public :: frustum_planes, cull_spheres, group_by_model, sort_far_to_near

contains

    ! Die sechs Ebenen des Sichtkegels zu einer Matrix aus Projektion mal Blick (Tiefe von 0 bis 1): links, rechts,
    ! unten, oben, nah, fern. Jede Ebene ist (a, b, c, d) mit Normale der Länge 1 nach innen; ein Punkt p liegt
    ! auf der Innenseite, wenn a*x + b*y + c*z + d >= 0.
    pure function frustum_planes(view_projection) result(planes)
        real(c_float), intent(in) :: view_projection(4, 4)
        real(c_float) :: planes(4, 6)

        integer :: i

        planes(:, 1) = view_projection(4, :) + view_projection(1, :)
        planes(:, 2) = view_projection(4, :) - view_projection(1, :)
        planes(:, 3) = view_projection(4, :) + view_projection(2, :)
        planes(:, 4) = view_projection(4, :) - view_projection(2, :)
        planes(:, 5) = view_projection(3, :)
        planes(:, 6) = view_projection(4, :) - view_projection(3, :)
        do i = 1, 6
            planes(:, i) = planes(:, i) / norm2(planes(1:3, i))
        end do
    end function frustum_planes

    ! visible(i) wird wahr, wenn candidate(i) gilt und die Kugel um (px, py, pz)(i) mit Radius radius(i) den
    ! Sichtkegel berührt.
    pure subroutine cull_spheres(px, py, pz, radius, candidate, planes, visible)
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), radius(:)
        logical, contiguous, intent(in) :: candidate(:)
        real(c_float), intent(in) :: planes(4, 6)
        logical, contiguous, intent(out) :: visible(:)

        integer :: i

        do concurrent (i = 1:size(px))
            visible(i) = candidate(i) &
                .and. planes(1, 1) * px(i) + planes(2, 1) * py(i) + planes(3, 1) * pz(i) + planes(4, 1) >= -radius(i) &
                .and. planes(1, 2) * px(i) + planes(2, 2) * py(i) + planes(3, 2) * pz(i) + planes(4, 2) >= -radius(i) &
                .and. planes(1, 3) * px(i) + planes(2, 3) * py(i) + planes(3, 3) * pz(i) + planes(4, 3) >= -radius(i) &
                .and. planes(1, 4) * px(i) + planes(2, 4) * py(i) + planes(3, 4) * pz(i) + planes(4, 4) >= -radius(i) &
                .and. planes(1, 5) * px(i) + planes(2, 5) * py(i) + planes(3, 5) * pz(i) + planes(4, 5) >= -radius(i) &
                .and. planes(1, 6) * px(i) + planes(2, 6) * py(i) + planes(3, 6) * pz(i) + planes(4, 6) >= -radius(i)
        end do
    end subroutine cull_spheres

    ! Ordnet die sichtbaren Entities nach Modell. order bekommt ihre Nummern (ab 0), Modell für Modell hintereinander;
    ! first(m) ist die Stelle (ab 0) des ersten Exemplars von Modell m in order, count(m) ihre Zahl.
    ! total ist die Zahl aller sichtbaren Entities. Modelle sind ab 1 nummeriert, höchstens size(first).
    pure subroutine group_by_model(model, visible, order, first, count, total)
        integer, contiguous, intent(in) :: model(:)
        logical, contiguous, intent(in) :: visible(:)
        integer(c_int32_t), intent(inout) :: order(:)
        integer, intent(out) :: first(:), count(:), total

        integer :: next(size(first)), i, m

        count = 0
        do i = 1, size(model)
            if (visible(i)) count(model(i)) = count(model(i)) + 1
        end do

        total = 0
        do m = 1, size(first)
            first(m) = total
            total = total + count(m)
        end do

        next = first
        do i = 1, size(model)
            if (.not. visible(i)) cycle
            next(model(i)) = next(model(i)) + 1
            order(next(model(i))) = int(i - 1, c_int32_t)
        end do
    end subroutine group_by_model

    ! Sortiert die Entity-Nummern in order (ab 0) so, dass die von eye am weitesten entfernte zuerst kommt.
    ! Für durchsichtige Modelle, die von hinten nach vorn gezeichnet werden müssen.
    pure subroutine sort_far_to_near(order, px, py, pz, eye)
        integer(c_int32_t), intent(inout) :: order(:)
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:)
        real(c_float), intent(in) :: eye(3)

        real(c_float) :: distance(size(order))
        integer :: i

        do i = 1, size(order)
            distance(i) = (px(order(i) + 1) - eye(1))**2 + (py(order(i) + 1) - eye(2))**2 + (pz(order(i) + 1) - eye(3))**2
        end do
        call sort_descending(distance, order)
    end subroutine sort_far_to_near

    ! Quicksort nach key absteigend; companion wird mitsortiert.
    pure recursive subroutine sort_descending(key, companion)
        real(c_float), intent(inout) :: key(:)
        integer(c_int32_t), intent(inout) :: companion(:)

        real(c_float) :: pivot, key_swap
        integer(c_int32_t) :: companion_swap
        integer :: low, high

        if (size(key) < 2) return
        pivot = key((size(key) + 1) / 2)
        low = 1
        high = size(key)
        do while (low <= high)
            do while (key(low) > pivot)
                low = low + 1
            end do
            do while (key(high) < pivot)
                high = high - 1
            end do
            if (low <= high) then
                key_swap = key(low)
                key(low) = key(high)
                key(high) = key_swap
                companion_swap = companion(low)
                companion(low) = companion(high)
                companion(high) = companion_swap
                low = low + 1
                high = high - 1
            end if
        end do
        call sort_descending(key(:high), companion(:high))
        call sort_descending(key(low:), companion(low:))
    end subroutine sort_descending

end module culling
