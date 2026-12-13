! Area: render
! Kanonische Sichtliste im LOD-Band: Haupt- und Zweiteinträge kreuzen Threadgrenzen.
program views_visibility_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use :: entities, only: entity_store, find_visible_view
    use :: parallel, only: set_thread_count
    implicit none
    integer, parameter :: N = 16384
    type(entity_store) :: store
    real(c_float), allocatable :: matrices(:, :, :), held(:, :, :)
    integer(c_int32_t), allocatable :: order(:), expected(:)
    real(c_float) :: planes(4, 6), bounds(2), centers(3, 2), distances(2), draw_distance(2)
    integer :: far(2), first(2), count(2), seen(N), also(N), next(2), total, missed, id, i, threads

    call store%init(N)
    allocate(matrices(4, 4, N), held(4, 4, N), order(2 * N), expected(2 * N))
    do i = 1, N
        id = store%spawn(1 + mod(i + 1, 2))
        call store%set_transform(id, [0.0_c_float, 0.0_c_float, -9.0_c_float], &
            [0.0_c_float, 0.0_c_float, 0.0_c_float], [1.0_c_float, 1.0_c_float, 1.0_c_float])
    end do
    planes = 0.0_c_float
    planes(4, :) = 100.0_c_float
    bounds = 1.0_c_float
    centers = 0.0_c_float
    far = [2, 0]
    distances = [10.0_c_float, 0.0_c_float]
    draw_distance = 0.0_c_float
    do threads = 1, 4, 3
        call set_thread_count(threads)
        call store%compute_matrices(matrices, 1.0_c_float)
        call find_visible_view(store, planes, bounds, centers, matrices, order, first, count, total, &
            [0.0_c_float, 0.0_c_float, 0.0_c_float], far, distances, draw_distance, 0.2_c_float, seen, also, next, missed)
        call require(total == N + N / 2 .and. missed == 0, 'alle Einträge im Band')
        call require(all(first == [0, N / 2]) .and. all(count == [N / 2, N]), 'gezählte Bereiche')
        do i = 1, N / 2
            call require(order(i) == 2 * (i - 1), 'feine Stufe nach Entity-Platz')
            call require(order(N / 2 + i) == 2 * i - 1, 'erste grobe Stufe')
            call require(order(N + i) == 2 * (i - 1), 'zweite grobe Stufe hinter allen ersten')
        end do
        if (threads == 1) then
            expected(:total) = order(:total)
            held = matrices
        else
            call require(all(expected(:total) == order(:total)), '1 gegen 4 Threads: Liste bitgleich')
            call require(all(transfer(held, [0_c_int32_t], 16 * N) == &
                             transfer(matrices, [0_c_int32_t], 16 * N)), 'Matrizen bitgleich')
        end if
    end do
    call find_visible_view(store, planes, bounds, centers, matrices, order(:9), first, count, total, &
        [0.0_c_float, 0.0_c_float, 0.0_c_float], far, distances, draw_distance, 0.2_c_float, seen, also, next, missed)
    call require(total == 9 .and. missed == N + N / 2 - 9, 'kleine Liste zählt Fehlbestand genau')
    call require(all(count == [9, 0]), 'gekürzte Bereiche bleiben innerhalb der Liste')
    ! POV-Modelle gehören nur ins Spielbild: Die Nebenansicht lässt Platz 1 mit Kennzeichen aus.
    call store%set_view_model(0, .true.)
    call find_visible_view(store, planes, bounds, centers, matrices, order, first, count, total, &
        [0.0_c_float, 0.0_c_float, 0.0_c_float], far, distances, draw_distance, 0.2_c_float, seen, also, next, missed)
    call require(total == N + N / 2 - 2 .and. all(order(:total) /= 0), 'POV-Modell fehlt in der Nebenansicht')
    call store%set_view_model(0, .false.)
    call find_visible_view(store, planes, bounds, centers, matrices, order, first, count, total, &
        [0.0_c_float, 0.0_c_float, 0.0_c_float], far, distances, draw_distance, 0.2_c_float, seen, also, next, missed)
    call require(total == N + N / 2 .and. order(1) == 0, 'zurückgenommen wieder in der Nebenansicht')
    print '(a)', 'views_visibility_check: alle Prüfungen bestanden'
contains
    subroutine require(ok, label)
        logical, intent(in) :: ok
        character(len=*), intent(in) :: label
        if (ok) return
        print '(2a)', 'FEHLER: ', label
        error stop 1
    end subroutine require
end program views_visibility_check
