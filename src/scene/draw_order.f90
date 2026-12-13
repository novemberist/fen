! Reihenfolge des Durchsichtigen über Zeichenaufträge hinweg. Ein Auftrag zeichnet einen Materialteil eines Modells
! für alle seine Exemplare in einem Aufruf; liegen Exemplare verschiedener Aufträge hintereinander verschränkt,
! stimmt die Reihenfolge von hinten nach vorn nur, wenn die Aufträge geteilt werden. arrange ordnet dazu einzelne
! Stücke (ein Exemplar eines Auftrags) nach ihrer Entfernung und fasst, was dabei vom selben Auftrag
! aufeinanderfolgt, wieder zu einem Aufruf zusammen (einem Lauf). Rechenkern ohne Grafik.
module draw_order
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: arrange, sort_stable

contains

    ! Ordnet n Stücke von hinten nach vorn. distance(i) ist die Entfernung des Stücks i (oder ihr Quadrat), group(i)
    ! die Nummer seines Auftrags (ab 1, höchstens groups). Danach nennt sequence die Stücke in der Reihenfolge, in
    ! der sie zu zeichnen sind, und die Läufe teilen sie in Aufrufe: Der Lauf r zeichnet für den Auftrag
    ! run_group(r) die Stücke sequence(run_first(r):run_first(r) + run_count(r) - 1).
    ! Bei gleicher Entfernung gilt die kleinere Nummer des Stücks zuerst: Die Reihenfolge ist fest.
    ! Höchstens limit Läufe (und so viele, wie run_first fasst): Reicht das nicht, bleiben die nächsten Stücke
    ! genau geordnet, und die fernsten davor werden je Auftrag zusammengefasst, in der Folge der Aufträge und in
    ! jedem von hinten nach vorn (wie ohne Teilen). Fehler der Reihenfolge entstehen so nur unter dem Fernsten,
    ! wo sie am kleinsten im Bild sind. Für den fernen Rest bleibt dabei je Auftrag ein Lauf vorbehalten; mit
    ! limit >= groups fehlt deshalb nie ein Stück. Mit weniger entfallen die Aufträge mit den höchsten Nummern,
    ! und dropped nennt die Zahl der Stücke, die fehlen.
    ! scratch braucht n Plätze.
    pure subroutine arrange(distance, group, groups, limit, sequence, scratch, run_first, run_count, run_group, runs, dropped)
        real(c_float), intent(in) :: distance(:)
        integer, intent(in) :: group(:), groups, limit
        integer, intent(out) :: sequence(:), run_first(:), run_count(:), run_group(:), runs, dropped
        integer, intent(inout) :: scratch(:)

        integer :: n, i, budget, cut, near_runs, most, place(groups), g, next

        n = size(distance)
        runs = 0
        dropped = 0
        most = min(limit, size(run_first))
        if (n == 0) return
        do i = 1, n
            sequence(i) = i
        end do
        call sort_stable(sequence(:n), scratch, distance, descending=.true.)
        ! Von vorn (dem Nächsten) her zählen, wie viele Stücke genau geordnet bleiben können: Dem fernen Rest
        ! bleibt je Auftrag ein Lauf vorbehalten.
        near_runs = 1
        do i = n - 1, 1, -1
            if (group(sequence(i)) /= group(sequence(i + 1))) near_runs = near_runs + 1
        end do
        cut = 1
        if (near_runs > most) then
            budget = max(most - groups, 0)
            cut = n + 1
            near_runs = 0
            do i = n, 1, -1
                if (i == n) then
                    if (budget < 1) exit
                    near_runs = 1
                else if (group(sequence(i)) /= group(sequence(i + 1))) then
                    if (near_runs == budget) exit
                    near_runs = near_runs + 1
                end if
                cut = i
            end do
            ! Der ferne Rest je Auftrag, durch Abzählen: Innerhalb eines Auftrags bleibt die Ordnung nach Entfernung.
            place = 0
            do i = 1, cut - 1
                place(group(sequence(i))) = place(group(sequence(i))) + 1
            end do
            next = 1
            do g = 1, groups
                i = place(g)
                place(g) = next
                next = next + i
            end do
            do i = 1, cut - 1
                g = group(sequence(i))
                scratch(place(g)) = sequence(i)
                place(g) = place(g) + 1
            end do
            sequence(:cut - 1) = scratch(:cut - 1)
        end if
        do i = 1, n
            if (runs > 0) then
                if (run_group(runs) == group(sequence(i))) then
                    run_count(runs) = run_count(runs) + 1
                    cycle
                end if
            end if
            if (runs == most) then
                dropped = n - i + 1
                return
            end if
            runs = runs + 1
            run_first(runs) = i
            run_count(runs) = 1
            run_group(runs) = group(sequence(i))
        end do
    end subroutine arrange

    ! Ordnet die Nummern in items so, dass key(items(i)) aufsteigt (mit descending: fällt); bei gleichem key bleibt
    ! die Folge, in der sie standen (Mischsortieren von unten nach oben). scratch braucht so viele Plätze wie items.
    pure subroutine sort_stable(items, scratch, key, descending)
        integer, intent(inout) :: items(:), scratch(:)
        real(c_float), intent(in) :: key(:)
        logical, intent(in) :: descending

        integer :: n, width, low, middle, high, a, b, k
        logical :: in_items
        real(c_float) :: sign_of

        ! Fallend ist steigend nach dem Gegenwert.
        sign_of = merge(-1.0_c_float, 1.0_c_float, descending)

        n = size(items)
        width = 1
        in_items = .true.
        do while (width < n)
            do low = 1, n, 2 * width
                middle = min(low + width, n + 1)
                high = min(low + 2 * width, n + 1)
                a = low
                b = middle
                if (in_items) then
                    do k = low, high - 1
                        if (a < middle .and. b < high) then
                            ! Bei Gleichstand der linke: So bleibt die Folge.
                            if (sign_of * key(items(b)) < sign_of * key(items(a))) then
                                scratch(k) = items(b)
                                b = b + 1
                            else
                                scratch(k) = items(a)
                                a = a + 1
                            end if
                        else if (a < middle) then
                            scratch(k) = items(a)
                            a = a + 1
                        else
                            scratch(k) = items(b)
                            b = b + 1
                        end if
                    end do
                else
                    do k = low, high - 1
                        if (a < middle .and. b < high) then
                            if (sign_of * key(scratch(b)) < sign_of * key(scratch(a))) then
                                items(k) = scratch(b)
                                b = b + 1
                            else
                                items(k) = scratch(a)
                                a = a + 1
                            end if
                        else if (a < middle) then
                            items(k) = scratch(a)
                            a = a + 1
                        else
                            items(k) = scratch(b)
                            b = b + 1
                        end if
                    end do
                end if
            end do
            in_items = .not. in_items
            width = 2 * width
        end do
        if (.not. in_items) items(:n) = scratch(:n)
    end subroutine sort_stable

end module draw_order
