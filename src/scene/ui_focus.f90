! Fokusmechanik ohne SDL/Grafik. Richtungsformel aus gui_runtime.focus-toward.
module ui_focus
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements, only: element_store
    use :: ui_focus_data
    use :: ui_pointer_data
    use :: ui_pointer, only: pointer_prepare, emit
    use :: ui_layout, only: layout_transform, set_layout_scroll
    implicit none
    private
    public :: focus_prepare, focus_set, focus_tab, focus_toward, focus_cycle_scope, focus_push, focus_pop
    public :: focus_step, focus_boundary, focus_key, focus_eligible
    public :: focus_release
contains
    pure logical function descendant(tree, s, ancestor)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s, ancestor
        descendant = .false.
        if (s == 0 .or. ancestor == 0) return
        descendant = tree%position(s) >= tree%position(ancestor) .and. &
                     tree%position(s) <= tree%subtree_end(ancestor)
    end function

    integer function focus_boundary(tree) result(s)
        type(element_store), intent(in) :: tree
        s = 0
        if (tree%focus%stack_count > 0) s = tree%resolve(tree%focus%stack(tree%focus%stack_count))
    end function

    logical function focus_eligible(tree, s) result(ok)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s
        integer :: boundary
        ok = .false.
        if (s == 0) return
        if (.not. tree%alive(s)) return
        if (.not. tree%pointer%available(s)) return
        if (iand(tree%focus%flags(s), UI_FOCUSABLE) == 0) return
        boundary = focus_boundary(tree)
        if (boundary /= 0) then
            if (.not. descendant(tree, s, boundary)) return
        end if
        ok = .true.
    end function

    integer function first_candidate(tree, scope, exact) result(s)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: scope
        logical, intent(in) :: exact
        integer :: i, candidate
        s = 0
        do i = 1, tree%count
            candidate = tree%order(i)
            if (.not. focus_eligible(tree, candidate)) cycle
            if (scope /= 0) then
                if (exact) then
                    if (tree%focus%scope(candidate) /= scope) cycle
                else
                    if (.not. descendant(tree, candidate, scope)) cycle
                end if
            end if
            s = candidate
            return
        end do
    end function

    subroutine focus_key(tree, kind, target, key, mods)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: kind, target, key, mods
        integer :: before
        before = tree%pointer%event_count
        call emit(tree, kind, target, -1, 0, [0.0_c_float, 0.0_c_float], &
                  [0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float])
        if (tree%pointer%event_count == before) return
        tree%pointer%events(before + 1)%key = key
        tree%pointer%events(before + 1)%mods = mods
    end subroutine

    subroutine mark_focus(tree)
        type(element_store), intent(inout) :: tree
        integer :: i, s
        do i = 1, tree%count
            s = tree%order(i)
            tree%pointer%state(s) = iand(tree%pointer%state(s), &
                                         not(UI_FOCUSED + UI_FOCUS_WITHIN + UI_FOCUS_VISIBLE))
        end do
        s = tree%resolve(tree%focus%current)
        if (s == 0) return
        tree%pointer%state(s) = ior(tree%pointer%state(s), UI_FOCUSED)
        if (tree%focus%visible(s)) tree%pointer%state(s) = ior(tree%pointer%state(s), UI_FOCUS_VISIBLE)
        do while (s /= 0)
            tree%pointer%state(s) = ior(tree%pointer%state(s), UI_FOCUS_WITHIN)
            s = tree%parent(s)
        end do
    end subroutine

    ! Von innen nach außen ins Bild rollen; keine Layoutvormerkung und kein Neuschreiben von Exemplaren.
    subroutine reveal(tree, s)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        integer :: p, axis
        real(c_float) :: offset(2), clip(4), box(4), parent_box(4), scroll(2)
        p = tree%layout%scroll_parent(s)
        do while (p /= 0)
            call layout_transform(tree, tree%layout%scroll_parent(s), offset, clip)
            box(1:2) = tree%rect(1:2, s) + offset
            box(3:4) = box(1:2) + tree%rect(3:4, s)
            call layout_transform(tree, tree%layout%scroll_parent(p), offset, clip)
            parent_box(1:2) = tree%rect(1:2, p) + offset
            parent_box(3:4) = parent_box(1:2) + tree%rect(3:4, p)
            scroll = tree%layout%scroll(:, p)
            do axis = 1, 2
                if (box(axis) < parent_box(axis)) then
                    scroll(axis) = scroll(axis) + box(axis) - parent_box(axis)
                else if (box(axis + 2) > parent_box(axis + 2)) then
                    scroll(axis) = scroll(axis) + box(axis + 2) - parent_box(axis + 2)
                end if
            end do
            call set_layout_scroll(tree, p, scroll(1), scroll(2))
            p = tree%layout%scroll_parent(p)
        end do
    end subroutine

    ! Aufrufer führt prepare nach Struktur-/Eigenschaftsänderungen aus. -1 nimmt den Fokus ausdrücklich weg.
    ! visible .false. heißt: Der Fokus kam aus einem Mausdruck und zeichnet keinen Fokusrahmen (:focus-visible).
    logical function focus_set(tree, handle, visible) result(ok)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: handle
        logical, intent(in), optional :: visible
        integer :: s, scope, old
        logical :: want_visible
        ok = .false.
        want_visible = .true.
        if (present(visible)) want_visible = visible
        s = tree%resolve(handle)
        tree%focus%scope_only = .false.
        if (handle /= -1) then
            if (.not. focus_eligible(tree, s)) return
        end if
        old = tree%focus%current
        tree%focus%current = handle
        if (s /= 0) then
            tree%focus%visible(s) = want_visible
            scope = tree%focus%scope(s)
            tree%focus%active = tree%handle_of(scope)
            tree%focus%remembered(scope) = handle
            call reveal(tree, s)
        end if
        if (old /= handle) then
            call focus_key(tree, UI_BLUR_EVENT, old, 0, 0)
            call focus_key(tree, UI_FOCUS_EVENT, handle, 0, 0)
        end if
        call mark_focus(tree)
        call tree%note_focus_change()
        ok = .true.
    end function

    logical function focus_push(tree, handle, automatic) result(ok)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: handle
        logical, intent(in) :: automatic
        integer :: s, n, boundary, i, candidate
        logical :: changed
        ok = .false.
        s = tree%resolve(handle)
        if (s == 0) return
        if (.not. tree%pointer%available(s)) return
        if (tree%focus%scope(s) /= s) return
        n = tree%focus%stack_count
        do i = 1, n
            if (tree%focus%stack(i) == handle) return
        end do
        boundary = focus_boundary(tree)
        if (.not. automatic .and. boundary /= 0) then
            if (.not. descendant(tree, s, boundary)) return
        end if
        if (n == tree%capacity) return
        n = n + 1
        tree%focus%stack_count = n
        tree%focus%stack(n) = handle
        tree%focus%saved_focus(n) = tree%focus%current
        tree%focus%saved_scope(n) = tree%focus%active
        tree%focus%automatic(n) = automatic
        tree%focus%active = handle
        call tree%note_focus_change()
        candidate = tree%resolve(tree%focus%remembered(s))
        if (.not. focus_eligible(tree, candidate)) candidate = first_candidate(tree, s, .false.)
        changed = focus_set(tree, tree%handle_of(candidate))
        ok = .true.
    end function

    subroutine focus_pop(tree)
        type(element_store), intent(inout) :: tree
        integer :: n, candidate, scope
        logical :: changed
        n = tree%focus%stack_count
        if (n == 0) return
        tree%focus%stack_count = n - 1
        tree%focus%active = tree%focus%saved_scope(n)
        call tree%note_focus_change()
        ! Ein Rückkehrziel, das entfernt, verborgen oder kein Fokusbereich mehr ist, wird nie gewählt: Dann gilt das
        ! erste zulässige Ziel dieses Bereichs, ohne brauchbaren Bereich das erste insgesamt (statt fokuslos).
        scope = tree%resolve(tree%focus%active)
        if (scope /= 0) then
            if (.not. tree%pointer%available(scope)) scope = 0
        end if
        if (scope /= 0) then
            if (tree%focus%scope(scope) /= scope) scope = 0
        end if
        candidate = tree%resolve(tree%focus%saved_focus(n))
        if (.not. focus_eligible(tree, candidate)) then
            candidate = 0
            if (scope /= 0) then
                candidate = first_candidate(tree, scope, .true.)
            else if (tree%focus%saved_focus(n) >= 0) then
                candidate = first_candidate(tree, 0, .false.)
            end if
        end if
        changed = focus_set(tree, tree%handle_of(candidate))
    end subroutine

    ! Nimmt einen ungültigen Eintrag aus der Mitte des Stapels, ohne die gültigen darüber zu entfernen. Den Fokus
    ! rührt das nicht an: Er liegt in einem der gültigen Bereiche (oder wird am Ende von focus_prepare neu gewählt).
    ! Ein Eintrag darüber, dessen Rückkehrziel in den gefallenen Bereich zeigt, erbt dessen Rückkehrziel: Schließt der
    ! Dialog, kehrt der Fokus zum Auslöser des Menüs zurück statt zum ersten Element. Der gemerkte Bereich eines
    ! Dialogs aus einem Suchmenü liegt im Panel unter der modalen Region, nicht in der Region selbst; deshalb zählt
    ! jeder Bereich innerhalb des gefallenen (descendant), nicht nur die gleiche Kennung. Ein Rückkehrziel, das
    ! inzwischen entfernt oder verborgen ist, kann nie mehr gewählt werden und wird ebenso ersetzt.
    subroutine focus_drop(tree, i)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: i

        integer :: j, n, fallen, scope
        logical :: lost

        n = tree%focus%stack_count
        if (i < 1 .or. i > n) return
        fallen = tree%resolve(tree%focus%stack(i))
        do j = i + 1, n
            lost = tree%focus%saved_scope(j) == tree%focus%stack(i)
            scope = tree%resolve(tree%focus%saved_scope(j))
            if (.not. lost) then
                if (scope == 0) then
                    lost = .true.
                else if (.not. tree%pointer%available(scope)) then
                    lost = .true.
                else if (tree%focus%scope(scope) /= scope) then
                    lost = .true.
                else if (fallen /= 0) then
                    lost = descendant(tree, scope, fallen)
                end if
            end if
            if (lost) then
                tree%focus%saved_scope(j) = tree%focus%saved_scope(i)
                tree%focus%saved_focus(j) = tree%focus%saved_focus(i)
            end if
        end do
        do j = i, n - 1
            tree%focus%stack(j) = tree%focus%stack(j + 1)
            tree%focus%saved_focus(j) = tree%focus%saved_focus(j + 1)
            tree%focus%saved_scope(j) = tree%focus%saved_scope(j + 1)
            tree%focus%automatic(j) = tree%focus%automatic(j + 1)
        end do
        tree%focus%stack_count = n - 1
        call tree%note_focus_change()
    end subroutine

    ! Kein Element hat mehr den Fokus, der aktive Bereich bleibt: Seine Kürzel wirken weiter (focus_set mit -1 und
    ! leerem aktiven Bereich nähme sie mit). Ohne gültigen Bereich wirkt focus_prepare wie gewohnt.
    subroutine focus_release(tree)
        type(element_store), intent(inout) :: tree
        logical :: ok
        ok = focus_set(tree, -1)
        tree%focus%scope_only = ok
    end subroutine

    subroutine focus_prepare(tree)
        type(element_store), intent(inout) :: tree
        integer :: i, s, p, n, m, found, candidate, scope
        logical :: valid, changed
        ! Ohne Änderung von Struktur, Flags, hidden, Rechteck, Schrift oder Fokus bleibt der letzte Stand gültig (sonst
        ! liefe diese Schleife bei jeder Abfrage von focused-element).
        if (tree%focus_prepared_revision == tree%focus_revision) return
        tree%focus_prepares = tree%focus_prepares + 1
        ! Die Zeigervorbereitung folgt allen Änderungen (auch Rechtecken); sie kehrt selbst zurück, wenn nichts ansteht.
        call pointer_prepare(tree)
        do i = 1, tree%count
            s = tree%order(i)
            p = tree%parent(s)
            if (p == 0) then
                tree%focus%scope(s) = s
            else
                tree%focus%scope(s) = tree%focus%scope(p)
            end if
            if (iand(tree%focus%flags(s), UI_FOCUS_SCOPE) /= 0 .or. &
                iand(tree%pointer%flags(s), UI_MODAL) /= 0) tree%focus%scope(s) = s
        end do
        ! Ein ungültiger Bereich fällt aus dem Stapel. Gültige Einträge darüber bleiben stehen: Ein Dialog, der aus
        ! einem Menü geöffnet wurde, liegt über dem Bereich einer anderen Wurzel und behält so den Fokus, wenn sich das
        ! Menü schließt. Ist der ungültige Eintrag der oberste, gilt focus_pop samt Rückkehrziel; verschachtelte
        ! Bereiche fallen dabei von oben nach unten mit.
        i = tree%focus%stack_count
        do while (i >= 1)
            s = tree%resolve(tree%focus%stack(i))
            valid = .false.
            if (s /= 0) then
                valid = tree%pointer%available(s) .and. tree%focus%scope(s) == s
                if (tree%focus%automatic(i)) valid = valid .and. iand(tree%pointer%flags(s), UI_MODAL) /= 0
            end if
            if (.not. valid) then
                if (i == tree%focus%stack_count) then
                    call focus_pop(tree)
                else
                    call focus_drop(tree, i)
                end if
            end if
            i = i - 1
        end do
        m = tree%pointer%modal
        if (m /= 0) then
            found = 0
            do i = 1, tree%focus%stack_count
                if (tree%focus%stack(i) == tree%handle_of(m)) found = i
            end do
            if (found == 0) then
                changed = focus_push(tree, tree%handle_of(m), .true.)
            else
                ! Ein nach vorn geholter älterer Modalbereich verdrängt die darüberliegenden Bereiche.
                n = tree%focus%stack_count
                if (n > found) then
                    s = tree%resolve(tree%focus%stack(n))
                    if (tree%focus%automatic(n) .or. .not. descendant(tree, s, m)) then
                        do while (tree%focus%stack_count > found)
                            call focus_pop(tree)
                        end do
                    end if
                end if
            end if
        end if
        if (tree%focus%scope_only) then
            if (tree%focus%current == -1 .and. tree%resolve(tree%focus%active) /= 0) then
                call mark_focus(tree)
                tree%focus_prepared_revision = tree%focus_revision
                return
            end if
            tree%focus%scope_only = .false.
        end if
        candidate = tree%resolve(tree%focus%current)
        if (.not. focus_eligible(tree, candidate)) then
            scope = tree%resolve(tree%focus%active)
            if (scope /= 0) then
                candidate = first_candidate(tree, scope, .true.)
            else if (tree%focus%current >= 0) then
                candidate = first_candidate(tree, 0, .false.)
            end if
            ! Verliert der Fokus sein Element (entfernt, verborgen, gesperrt), geht er ohne Eingabe auf das nächste über:
            ! ohne Fokusrahmen, der Rahmen kommt erst mit der nächsten Taste (Tab, Pfeile, Kürzel).
            changed = focus_set(tree, tree%handle_of(candidate), .false.)
        else
            scope = tree%focus%scope(candidate)
            tree%focus%active = tree%handle_of(scope)
            tree%focus%remembered(scope) = tree%focus%current
        end if
        call mark_focus(tree)
        tree%focus_prepared_revision = tree%focus_revision
    end subroutine

    subroutine focus_tab(tree, direction)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: direction
        integer :: i, s, scope, current, first, last, previous, next
        logical :: passed, changed
        scope = tree%resolve(tree%focus%active)
        current = tree%resolve(tree%focus%current)
        if (scope == 0) then
            s = first_candidate(tree, 0, .false.)
            if (s == 0) return
            scope = tree%focus%scope(s)
        end if
        first = 0
        last = 0
        previous = 0
        next = 0
        passed = .false.
        do i = 1, tree%count
            s = tree%order(i)
            if (.not. focus_eligible(tree, s)) cycle
            if (tree%focus%scope(s) /= scope) cycle
            if (first == 0) first = s
            last = s
            if (s == current) then
                passed = .true.
            else if (.not. passed) then
                previous = s
            else if (next == 0) then
                next = s
            end if
        end do
        if (direction >= 0) then
            if (next == 0 .or. current == 0) next = first
            s = next
        else
            if (previous == 0 .or. current == 0) previous = last
            s = previous
        end if
        if (s /= 0) changed = focus_set(tree, tree%handle_of(s))
    end subroutine

    subroutine focus_cycle_scope(tree, direction)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: direction
        integer :: start, i, index, s, candidate, remembered
        logical :: changed
        start = 0
        s = tree%resolve(tree%focus%active)
        if (s /= 0) start = tree%position(s)
        if (tree%count == 0) return
        do i = 1, tree%count
            index = modulo(start - 1 + direction * i, tree%count) + 1
            s = tree%order(index)
            if (tree%focus%scope(s) /= s) cycle
            candidate = first_candidate(tree, s, .true.)
            if (candidate == 0) cycle
            remembered = tree%resolve(tree%focus%remembered(s))
            if (focus_eligible(tree, remembered)) then
                if (tree%focus%scope(remembered) == s) candidate = remembered
            end if
            changed = focus_set(tree, tree%handle_of(candidate))
            return
        end do
    end subroutine

    subroutine focus_toward(tree, direction)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: direction
        integer :: from, s, i, best, scope
        real(c_float) :: a(4), b(4), ahead, aside, middle, cost, least, offset(2), clip(4)
        logical :: changed
        if (direction < UI_LEFT .or. direction > UI_DOWN) return
        from = tree%resolve(tree%focus%current)
        if (.not. focus_eligible(tree, from)) then
            call focus_tab(tree, 1)
            return
        end if
        scope = tree%focus%scope(from)
        s = tree%resolve(tree%focus%neighbors(direction, from))
        if (focus_eligible(tree, s)) then
            if (tree%focus%scope(s) == scope) then
                changed = focus_set(tree, tree%handle_of(s))
                return
            end if
        end if
        call layout_transform(tree, tree%layout%scroll_parent(from), offset, clip)
        a = tree%rect(:, from)
        a(1:2) = a(1:2) + offset
        best = 0
        least = huge(least)
        do i = 1, tree%count
            s = tree%order(i)
            if (s == from .or. .not. focus_eligible(tree, s)) cycle
            if (tree%focus%scope(s) /= scope) cycle
            call layout_transform(tree, tree%layout%scroll_parent(s), offset, clip)
            b = tree%rect(:, s)
            b(1:2) = b(1:2) + offset
            select case (direction)
            case (UI_LEFT)
                ahead = a(1) - (b(1) + b(3))
            case (UI_RIGHT)
                ahead = b(1) - (a(1) + a(3))
            case (UI_UP)
                ahead = a(2) - (b(2) + b(4))
            case (UI_DOWN)
                ahead = b(2) - (a(2) + a(4))
            end select
            if (direction <= UI_RIGHT) then
                aside = max(0.0_c_float, b(2) - (a(2) + a(4)), a(2) - (b(2) + b(4)))
                middle = abs((b(2) + 0.5_c_float * b(4)) - (a(2) + 0.5_c_float * a(4)))
            else
                aside = max(0.0_c_float, b(1) - (a(1) + a(3)), a(1) - (b(1) + b(3)))
                middle = abs((b(1) + 0.5_c_float * b(3)) - (a(1) + 0.5_c_float * a(3)))
            end if
            cost = ahead + 2 * aside + 0.01_c_float * middle
            if (ahead >= -1.0e-6_c_float .and. cost < least) then
                best = s
                least = cost
            end if
        end do
        if (best /= 0) changed = focus_set(tree, tree%handle_of(best))
    end subroutine

    ! SDL-Scancodes und Padnummern werden nur als Zahlen gelesen. Ein festes Tick erzeugt höchstens eine
    ! Richtungswiederholung; bei Diagonalen gewinnt die größere Stickachse, bei Gleichstand die waagerechte.
    ! repeats: Tasten, für die das System in diesem Schritt eine Wiederholung gemeldet hat (SDL `repeat`).
    subroutine focus_step(tree, keys, before, pad, pad_before, stick, blocked, repeats)
        type(element_store), intent(inout) :: tree
        logical, intent(in) :: keys(0:), before(0:), pad(0:), pad_before(0:), blocked
        logical, intent(in), optional :: repeats(0:)
        real(c_float), intent(in) :: stick(0:)
        integer, parameter :: arrow_keys(4) = [80, 79, 82, 81], pad_keys(4) = [13, 14, 11, 12]
        integer :: i, s, dir, held, mods, target, count, key, step_direction
        logical :: changed, fire, function_keys
        call focus_prepare(tree)
        if (blocked) then
            tree%focus%repeat_direction = 0
            tree%focus%repeat_age = 0
            return
        end if
        count = tree%pointer%event_count
        do i = 1, count
            if (tree%pointer%events(i)%kind /= UI_PRESS .or. tree%pointer%events(i)%button /= 1) cycle
            s = tree%resolve(tree%pointer%events(i)%target)
            do while (s /= 0)
                if (focus_eligible(tree, s)) then
                    ! Der Mausdruck setzt den Fokus, aber keinen Fokusrahmen (:focus-visible).
                    changed = focus_set(tree, tree%handle_of(s), .false.)
                    exit
                end if
                s = tree%parent(s)
            end do
        end do
        mods = 0
        if (keys(224) .or. keys(228)) mods = mods + 1
        if (keys(225) .or. keys(229)) mods = mods + 2
        if (keys(226) .or. keys(230)) mods = mods + 4
        if (keys(227) .or. keys(231)) mods = mods + 8
        if (keys(43) .and. .not. before(43)) then
            step_direction = 1
            if (iand(mods, 2) /= 0) step_direction = -1
            s = tree%resolve(tree%focus%current)
            if (iand(mods, 1) /= 0) then
                call focus_cycle_scope(tree, step_direction)
            else if (s /= 0) then
                ! takes-tab nur ohne Alt und GUI (Alt+Tab gehört dem Fenstersystem).
                if (iand(tree%focus%flags(s), UI_TAKES_TAB) /= 0 .and. iand(mods, 12) == 0) then
                    call focus_key(tree, UI_KEY_EVENT, tree%focus%current, 43, mods)
                else
                    call focus_tab(tree, step_direction)
                end if
            else
                call focus_tab(tree, step_direction)
            end if
            if (tree%focus%current >= 0) tree%pointer%consumed = ior(tree%pointer%consumed, UI_KEY_MASK)
        end if
        dir = 0
        held = 0
        do i = 1, 4
            if (keys(arrow_keys(i)) .and. .not. before(arrow_keys(i))) dir = i
            if (pad(pad_keys(i))) held = i
        end do
        if (held == 0 .and. maxval(abs(stick(0:1))) > tree%focus%threshold) then
            if (abs(stick(0)) >= abs(stick(1))) then
                held = UI_RIGHT
                if (stick(0) < 0) held = UI_LEFT
            else
                held = UI_DOWN
                if (stick(1) < 0) held = UI_UP
            end if
        end if
        fire = .false.
        if (held /= tree%focus%repeat_direction) then
            tree%focus%repeat_age = 0
            fire = held /= 0
        else if (held /= 0) then
            tree%focus%repeat_age = min(tree%focus%delay + tree%focus%interval, tree%focus%repeat_age + 1)
            if (tree%focus%repeat_age >= tree%focus%delay) then
                fire = modulo(tree%focus%repeat_age - tree%focus%delay, tree%focus%interval) == 0
                if (fire) tree%focus%repeat_age = tree%focus%delay - tree%focus%interval
            end if
        end if
        tree%focus%repeat_direction = held
        if (dir == 0 .and. fire) dir = held
        if (dir /= 0) then
            s = tree%resolve(tree%focus%current)
            target = -1
            if (s /= 0) then
                if (iand(tree%focus%flags(s), UI_TAKES_ARROWS) /= 0) target = tree%handle_of(s)
            end if
            if (target >= 0) then
                call focus_key(tree, UI_KEY_EVENT, target, arrow_keys(dir), mods)
            else
                call focus_toward(tree, dir)
            end if
            if (tree%focus%current >= 0) tree%pointer%consumed = ior(tree%pointer%consumed, UI_KEY_MASK)
        end if
        target = tree%focus%current
        if (target < 0) return
        if (held /= 0 .or. any(keys(arrow_keys)) .or. keys(43) .or. keys(40) .or. keys(41) .or. &
            keys(44) .or. pad(0) .or. pad(1)) tree%pointer%consumed = ior(tree%pointer%consumed, UI_KEY_MASK)
        ! Übrige Tasten gehen an das Element; Entwicklertasten bleiben frei, es sei denn das Ziel will sie
        ! ausdrücklich (`function-keys`). Buchstaben werden erst durch ein passendes Kürzel verbraucht.
        s = tree%resolve(target)
        function_keys = .false.
        if (s /= 0) function_keys = iand(tree%focus%flags(s), UI_FUNCTION_KEYS) /= 0
        do key = 0, ubound(keys, 1)
            if (.not. keys(key) .or. before(key)) cycle
            if (key == 43 .or. any(arrow_keys == key)) cycle
            if (key >= 58 .and. key <= 68 .and. .not. function_keys) cycle
            call focus_key(tree, UI_KEY_EVENT, target, key, mods)
            if (key == 40 .or. key == 44 .or. key == 41) &
                tree%pointer%consumed = ior(tree%pointer%consumed, UI_KEY_MASK)
        end do
        ! Wiederholung und Loslassen nur für ein Ziel, das sie ausdrücklich will (key-events); alle übrigen Elemente
        ! bekommen sie nicht. F1 bis F11 gehören der Entwicklung, außer das Ziel will sie.
        s = tree%resolve(target)
        if (s /= 0) then
            if (iand(tree%focus%flags(s), UI_KEY_EVENTS) /= 0) then
                do key = 0, ubound(keys, 1)
                    if (key >= 58 .and. key <= 68 .and. .not. function_keys) cycle
                    if (before(key) .and. .not. keys(key)) &
                        call focus_key(tree, UI_KEY_UP_EVENT, target, key, mods)
                    if (.not. present(repeats)) cycle
                    if (key > ubound(repeats, 1)) cycle
                    if (repeats(key) .and. keys(key)) call focus_key(tree, UI_KEY_REPEAT_EVENT, target, key, mods)
                end do
            end if
        end if
        if (pad(0) .and. .not. pad_before(0)) then
            call focus_key(tree, UI_KEY_EVENT, target, 40, mods)
            tree%pointer%consumed = ior(tree%pointer%consumed, UI_KEY_MASK)
        end if
        if (pad(1) .and. .not. pad_before(1)) then
            call focus_key(tree, UI_KEY_EVENT, target, 41, mods)
            tree%pointer%consumed = ior(tree%pointer%consumed, UI_KEY_MASK)
        end if
    end subroutine
end module
