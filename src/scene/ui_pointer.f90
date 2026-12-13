! Treffer und Zeigermechanik über flache Daten, ohne SDL, Grafik oder Skript-Rückrufe (Schwelle, Fang, Stapel).
module ui_pointer
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements, only: element_store
    use :: ui_pointer_data
    ! Fokusbits gehören dem Fokusschritt; der Zeigerschritt lässt sie stehen, damit ein Fokuswechsel nicht je Schritt
    ! neu gezeichnet werden muss (focus_prepare läuft nur bei Änderungen).
    use :: ui_focus_data, only: UI_FOCUSED, UI_FOCUS_WITHIN, UI_FOCUS_VISIBLE
    use :: ui_layout_data, only: LAYOUT_SCROLL, LAYOUT_INFINITY
    use :: ui_layout, only: layout_transform, set_layout_scroll
    use :: runtime_limits, only: limit_miss
    implicit none
    private
    public :: pointer_prepare, pointer_hit, pointer_step, emit
    type, public :: scene_pointer_map
        integer :: last_layer = -1
        real(c_float) :: origin(2) = 0, extent(2) = 0, pixels_per_unit(2) = 1
    end type
contains
    pure logical function inside(box, point)
        real(c_float), intent(in) :: box(4), point(2)
        inside = all(point >= box(1:2)) .and. all(point < box(3:4))
    end function

    ! Sichtbare Rechtecke und Hüllen in zwei Durchgängen. Kinder dürfen über Eltern hinausragen;
    ! nur Scroll-Ausschnitte beschneiden. Leere/durchlässige Teilbäume haben eine leere Hülle.
    ! Ohne Änderung (Zähler in elements.f90, sauberes Layout) bleiben die Werte der letzten Vorbereitung gültig.
    subroutine pointer_prepare(tree)
        type(element_store), intent(inout) :: tree
        integer :: i, s, p, r, m, flags
        real(c_float) :: offset(2), clip(4), box(4)
        logical :: active
        if (tree%pointer_prepared_revision == tree%revision .and. .not. tree%layout%dirty) return
        tree%pointer_prepares = tree%pointer_prepares + 1
        call tree%preorder()
        tree%pointer%modal = 0
        do i = 1, tree%count
            s = tree%order(i)
            p = tree%parent(s)
            flags = tree%pointer%flags(s)
            active = .not. tree%layout%hidden(s) .and. iand(flags, UI_IGNORE + UI_DISABLED) == 0
            if (p /= 0) active = active .and. tree%pointer%available(p)
            tree%pointer%available(s) = active
            call layout_transform(tree, tree%layout%scroll_parent(s), offset, clip)
            box(1:2) = tree%rect(1:2, s) + offset
            box(3:4) = box(1:2) + tree%rect(3:4, s)
            box(1:2) = max(box(1:2), clip(1:2))
            box(3:4) = min(box(3:4), clip(3:4))
            tree%pointer%visible_rect(:, s) = box
            tree%pointer%hittable(s) = active .and. &
                iand(flags, UI_HIT + UI_DRAG + UI_DROP + UI_WHEEL + UI_CAPTURE) /= 0
            tree%pointer%bounds(:, s) = [LAYOUT_INFINITY, LAYOUT_INFINITY, -LAYOUT_INFINITY, -LAYOUT_INFINITY]
            if (tree%pointer%hittable(s)) then
                if (all(box(3:4) > box(1:2))) tree%pointer%bounds(:, s) = box
            end if
            if (.not. active .or. iand(flags, UI_MODAL) == 0) cycle
            ! Die oberste sichtbare modale Region sperrt auch außerhalb ihres Rechtecks.
            m = tree%pointer%modal
            r = tree%root(s)
            if (m /= 0) then
                if (tree%layer(r) < tree%layer(tree%root(m))) cycle
            end if
            tree%pointer%modal = s
        end do
        do i = tree%count, 1, -1
            s = tree%order(i)
            p = tree%parent(s)
            if (p == 0) cycle
            tree%pointer%bounds(1:2, p) = min(tree%pointer%bounds(1:2, p), tree%pointer%bounds(1:2, s))
            tree%pointer%bounds(3:4, p) = max(tree%pointer%bounds(3:4, p), tree%pointer%bounds(3:4, s))
        end do
        tree%pointer_prepared_revision = tree%revision
    end subroutine

    ! Erlaubt die modale Region und Wurzeln darüber, niemals Hintergrund oder Geschwister derselben Region.
    pure logical function permitted(tree, s)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s
        integer :: m, r, mr
        permitted = .false.
        if (s == 0) return
        if (.not. tree%pointer%available(s)) return
        m = tree%pointer%modal
        permitted = .true.
        if (m == 0) return
        r = tree%root(s)
        mr = tree%root(m)
        if (r == mr) then
            permitted = tree%position(s) >= tree%position(m) .and. tree%position(s) <= tree%subtree_end(m)
        else
            permitted = tree%layer(r) > tree%layer(mr) .or. &
                (tree%layer(r) == tree%layer(mr) .and. tree%position(r) > tree%position(mr))
        end if
    end function

    ! pointer_prepare muss nach Layout/Änderungen vorausgehen. root_handle -1: alle Wurzeln.
    integer function pointer_hit(tree, point, root_handle, mapping) result(handle)
        type(element_store), intent(in) :: tree
        real(c_float), intent(in) :: point(2)
        integer, intent(in), optional :: root_handle
        type(scene_pointer_map), optional, intent(in) :: mapping
        real(c_float) :: local_point(2)
        integer :: layer, ri, r, i, last, s, wanted, found, m
        handle = -1
        wanted = 0
        if (present(root_handle)) then
            if (root_handle /= -1) then
                wanted = tree%resolve(root_handle)
                if (wanted == 0) return
            end if
        end if
        do layer = 7, 0, -1
            do ri = tree%root_count, 1, -1
                r = tree%roots(ri)
                if (tree%layer(r) /= layer) cycle
                if (wanted /= 0) then
                    if (tree%root(wanted) /= r) cycle
                end if
                local_point = point
                if (present(mapping)) then
                    if (layer <= mapping%last_layer) then
                        local_point = (point - mapping%origin) * mapping%pixels_per_unit
                        if (any(local_point < 0) .or. any(local_point >= mapping%extent)) cycle
                    end if
                end if
                i = tree%position(r)
                last = tree%subtree_end(r)
                if (wanted /= 0) then
                    i = tree%position(wanted)
                    last = tree%subtree_end(wanted)
                end if
                m = tree%pointer%modal
                if (m /= 0) then
                    if (tree%root(m) == r) then
                        i = max(i, tree%position(m))
                        last = min(last, tree%subtree_end(m))
                    else if (.not. permitted(tree, r)) then
                        cycle
                    end if
                end if
                found = 0
                do while (i <= last)
                    s = tree%order(i)
                    if (.not. inside(tree%pointer%bounds(:, s), local_point)) then
                        i = tree%subtree_end(s) + 1
                        cycle
                    end if
                    if (tree%pointer%hittable(s)) then
                        if (inside(tree%pointer%visible_rect(:, s), local_point)) found = s
                    end if
                    i = i + 1
                end do
                if (found == 0) cycle
                handle = tree%handle_of(found)
                return
            end do
        end do
    end function

    subroutine emit(tree, kind, target, related, button, point, motion, wheel)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: kind, target, related, button
        real(c_float), intent(in) :: point(2), motion(2), wheel(2)
        integer :: n
        if (target < 0) return
        associate(q => tree%pointer)
            if (q%event_count == UI_EVENT_CAPACITY) then
                q%overflow = q%overflow + 1
                call limit_miss('GUI-Ereignisse', 1, UI_EVENT_CAPACITY)
                return
            end if
            q%event_count = q%event_count + 1
            n = q%event_count
            q%events(n) = pointer_event(kind, target, related, button, point, motion, wheel)
        end associate
    end subroutine

    subroutine pointer_step(tree, point, motion, scale, down, clicks, wheel, blocked, mapping)
        type(element_store), intent(inout) :: tree
        real(c_float), intent(in) :: point(2), motion(2), scale, wheel(2)
        logical, intent(in) :: down(UI_BUTTONS), blocked
        integer, intent(in) :: clicks(UI_BUTTONS)
        type(scene_pointer_map), optional, intent(in) :: mapping
        integer :: n, root
        integer :: under, s, b, held, destination, d, flags, axis, p, target
        real(c_float) :: zero(2), before(2), after(2), remaining(2), delta(2)
        logical :: valid, moved
        zero = 0
        call pointer_prepare(tree)
        associate(q => tree%pointer)
            q%event_count = 0
            q%overflow = 0
            q%consumed = 0
            q%shape = 0
            do b = 1, UI_BUTTONS
                q%age(b) = min(31, q%age(b) + 1)
            end do
            do b = 1, tree%count
                ! SELECTED setzt das Skript, die Fokusbits der Fokusschritt; beide überleben den Schritt.
                q%state(tree%order(b)) = iand(q%state(tree%order(b)), &
                    UI_SELECTED + UI_FOCUSED + UI_FOCUS_WITHIN + UI_FOCUS_VISIBLE)
            end do
            under = -1
            if (.not. blocked) under = pointer_hit(tree, point, mapping=mapping)
            s = tree%resolve(under)
            if (under /= q%hover) then
                call emit(tree, UI_LEAVE, q%hover, under, 0, point, zero, zero)
                call emit(tree, UI_ENTER, under, q%hover, 0, point, zero, zero)
                q%hover = under
            end if
            if (s /= 0) then
                ! Nur das Hover-Bit dazunehmen: SELECTED gehört dem Skript und darf durch den Zeiger nicht verloren
                ! gehen (sonst verschwände eine ausgewählte Zeile unter dem Zeiger samt Kasten aus dem Bild).
                q%state(s) = ior(q%state(s), UI_HOVER)
                q%shape = q%cursor(s)
                q%consumed = UI_MOUSE_MASK
            end if
            if (q%modal /= 0 .and. .not. blocked) q%consumed = 15
            do b = 1, UI_BUTTONS
                held = tree%resolve(q%pressed(b))
                valid = permitted(tree, held) .and. .not. blocked
                if (held /= 0) valid = valid .and. q%hittable(held)
                if (q%pressed(b) >= 0 .and. .not. valid) then
                    call emit(tree, UI_CANCEL, q%pressed(b), -1, b, point, zero, zero)
                    q%pressed(b) = -1
                    q%captured(b) = -1
                    q%dragging(b) = .false.
                    q%last_click(b) = -1
                    held = 0
                end if
                if (down(b) .and. .not. q%down(b) .and. s /= 0) then
                    q%pressed(b) = under
                    q%press_point(:, b) = point
                    q%travel(:, b) = 0
                    q%clicks(b) = clicks(b)
                    held = s
                    flags = q%flags(s)
                    if (iand(flags, UI_CAPTURE) /= 0) q%captured(b) = under
                    call emit(tree, UI_PRESS, under, -1, b, point, zero, zero)
                else if (held /= 0) then
                    ! Bewegung ist in echten Bildpunkten, auch für vorgetäuschte relative Mausbewegung.
                    q%travel(:, b) = q%travel(:, b) + motion
                    delta = (point - q%press_point(:, b)) * scale
                    if (.not. q%dragging(b) .and. iand(q%flags(held), UI_DRAG) /= 0) then
                        if (max(sum(delta**2), sum(q%travel(:, b)**2)) >= 16.0_c_float) then
                            q%dragging(b) = .true.
                            q%captured(b) = q%pressed(b)
                            q%last_click(b) = -1
                            call emit(tree, UI_DRAG_START, q%pressed(b), under, b, point, motion, zero)
                        end if
                    end if
                end if
                if (held == 0) cycle
                q%consumed = ior(q%consumed, UI_MOUSE_MASK)
                destination = -1
                d = s
                do while (d /= 0)
                    if (.not. permitted(tree, d)) exit
                    if (iand(q%flags(d), UI_DROP) /= 0) then
                        destination = tree%handle_of(d)
                        exit
                    end if
                    d = tree%parent(d)
                end do
                if (q%dragging(b)) then
                    if (d /= 0 .and. destination >= 0) q%state(d) = ior(q%state(d), UI_DRAG_OVER)
                    moved = any(motion /= 0) .or. any(point /= q%previous)
                    if (moved) call emit(tree, UI_DRAG_MOVE, q%pressed(b), destination, b, point, motion, zero)
                end if
                if (q%captured(b) >= 0) q%shape = q%cursor(held)
                if (down(b)) then
                    q%state(held) = ior(q%state(held), UI_PRESSED)
                    if (q%down(b)) call emit(tree, UI_HOLD, q%pressed(b), under, b, point, motion, zero)
                else
                    call emit(tree, UI_RELEASE, q%pressed(b), under, b, point, motion, zero)
                    if (q%dragging(b)) then
                        call emit(tree, UI_DRAG_END, q%pressed(b), destination, b, point, motion, zero)
                        call emit(tree, UI_DROP_EVENT, destination, q%pressed(b), b, point, motion, zero)
                    else if (under == q%pressed(b)) then
                        call emit(tree, UI_CLICK, under, -1, b, point, zero, zero)
                        delta = (point - q%last_point(:, b)) * scale
                        ! SDL liefert die Klickzahl. Ohne native Zahl (Drehbuch) gilt 30 Schritte/4 Pixel.
                        valid = q%clicks(b) == 2 .and. q%last_click(b) == under
                        if (q%clicks(b) == 0) valid = q%last_click(b) == under .and. &
                            q%age(b) <= 30 .and. sum(delta**2) <= 16.0_c_float
                        if (valid) then
                            call emit(tree, UI_DOUBLE_CLICK, under, -1, b, point, zero, zero)
                            q%last_click(b) = -1
                        else
                            q%last_click(b) = under
                        end if
                        q%last_point(:, b) = point
                        q%age(b) = 0
                    else
                        q%last_click(b) = -1
                    end if
                    q%pressed(b) = -1
                    q%captured(b) = -1
                    q%dragging(b) = .false.
                end if
            end do
            ! Jede Achse wandert unabhängig bis zum innersten Bereich, der sie noch rollen kann.
            remaining = wheel
            p = s
            do while (p /= 0)
                if (all(remaining == 0)) exit
                if (.not. permitted(tree, p)) exit
                target = tree%handle_of(p)
                if (iand(q%flags(p), UI_WHEEL) /= 0) then
                    if (any(remaining /= 0)) then
                        call emit(tree, UI_WHEEL_EVENT, target, under, 0, point, zero, remaining)
                        q%consumed = ior(q%consumed, UI_WHEEL_MASK)
                    end if
                    exit
                end if
                if (tree%layout%mode(p) == LAYOUT_SCROLL) then
                    before = tree%layout%scroll(:, p)
                    call set_layout_scroll(tree, p, before(1) - 40 * remaining(1), before(2) - 40 * remaining(2))
                    after = tree%layout%scroll(:, p)
                    delta = 0
                    do axis = 1, 2
                        if (before(axis) == after(axis)) cycle
                        delta(axis) = remaining(axis)
                        remaining(axis) = 0
                    end do
                    if (any(delta /= 0)) then
                        call emit(tree, UI_WHEEL_EVENT, target, under, 0, point, zero, delta)
                        q%consumed = ior(q%consumed, UI_WHEEL_MASK)
                    end if
                end if
                if (all(remaining == 0)) exit
                p = tree%parent(p)
            end do
            ! Auch ein gefangener Zeiger behält die Koordinaten seiner Zielebene außerhalb des Bildes.
            if (present(mapping)) then
                do n = 1, q%event_count
                    s = tree%resolve(q%events(n)%target)
                    if (s == 0) cycle
                    root = tree%root(s)
                    if (tree%layer(root) > mapping%last_layer) cycle
                    q%events(n)%point = (q%events(n)%point - mapping%origin) * mapping%pixels_per_unit
                    q%events(n)%motion = q%events(n)%motion * mapping%pixels_per_unit / scale
                end do
            end if
            q%previous = point
            q%down = down
        end associate
    end subroutine
end module
