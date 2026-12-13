! Layout: rückwärts messen, vorwärts Breiten verteilen, rückwärts Höhe zur Breite, vorwärts platzieren.
! Die Vorordnung ersetzt Rekursion. Saubere Teilbäume werden über subtree_end übersprungen.
module ui_layout
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements, only: element_store, ELEMENT_TEXT
    use :: ui_layout_data
    use :: ui_style_data, only: STYLE_PADDING, STYLE_FONT, STYLE_SIZE
    use :: ui_text_layout, only: text_measure, text_fit
    use :: type_faces, only: type_face, TEXT_ROTATE_NONE, TEXT_ROTATE_CW
    implicit none
    private
    public :: layout_update, layout_property, layout_column, set_layout_scroll, layout_clip, layout_transform
contains
    ! Nummern der Eigenschaften stehen identisch in engine_ui.fnl; alle Änderungen sind atomar geprüft.
    subroutine layout_property(tree, s, key, a, b, c, d)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s, key
        real(c_float), intent(in) :: a, b, c, d
        integer :: p
        logical :: changed
        if (s < 1 .or. s > tree%used) return
        if (.not. tree%alive(s)) return
        if (.not. all(abs([a, b, c, d]) <= 1.0e12_c_float)) return
        associate (l => tree%layout)
            select case (key)
            case (0) ! Anordnungsart
                if (a < 0 .or. a > 5) return
                if (a /= real(int(a), c_float)) return
                if (l%mode(s) == int(a)) return
                l%mode(s) = int(a)
                tree%dirty = .true.
                tree%paint_order_dirty = .true.
                call tree%note_change()
            case (1) ! feste Maße, -1 passend
                if (min(a, b) < -1) return
                if ((a < 0 .and. a /= -1) .or. (b < 0 .and. b /= -1)) return
                if (all(l%fixed(:, s) == [a, b])) return
                l%fixed(:, s) = [a, b]
            case (2)
                if (min(a, b) < 0) return
                if (all(l%minimum(:, s) == [a, b])) return
                l%minimum(:, s) = [a, b]
            case (3)
                if (min(a, b) < 0) return
                if (all(l%maximum(:, s) == [a, b])) return
                l%maximum(:, s) = [a, b]
            case (4)
                if (a < 0) return
                if (l%grow(s) == a) return
                l%grow(s) = a
            case (5)
                if (min(a, b, c, d) < 0) return
                if (all(l%margin(:, s) == [a, b, c, d])) return
                l%margin(:, s) = [a, b, c, d]
            case (6)
                if (min(a, b, c, d) < 0) return
                ! Ein ausdrücklicher Innenabstand ist keine Vorgabe der Rolle mehr: Ohne diesen Vermerk überschreibt
                ! der erste Stil-Durchgang nach dem Laden des Themas ihn mit dem Wert der Rolle, und ein später
                ! gebauter Teilbaum (Neuladen) behielte ihn — zwei Fassungen desselben Bildes.
                tree%style%layout_set(s) = ibset(tree%style%layout_set(s), STYLE_PADDING)
                if (all(l%padding(:, s) == [a, b, c, d])) return
                l%padding(:, s) = [a, b, c, d]
            case (7)
                if (min(a, b) < 0) return
                if (all(l%gap(:, s) == [a, b])) return
                l%gap(:, s) = [a, b]
            case (8)
                if (a < 1 .or. a > 2) return
                if (a /= real(int(a), c_float)) return
                if (l%direction(s) == int(a)) return
                l%direction(s) = int(a)
            case (9)
                if (l%wrap(s) .eqv. (a /= 0)) return
                l%wrap(s) = a /= 0
                l%text(s)%dirty = .true.
            case (10)
                if (min(a, b) < -1 .or. max(a, b) > 3) return
                if (any([a, b] /= real(int([a, b]), c_float))) return
                if (all(l%align(:, s) == int([a, b]))) return
                l%align(:, s) = int([a, b])
            case (11)
                if (a < 0 .or. a > 3) return
                if (a /= real(int(a), c_float)) return
                if (l%cross(s) == int(a)) return
                l%cross(s) = int(a)
            case (12)
                if (a < 1 .or. a > 4) return
                if (a /= real(int(a), c_float)) return
                if (l%justify(s) == int(a)) return
                l%justify(s) = int(a)
            case (13)
                if (min(a, b) < 0 .or. max(a, b) > 1) return
                if (all(l%anchor(:, s) == [a, b])) return
                l%anchor(:, s) = [a, b]
            case (14)
                if (all(l%offset(:, s) == [a, b])) return
                l%offset(:, s) = [a, b]
            case (15)
                if (l%hidden(s) .eqv. (a /= 0)) return
                l%hidden(s) = a /= 0
                ! Versteckt sperrt den Teilbaum für Fokus und Zeiger; die Fokusvorbereitung hängt daran.
                call tree%note_focus_change()
            case (16)
                ! Schrift und Größe, jede für sich: eine negative Schrift und eine Größe <= 0 bleiben, wie sie sind.
                ! Eine ausdrückliche Größe behält damit die Schrift der Rolle, und eine ausdrückliche Schrift
                ! ohne Größe verliert die Größe der Rolle nicht.
                if (a < 0.0_c_float .and. b <= 0.0_c_float) return
                if (a >= 0.0_c_float) then
                    if (a > 2147483520.0_c_float) return
                    if (a /= real(int(a), c_float)) return
                end if
                if (b > 1.0e12_c_float) return
                ! Wie beim Innenabstand: ausdrückliche Angaben sind keine Vorgaben der Rolle mehr.
                if (a >= 0.0_c_float) tree%style%layout_set(s) = ibset(tree%style%layout_set(s), STYLE_FONT)
                if (b > 0.0_c_float) tree%style%layout_set(s) = ibset(tree%style%layout_set(s), STYLE_SIZE)
                changed = .false.
                if (a >= 0.0_c_float) then
                    if (l%font(s) /= int(a)) then
                        l%font(s) = int(a)
                        changed = .true.
                    end if
                end if
                if (b > 0.0_c_float) then
                    if (l%size(s) /= b) then
                        l%size(s) = b
                        changed = .true.
                    end if
                end if
                if (.not. changed) return
                l%text(s)%dirty = .true.
            case (17)
                ! Drehung eines Textelements um 90°; 0 keine, 1 gegen den Uhrzeigersinn, 2 im Uhrzeigersinn.
                if (a < real(TEXT_ROTATE_NONE, c_float) .or. a > real(TEXT_ROTATE_CW, c_float)) return
                if (a /= real(int(a), c_float)) return
                if (l%rotation(s) == int(a)) return
                l%rotation(s) = int(a)
                ! Der ausgegebene Text hängt vom Umbruch ab: neu rechnen lassen (auch beim Zurückdrehen).
                l%text(s)%width = -1
            case default
                return
            end select
            l%enabled(s) = .true.
        end associate
        ! Eigene Maße beeinflussen den Platz beim Eltern, auch wenn s selbst eine feste Grenze ist.
        call tree%invalidate(s)
        p = tree%parent(s)
        if (p /= 0) call tree%invalidate(p)
    end subroutine

    subroutine layout_column(tree, s, index, kind, value)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s, index, kind
        real(c_float), intent(in) :: value
        integer :: n
        if (index < 0 .or. index > 1024) return
        if (kind < 0 .or. kind > 2 .or. value < 0 .or. .not. (value <= 1e12_c_float)) return
        if (kind == 2 .and. value <= 0) return
        associate (col => tree%layout%columns(s))
            ! index 0 beginnt eine Spaltenbeschreibung mit value Spalten.
            if (index == 0) then
                if (value < 1 .or. value > 1024) return
                n = int(value)
                if (value /= real(n, c_float)) return
                if (n < 1 .or. n > 1024) return
                col = layout_columns()
                allocate(col%kind(n), col%value(n), col%need(n), col%want(n), col%width(n))
                col%kind = 2
                col%value = 1
            else
                if (.not. allocated(col%kind)) return
                if (index > size(col%kind)) return
                col%kind(index) = kind
                col%value(index) = value
            end if
        end associate
        tree%layout%enabled(s) = .true.
        call tree%invalidate(s)
        call tree%invalidate(tree%parent(s))
    end subroutine

    ! Schneidet den Teilbaum auf das Rechteck des Elements ab, ohne zu rollen. Der Zeichenweg, der Treffertest und
    ! das Rollen zur Marke lesen den Ausschnitt über dieselbe Kette wie einen Rollbereich (scroll_parent).
    subroutine layout_clip(tree, s, on)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        logical, intent(in) :: on
        if (s < 1 .or. s > tree%used) return
        if (.not. tree%alive(s)) return
        if (tree%layout%clip(s) .eqv. on) return
        tree%layout%clip(s) = on
        ! Die Abschnitte der Zeichenliste und die Kette der Vorfahren entstehen beim nächsten Auftrag neu.
        tree%dirty = .true.
        tree%paint_order_dirty = .true.
        call tree%note_change()
    end subroutine

    subroutine set_layout_scroll(tree, s, x, y)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        real(c_float), intent(in) :: x, y
        if (.not. all(abs([x, y]) <= 1e12_c_float)) return
        if (tree%layout%mode(s) /= LAYOUT_SCROLL) return
        tree%layout%requested_scroll(:, s) = max(0.0_c_float, [x, y])
        tree%layout%scroll(:, s) = max(0.0_c_float, min([x, y], &
            tree%layout%content(:, s) - tree%rect(3:4, s)))
        ! Keine Layout- oder Malvormerkung: der Zeichenabschnitt liest nur diese Uniformwerte. Der Versatz verschiebt
        ! aber die sichtbaren Rechtecke; Fokus und Zeiger bereiten neu vor.
        call tree%note_change()
    end subroutine

    pure real(c_float) function most(tree, s, axis) result(value)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s, axis
        value = tree%layout%maximum(axis, s)
        if (tree%layout%fixed(axis, s) >= 0) value = min(value, tree%layout%fixed(axis, s))
    end function
    pure real(c_float) function margins(tree, s, axis) result(value)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s, axis
        value = tree%layout%margin(axis, s) + tree%layout%margin(axis + 2, s)
    end function
    pure integer function alignment(tree, s, axis, default) result(value)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s, axis, default
        value = tree%layout%align(axis, s)
        if (value < 0) value = default
    end function
    pure real(c_float) function bounded(tree, s, axis, value) result(answer)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s, axis
        real(c_float), intent(in) :: value
        answer = max(value, tree%layout%minimum(axis, s))
        if (tree%layout%fixed(axis, s) >= 0) answer = tree%layout%fixed(axis, s)
        answer = min(answer, tree%layout%maximum(axis, s))
    end function
    pure real(c_float) function width_in(tree, s, room, align) result(width)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: s, align
        real(c_float), intent(in) :: room
        width = max(0.0_c_float, room - margins(tree, s, 1))
        if (align == ALIGN_FILL) then
            width = min(width, most(tree, s, 1))
        else
            width = min(width, tree%layout%want(1, s))
        end if
    end function

    subroutine measure(tree, s, faces)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        type(type_face), intent(in) :: faces(:)
        integer :: child, axis, count, main, cross
        real(c_float) :: need(2), want(2), outer(2), widest
        need = 0
        want = 0
        count = 0
        widest = 0
        associate (l => tree%layout)
            if (tree%kind(s) == ELEMENT_TEXT) then
                call text_measure(l%text(s), tree%layout%font(s), tree%shown_size(s), faces)
                want = l%text(s)%intrinsic
                need = want
                if (l%wrap(s)) need(1) = l%text(s)%minimum
                ! Um 90° gedreht sind Breite und Höhe des Textblocks vertauscht (die Zeile läuft senkrecht).
                if (l%rotation(s) /= TEXT_ROTATE_NONE) then
                    want = [want(2), want(1)]
                    need = [need(2), need(1)]
                end if
            end if
            main = l%direction(s)
            cross = 3 - main
            child = tree%first_child(s)
            do while (child /= 0)
                if (.not. l%hidden(child)) then
                    outer = [margins(tree, child, 1), margins(tree, child, 2)]
                    if (l%mode(s) == LAYOUT_LINE) then
                        if (count > 0) then
                            need(main) = need(main) + l%gap(main, s)
                            want(main) = want(main) + l%gap(main, s)
                        end if
                        need(main) = need(main) + l%need(main, child) + outer(main)
                        want(main) = want(main) + l%want(main, child) + outer(main)
                        need(cross) = max(need(cross), l%need(cross, child) + outer(cross))
                        want(cross) = max(want(cross), l%want(cross, child) + outer(cross))
                        widest = max(widest, l%need(main, child) + outer(main))
                    else if (l%mode(s) /= LAYOUT_FREE) then
                        need = max(need, l%need(:, child) + outer)
                        want = max(want, l%want(:, child) + outer)
                    end if
                    count = count + 1
                end if
                child = tree%next_sibling(child)
            end do
            if (l%mode(s) == LAYOUT_LINE .and. l%wrap(s)) need(main) = widest
            if (l%mode(s) == LAYOUT_GRID) call grid_measure(tree, s, need, want)
            if (l%mode(s) == LAYOUT_SCROLL) need = 0
            outer = l%padding(1:2, s) + l%padding(3:4, s)
            do axis = 1, 2
                l%need(axis, s) = bounded(tree, s, axis, need(axis) + outer(axis))
                l%want(axis, s) = max(l%need(axis, s), bounded(tree, s, axis, want(axis) + outer(axis)))
            end do
        end associate
    end subroutine

    subroutine grid_measure(tree, s, need, want)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        real(c_float), intent(out) :: need(2), want(2)
        integer :: child, j, n, count
        real(c_float) :: tall, height
        if (.not. allocated(tree%layout%columns(s)%kind)) call layout_column(tree, s, 0, 0, 1.0_c_float)
        associate (l => tree%layout, col => tree%layout%columns(s))
            n = size(col%kind)
            col%need = 0
            col%want = 0
            do j = 1, n
                if (col%kind(j) == 0) then
                    col%need(j) = col%value(j)
                    col%want(j) = col%value(j)
                end if
            end do
            child = tree%first_child(s)
            count = 0
            tall = 0
            height = 0
            do while (child /= 0)
                if (.not. l%hidden(child)) then
                    j = mod(count, n) + 1
                    if (col%kind(j) /= 0) then
                        col%need(j) = max(col%need(j), l%need(1, child) + margins(tree, child, 1))
                        col%want(j) = max(col%want(j), l%want(1, child) + margins(tree, child, 1))
                    end if
                    tall = max(tall, l%want(2, child) + margins(tree, child, 2))
                    count = count + 1
                    if (j == n) then
                        height = height + tall + l%gap(2, s)
                        tall = 0
                    end if
                end if
                child = tree%next_sibling(child)
            end do
            if (mod(count, n) == 0) then
                height = max(0.0_c_float, height - l%gap(2, s))
            else
                height = height + tall
            end if
            need = [sum(col%need) + real(n - 1, c_float) * l%gap(1, s), height]
            want = [sum(col%want) + real(n - 1, c_float) * l%gap(1, s), height]
        end associate
    end subroutine

    ! Verteilt einen zusammenhängenden Geschwisterlauf. run ist ein wiederverwendbares Feld je Platz.
    subroutine share(tree, first, last, axis, room, extra)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: first, last, axis
        real(c_float), intent(in) :: room
        real(c_float), intent(out) :: extra
        integer :: child
        real(c_float) :: total, slack, weight, given, amount, fraction
        total = 0
        slack = 0
        child = first
        do while (child /= last)
            if (.not. tree%layout%hidden(child)) then
                total = total + tree%layout%run(child)
                slack = slack + max(0.0_c_float, tree%layout%run(child) - tree%layout%need(axis, child))
            end if
            child = tree%next_sibling(child)
        end do
        extra = max(0.0_c_float, room - total)
        if (total > room) then
            if (slack <= 0) return
            fraction = min(1.0_c_float, (total - room) / slack)
            child = first
            do while (child /= last)
                if (.not. tree%layout%hidden(child)) tree%layout%run(child) = tree%layout%run(child) - fraction * &
                    max(0.0_c_float, tree%layout%run(child) - tree%layout%need(axis, child))
                child = tree%next_sibling(child)
            end do
            return
        end if
        do while (extra > 1e-5_c_float)
            weight = 0
            child = first
            do while (child /= last)
                if (.not. tree%layout%hidden(child)) then
                    if (tree%layout%run(child) < most(tree, child, axis)) weight = weight + tree%layout%grow(child)
                end if
                child = tree%next_sibling(child)
            end do
            if (weight <= 0) exit
            given = 0
            child = first
            do while (child /= last)
                if (.not. tree%layout%hidden(child)) then
                    amount = min(max(0.0_c_float, most(tree, child, axis) - tree%layout%run(child)), &
                               extra * tree%layout%grow(child) / weight)
                    tree%layout%run(child) = tree%layout%run(child) + amount
                    given = given + amount
                end if
                child = tree%next_sibling(child)
            end do
            if (given <= 0) exit
            extra = max(0.0_c_float, extra - given)
        end do
    end subroutine

    subroutine row_widths(tree, s, room)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        real(c_float), intent(in) :: room
        integer :: first, child, last, count, row
        real(c_float) :: used, wide, available, extra
        first = tree%first_child(s)
        row = 0
        do while (first /= 0)
            child = first
            used = 0
            count = 0
            row = row + 1
            available = room
            do while (child /= 0)
                if (.not. tree%layout%hidden(child)) then
                    wide = tree%layout%want(1, child) + margins(tree, child, 1)
                    if (tree%layout%wrap(s) .and. count > 0) then
                        if (used + tree%layout%gap(1, s) + wide > room + 1e-5_c_float) exit
                    end if
                    if (count > 0) then
                        used = used + tree%layout%gap(1, s)
                        available = available - tree%layout%gap(1, s)
                    end if
                    used = used + wide
                    available = available - margins(tree, child, 1)
                    tree%layout%run(child) = tree%layout%want(1, child)
                    tree%layout%row(child) = row
                    count = count + 1
                end if
                child = tree%next_sibling(child)
            end do
            last = child
            call share(tree, first, last, 1, available, extra)
            child = first
            do while (child /= last)
                tree%layout%widths(child) = tree%layout%run(child)
                child = tree%next_sibling(child)
            end do
            first = last
        end do
    end subroutine

    subroutine widths(tree, s)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        integer :: child, align, j, count, n
        real(c_float) :: inner, room, weight
        associate (l => tree%layout)
            inner = max(0.0_c_float, l%widths(s) - l%padding(1, s) - l%padding(3, s))
            if (l%mode(s) == LAYOUT_LINE .and. l%direction(s) == 1) then
                call row_widths(tree, s, inner)
                return
            end if
            if (l%mode(s) == LAYOUT_GRID) then
                associate (col => l%columns(s))
                    n = size(col%kind)
                    room = inner - real(n - 1, c_float) * l%gap(1, s)
                    weight = 0
                    do j = 1, n
                        col%width(j) = col%want(j)
                        if (col%kind(j) == 2) then
                            weight = weight + col%value(j)
                        else
                            room = room - col%want(j)
                        end if
                    end do
                    do j = 1, n
                        if (col%kind(j) == 2) col%width(j) = max(col%need(j), max(0.0_c_float, room) * col%value(j) / weight)
                    end do
                end associate
            end if
            child = tree%first_child(s)
            count = 0
            do while (child /= 0)
                if (.not. l%hidden(child)) then
                    room = inner
                    align = ALIGN_FILL
                    select case (l%mode(s))
                    case (LAYOUT_FREE)
                        l%widths(child) = tree%rect(3, child)
                        child = tree%next_sibling(child)
                        cycle
                    case (LAYOUT_ANCHOR)
                        align = ALIGN_START
                    case (LAYOUT_LINE)
                        align = l%cross(s)
                        if (l%wrap(s)) room = l%want(1, child) + margins(tree, child, 1)
                    case (LAYOUT_GRID)
                        j = mod(count, size(l%columns(s)%kind)) + 1
                        room = l%columns(s)%width(j)
                        l%row(child) = count / size(l%columns(s)%kind) + 1
                    case (LAYOUT_SCROLL)
                        room = max(room, l%want(1, child) + margins(tree, child, 1))
                    end select
                    l%widths(child) = width_in(tree, child, room, alignment(tree, child, 1, align))
                    count = count + 1
                end if
                child = tree%next_sibling(child)
            end do
        end associate
    end subroutine

    subroutine fit_height(tree, s, faces)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        type(type_face), intent(in) :: faces(:)
        integer :: child, row, count
        real(c_float) :: height, tall, h
        height = 0
        tall = 0
        row = 1
        count = 0
        associate (l => tree%layout)
            if (tree%kind(s) == ELEMENT_TEXT) then
                if (l%rotation(s) /= TEXT_ROTATE_NONE) then
                    ! Der Umbruch gilt der waagerechten Zeile; ein gedrehter Text bricht nicht um. Seine Höhe auf
                    ! dem Bild ist die Breite des ungedrehten Blocks. width = -1 erzwingt den ungebrochenen Text.
                    l%text(s)%width = -1
                    call text_fit(l%text(s), tree%layout%font(s), tree%shown_size(s), faces, l%widths(s), .false., height)
                    height = l%text(s)%intrinsic(1)
                else
                    call text_fit(l%text(s), tree%layout%font(s), tree%shown_size(s), faces, l%widths(s), l%wrap(s), height)
                end if
            else if (l%mode(s) == LAYOUT_FREE) then
                height = l%want(2, s)
            end if
            child = tree%first_child(s)
            do while (child /= 0)
                if (.not. l%hidden(child)) then
                    h = l%fit(child) + margins(tree, child, 2)
                    select case (l%mode(s))
                    case (LAYOUT_LINE)
                        if (l%direction(s) == 2) then
                            if (count > 0) height = height + l%gap(2, s)
                            height = height + h
                        else
                            if (l%wrap(s) .and. l%row(child) /= row) then
                                height = height + tall + l%gap(2, s)
                                tall = 0
                                row = l%row(child)
                            end if
                            tall = max(tall, h)
                        end if
                    case (LAYOUT_GRID)
                        if (l%row(child) /= row) then
                            height = height + tall + l%gap(2, s)
                            tall = 0
                            row = l%row(child)
                        end if
                        tall = max(tall, h)
                    case (LAYOUT_STACK, LAYOUT_ANCHOR, LAYOUT_SCROLL)
                        tall = max(tall, h)
                    end select
                    count = count + 1
                end if
                child = tree%next_sibling(child)
            end do
            height = height + tall
            if (l%mode(s) /= LAYOUT_FREE) height = height + l%padding(2, s) + l%padding(4, s)
            l%fit(s) = bounded(tree, s, 2, height)
        end associate
    end subroutine

    subroutine place_in(tree, child, x, y, w, h, ax, ay)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: child, ax, ay
        real(c_float), intent(in) :: x, y, w, h
        real(c_float) :: width, height, room(2), pos(2)
        room = max(0.0_c_float, [w - margins(tree, child, 1), h - margins(tree, child, 2)])
        width = width_in(tree, child, w, ax)
        if (ay == ALIGN_FILL) then
            height = min(room(2), most(tree, child, 2))
        else
            height = min(room(2), tree%layout%fit(child))
        end if
        pos = [x, y] + tree%layout%margin(1:2, child)
        if (ax == ALIGN_CENTER) pos(1) = pos(1) + 0.5_c_float * (room(1) - width)
        if (ax == ALIGN_END) pos(1) = pos(1) + room(1) - width
        if (ay == ALIGN_CENTER) pos(2) = pos(2) + 0.5_c_float * (room(2) - height)
        if (ay == ALIGN_END) pos(2) = pos(2) + room(2) - height
        tree%rect(:, child) = [pos, width, height]
    end subroutine

    subroutine arrange_run(tree, s, first, last, axis, box)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s, first, last, axis
        real(c_float), intent(in) :: box(4)
        integer :: child, count, ax, ay
        real(c_float) :: room, extra, cursor, gap, span
        room = box(axis + 2)
        count = 0
        child = first
        do while (child /= last)
            if (.not. tree%layout%hidden(child)) then
                if (count > 0) room = room - tree%layout%gap(axis, s)
                room = room - margins(tree, child, axis)
                tree%layout%run(child) = tree%layout%want(axis, child)
                if (axis == 2) tree%layout%run(child) = tree%layout%fit(child)
                count = count + 1
            end if
            child = tree%next_sibling(child)
        end do
        call share(tree, first, last, axis, room, extra)
        cursor = box(axis)
        gap = tree%layout%gap(axis, s)
        select case (tree%layout%justify(s))
        case (ALIGN_CENTER)
            cursor = cursor + 0.5_c_float * extra
        case (ALIGN_END)
            cursor = cursor + extra
        case (4)
            if (count > 1) gap = gap + extra / real(count - 1, c_float)
        end select
        child = first
        do while (child /= last)
            if (.not. tree%layout%hidden(child)) then
                span = tree%layout%run(child) + margins(tree, child, axis)
                ax = alignment(tree, child, 1, tree%layout%cross(s))
                ay = alignment(tree, child, 2, tree%layout%cross(s))
                if (axis == 1) then
                    call place_in(tree, child, cursor, box(2), span, box(4), ALIGN_FILL, ay)
                else
                    call place_in(tree, child, box(1), cursor, box(3), span, ax, ALIGN_FILL)
                end if
                cursor = cursor + span + gap
            end if
            child = tree%next_sibling(child)
        end do
    end subroutine

    subroutine arrange(tree, s)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        integer :: child, first, last, row, j, axis, ax, ay, count
        real(c_float) :: box(4), cell(4), tall, wide, used, h, w
        associate (l => tree%layout)
            if (l%mode(s) == LAYOUT_FREE) return
            box(1:2) = tree%rect(1:2, s) + l%padding(1:2, s)
            box(3:4) = max(0.0_c_float, tree%rect(3:4, s) - l%padding(1:2, s) - l%padding(3:4, s))
            cell = box
            child = tree%first_child(s)
            if (l%mode(s) == LAYOUT_LINE) then
                axis = l%direction(s)
                if (.not. l%wrap(s)) then
                    call arrange_run(tree, s, child, 0, axis, box)
                    return
                end if
                first = child
                do while (first /= 0)
                    last = first
                    tall = 0
                    used = 0
                    count = 0
                    row = l%row(first)
                    do while (last /= 0)
                        if (.not. l%hidden(last)) then
                            if (axis == 1) then
                                if (count > 0 .and. l%row(last) /= row) exit
                                row = l%row(last)
                                tall = max(tall, l%fit(last) + margins(tree, last, 2))
                            else
                                h = l%fit(last) + margins(tree, last, 2)
                                if (count > 0) then
                                    if (used + l%gap(2, s) + h > box(4)) exit
                                    used = used + l%gap(2, s)
                                end if
                                used = used + h
                                tall = max(tall, l%widths(last) + margins(tree, last, 1))
                            end if
                            count = count + 1
                        end if
                        last = tree%next_sibling(last)
                    end do
                    cell(5 - axis) = tall
                    call arrange_run(tree, s, first, last, axis, cell)
                    cell(3 - axis) = cell(3 - axis) + tall + l%gap(3 - axis, s)
                    first = last
                end do
                return
            end if
            if (l%mode(s) == LAYOUT_GRID) then
                first = child
                do while (first /= 0)
                    last = first
                    tall = 0
                    count = 0
                    do while (last /= 0)
                        if (.not. l%hidden(last)) then
                            if (count == size(l%columns(s)%kind)) exit
                            tall = max(tall, l%fit(last) + margins(tree, last, 2))
                            count = count + 1
                        end if
                        last = tree%next_sibling(last)
                    end do
                    child = first
                    j = 0
                    cell(1) = box(1)
                    do while (child /= last)
                        if (.not. l%hidden(child)) then
                            j = j + 1
                            wide = l%columns(s)%width(j)
                            call place_in(tree, child, cell(1), cell(2), wide, tall, &
                                alignment(tree, child, 1, ALIGN_FILL), alignment(tree, child, 2, ALIGN_FILL))
                            cell(1) = cell(1) + wide + l%gap(1, s)
                        end if
                        child = tree%next_sibling(child)
                    end do
                    cell(2) = cell(2) + tall + l%gap(2, s)
                    first = last
                end do
                return
            end if
            l%content(:, s) = tree%rect(3:4, s)
            do while (child /= 0)
                if (.not. l%hidden(child)) then
                    cell = box
                    ax = alignment(tree, child, 1, ALIGN_FILL)
                    ay = alignment(tree, child, 2, ALIGN_FILL)
                    if (l%mode(s) == LAYOUT_ANCHOR) then
                        ax = alignment(tree, child, 1, ALIGN_START)
                        ay = alignment(tree, child, 2, ALIGN_START)
                        w = width_in(tree, child, box(3), ax)
                        h = min(max(0.0_c_float, box(4) - margins(tree, child, 2)), l%fit(child))
                        if (ay == ALIGN_FILL) h = min(max(0.0_c_float, box(4) - margins(tree, child, 2)), most(tree, child, 2))
                        tree%rect(1:2, child) = box(1:2) + l%margin(1:2, child) + l%anchor(:, child) * &
                            (box(3:4) - [margins(tree, child, 1), margins(tree, child, 2)] - [w, h]) + l%offset(:, child)
                        tree%rect(3:4, child) = [w, h]
                    else
                        if (l%mode(s) == LAYOUT_SCROLL) then
                            cell(3) = max(cell(3), l%want(1, child) + margins(tree, child, 1))
                            cell(4) = max(cell(4), l%fit(child) + margins(tree, child, 2))
                            l%content(:, s) = max(l%content(:, s), cell(3:4) + l%padding(1:2, s) + l%padding(3:4, s))
                        end if
                        call place_in(tree, child, cell(1), cell(2), cell(3), cell(4), ax, ay)
                    end if
                end if
                child = tree%next_sibling(child)
            end do
            if (l%mode(s) == LAYOUT_SCROLL) l%scroll(:, s) = &
                max(0.0_c_float, min(l%requested_scroll(:, s), l%content(:, s) - tree%rect(3:4, s)))
        end associate
    end subroutine

    subroutine layout_update(tree, faces)
        type(element_store), intent(inout) :: tree
        type(type_face), intent(in) :: faces(:)
        integer :: i, s, p, first, last, j, k, sub_last
        call tree%preorder()
        tree%layout%changed_count = 0
        tree%layout%visited = 0
        if (.not. tree%layout%dirty) return
        i = 1
        do while (i <= tree%count)
            s = tree%order(i)
            if (tree%layout%pending(s)) then
                first = i
                last = tree%subtree_end(s)
                tree%layout%changed_count = tree%layout%changed_count + 1
                tree%layout%changed_first(tree%layout%changed_count) = first
                tree%layout%changed_last(tree%layout%changed_count) = last
                tree%layout%visited = tree%layout%visited + last - first + 1
                do j = last, first, -1
                    call measure(tree, tree%order(j), faces)
                end do
                tree%layout%widths(s) = tree%rect(3, s)
                do j = first, last
                    call widths(tree, tree%order(j))
                end do
                do j = last, first, -1
                    call fit_height(tree, tree%order(j), faces)
                end do
                do j = first, last
                    p = tree%order(j)
                    ! Ein Spaltenumbruch legt seine Spalten zunächst nach natürlichen Breiten fest.
                    ! Das anschließende Querfüllen kann ein Kind verbreitern: dessen inneres Layout
                    ! und Text müssen die tatsächlich zugeteilte Breite bekommen. Die Spaltenzuordnung
                    ! bleibt stabil; breiterer Text darf dabei freie Höhe innerhalb seiner Zelle lassen.
                    if (tree%layout%widths(p) /= tree%rect(3, p)) then
                        tree%layout%widths(p) = tree%rect(3, p)
                        sub_last = tree%subtree_end(p)
                        do k = j, sub_last
                            call widths(tree, tree%order(k))
                        end do
                        do k = sub_last, j, -1
                            call fit_height(tree, tree%order(k), faces)
                        end do
                    end if
                    tree%layout%active(p) = tree%layout%enabled(p)
                    if (tree%parent(p) /= 0) tree%layout%active(p) = &
                        tree%layout%active(p) .or. tree%layout%active(tree%parent(p))
                    tree%layout%shown(p) = .not. tree%layout%hidden(p)
                    if (tree%parent(p) /= 0) tree%layout%shown(p) = &
                        tree%layout%shown(p) .and. tree%layout%shown(tree%parent(p))
                    if (tree%layout%shown(p)) call arrange(tree, p)
                    tree%layout%pending(p) = .false.
                    tree%layout%path(p) = .false.
                end do
                i = last + 1
            else if (tree%layout%path(s)) then
                tree%layout%path(s) = .false.
                i = i + 1
            else
                i = tree%subtree_end(s) + 1
            end if
        end do
        tree%layout%dirty = .false.
        ! Ein Layoutlauf verschiebt Rechtecke und Sichtbarkeit: Fokus und Zeiger bereiten beim nächsten Leser neu vor.
        if (tree%layout%visited > 0) call tree%note_change()
    end subroutine

    ! Absoluter Versatz und Schnitt aller Rollbereiche. Die Kette läuft von innen nach außen;
    ! der Ausschnitt eines inneren Bereichs bewegt sich nur mit dessen Vorfahren.
    subroutine layout_transform(tree, scroll, offset, clip)
        type(element_store), intent(in) :: tree
        integer, intent(in) :: scroll
        real(c_float), intent(out) :: offset(2), clip(4)
        integer :: s
        real(c_float) :: r(4), shift(2)
        offset = 0
        clip = [ -LAYOUT_INFINITY, -LAYOUT_INFINITY, LAYOUT_INFINITY, LAYOUT_INFINITY]
        s = scroll
        do while (s /= 0)
            shift = tree%layout%scroll(:, s)
            offset = offset - shift
            clip = clip - [shift, shift]
            r = [tree%rect(1:2, s), tree%rect(1:2, s) + tree%rect(3:4, s)]
            clip(1:2) = max(clip(1:2), r(1:2))
            clip(3:4) = min(clip(3:4), r(3:4))
            s = tree%layout%scroll_parent(s)
        end do
        clip(3:4) = max(clip(1:2), clip(3:4))
    end subroutine
end module
