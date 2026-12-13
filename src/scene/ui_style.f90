! Stile der Oberfläche auswerten: Welche Werte eines Stils gelten im Zustand eines Elements, und welche
! Elemente haben seit dem letzten Bild einen anderen Stilzustand. Reine Rechnung über die Arrays des Elementspeichers,
! ohne Grafik; die Zeichenliste (ui_draw.f90) baut daraus ihren Pinsel.
module ui_style
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements, only: element_store, ELEMENT_TEXT
    use :: ui_style_data
    use :: ui_pointer_data, only: UI_HOVER, UI_PRESSED, UI_DISABLED, UI_SELECTED
    use :: ui_focus_data, only: UI_FOCUSED, UI_FOCUS_VISIBLE
    implicit none
    private

    public :: style_effective, style_refresh, style_apply_layout, style_set_role, style_note_change

    ! Ein eigenes Bit für „deaktiviert“ in seen, damit der Vergleich beide Quellen (Zustand und Zeigereigenschaft) sieht.
    integer, parameter :: SEEN_DISABLED = 1024

contains

    ! Die Werte der Rolle im Zustand state (Bits aus ui_pointer_data) und disabled. Ein Zustand ohne eigene Angabe
    ! erbt; die Vorrangfolge ist normal < hover < selected < focused < pressed < disabled.
    function style_effective(store, role, state, disabled) result(values)
        type(style_store), intent(in) :: store
        integer, intent(in) :: role
        integer, intent(in) :: state
        logical, intent(in) :: disabled
        type(style_values) :: values

        if (role < 1 .or. role > store%count) return
        values = store%roles(role)%values(STYLE_NORMAL)
        if (iand(state, UI_HOVER) /= 0) call merge_values(values, store%roles(role)%values(STYLE_HOVER))
        if (iand(state, UI_SELECTED) /= 0) call merge_values(values, store%roles(role)%values(STYLE_SELECTED))
        ! Nur sichtbarer Fokus (Tastatur, Skript) zeichnet den Fokusrahmen; nach einem Mausdruck bleibt er aus
        ! (`:focus-visible`, UI_FOCUS_VISIBLE). Textfelder zeichnen ihren eigenen Rahmen davon unabhängig.
        if (iand(state, UI_FOCUSED) /= 0 .and. iand(state, UI_FOCUS_VISIBLE) /= 0) &
            call merge_values(values, store%roles(role)%values(STYLE_FOCUSED))
        if (iand(state, UI_PRESSED) /= 0) call merge_values(values, store%roles(role)%values(STYLE_PRESSED))
        if (disabled) call merge_values(values, store%roles(role)%values(STYLE_DISABLED))
    end function style_effective

    ! Übernimmt aus upper nur die Eigenschaften, die dieser Zustand ausdrücklich setzt.
    pure subroutine merge_values(values, upper)
        type(style_values), intent(inout) :: values
        type(style_values), intent(in) :: upper
        integer :: k

        if (upper%has_fill) then
            values%fill = upper%fill
            values%has_fill = .true.
        end if
        if (upper%has_border) then
            values%border = upper%border
            values%has_border = .true.
        end if
        if (upper%has_border_width) then
            values%border_width = upper%border_width
            values%has_border_width = .true.
        end if
        if (upper%has_radius) then
            values%radius = upper%radius
            values%has_radius = .true.
        end if
        if (upper%has_text) then
            values%text = upper%text
            values%has_text = .true.
        end if
        if (upper%has_padding) then
            values%padding = upper%padding
            values%has_padding = .true.
        end if
        if (upper%has_font) then
            values%font = upper%font
            values%has_font = .true.
        end if
        if (upper%has_size) then
            values%size = upper%size
            values%has_size = .true.
        end if
        if (upper%has_shadow) then
            values%shadow = upper%shadow
            values%has_shadow = .true.
        end if
        if (upper%has_shadow_color) then
            values%shadow_color = upper%shadow_color
            values%has_shadow_color = .true.
        end if
        if (upper%has_edge) then
            values%edge = upper%edge
            values%has_edge = .true.
        end if
        do k = 1, STYLE_DECO_COUNT
            if (upper%has_deco(k)) then
                values%deco(:, k) = upper%deco(:, k)
                values%has_deco(k) = .true.
            end if
        end do
    end subroutine merge_values

    ! Setzt die Rolle eines Elements und übernimmt ihre Layoutangaben (Padding, Schrift, Größe), soweit das Skript
    ! sie nicht selbst gesetzt hat. Liefert falsch bei unbekannter Rolle.
    logical function style_set_role(tree, s, role) result(ok)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s, role
        integer :: previous

        ok = .false.
        if (s < 1 .or. s > tree%used) return
        if (role < 1 .or. role > tree%styles%count) return
        previous = tree%style%role(s)
        if (previous == role) then
            ok = .true.
            return
        end if
        if (previous > 0 .and. tree%style%seen(s) >= 0) call tree%style%drop_member(s)
        tree%style%role(s) = role
        tree%style%seen(s) = -1
        call tree%style%add_member(s)
        tree%style%dirty(s) = .true.
        call style_apply_layout(tree, s)
        ok = .true.
    end function style_set_role

    ! Übernimmt Padding, Schrift und Größe des normalen Stils in die Layoutangaben, soweit sie dort noch nicht vom
    ! Skript stehen. Ein Themenwechsel ruft das erneut; ausdrückliche Angaben des Skripts bleiben.
    subroutine style_apply_layout(tree, s)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        integer :: role, bit

        role = tree%style%role(s)
        if (role < 1 .or. role > tree%styles%count) return
        if (tree%styles%roles(role)%values(STYLE_NORMAL)%has_padding) then
            bit = ibset(0, STYLE_PADDING)
            if (iand(tree%style%layout_set(s), bit) == 0) then
                tree%layout%padding(:, s) = tree%styles%roles(role)%values(STYLE_NORMAL)%padding
                call tree%invalidate(s)
            end if
        end if
        if (tree%styles%roles(role)%values(STYLE_NORMAL)%has_font) then
            bit = ibset(0, STYLE_FONT)
            if (iand(tree%style%layout_set(s), bit) == 0) then
                ! Ein Text auf einer anderen Schriftseite braucht seine Zeichen auch dort (Themenwechsel mit neuer
                ! Schrift-ID). Die Seiten hält text_overlay; es holt die Vormerkung nach dem Layout nach und rechnet
                ! das Layout neu, sobald Zeichen dazugekommen sind. Ohne Wechsel entsteht keine Vormerkung.
                if (tree%kind(s) == ELEMENT_TEXT) then
                    if (tree%layout%font(s) /= tree%styles%roles(role)%values(STYLE_NORMAL)%font) &
                        call tree%style%note_font_change(s)
                end if
                tree%layout%font(s) = tree%styles%roles(role)%values(STYLE_NORMAL)%font
                tree%layout%text(s)%dirty = .true.
                call tree%invalidate(s)
            end if
        end if
        if (tree%styles%roles(role)%values(STYLE_NORMAL)%has_size) then
            bit = ibset(0, STYLE_SIZE)
            if (iand(tree%style%layout_set(s), bit) == 0) then
                tree%layout%size(s) = tree%styles%roles(role)%values(STYLE_NORMAL)%size
                tree%layout%text(s)%dirty = .true.
                call tree%invalidate(s)
            end if
        end if
    end subroutine style_apply_layout

    ! Vergleicht den Stilzustand aller Elemente mit Rolle mit dem zuletzt gezeichneten und merkt Änderungen vor.
    ! Läuft je Bild über die dichte Liste der gestylten Elemente; in Ruhe sind das nur Vergleiche.
    subroutine style_refresh(tree)
        type(element_store), intent(inout) :: tree
        integer :: i, s, relevant, flags

        if (tree%style%member_count == 0) return
        if (tree%style%version_seen /= tree%styles%version) then
            tree%style%version_seen = tree%styles%version
            do i = 1, tree%style%member_count
                s = tree%style%members(i)
                tree%style%dirty(s) = .true.
                call style_apply_layout(tree, s)
            end do
        end if
        do i = 1, tree%style%member_count
            s = tree%style%members(i)
            if (s < 1 .or. s > tree%used) cycle
            if (.not. tree%alive(s)) cycle
            flags = tree%pointer%flags(s)
            relevant = iand(tree%pointer%state(s), &
                            UI_HOVER + UI_PRESSED + UI_FOCUSED + UI_SELECTED + UI_FOCUS_VISIBLE)
            if (iand(flags, UI_DISABLED) /= 0) relevant = ior(relevant, SEEN_DISABLED)
            if (relevant == tree%style%seen(s)) cycle
            tree%style%seen(s) = relevant
            tree%style%dirty(s) = .true.
        end do
    end subroutine style_refresh

    ! Eine Änderung von außen (etwa selected über die API): Das Element wird beim nächsten Bild verglichen.
    subroutine style_note_change(tree, s)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s

        if (s < 1 .or. s > tree%used) return
        if (tree%style%role(s) > 0) tree%style%seen(s) = -1
    end subroutine style_note_change

end module ui_style
