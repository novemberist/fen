! Area: gui
! Modultest des Zellrasters (src/scene/ui_cells_data.f90, src/render/ui_draw.f90) ohne GPU: Gittermaße, sichtbarer
! Bereich, Treffer (Zeile, Spalte, Zeichen) mit Versatz, verschiedenen Spaltenbreiten, ausgeblendeten Spalten und einer
! höheren Zeile; Zahl der Exemplare nur für den sichtbaren Bereich; ein geänderter Bereich schreibt nur die betroffenen
! Exemplare; ein Bildlauf verschiebt den Abschnitt um genau eine Zeilenhöhe, ohne die Exemplare der bleibenden Zeilen
! neu zu schreiben.
program ui_cells_check
    use, intrinsic :: iso_c_binding, only: c_float, c_loc, c_null_ptr, c_ptr
    use :: elements, only: ELEMENT_CELLS
    use :: type_faces, only: type_face
    use :: ui_cells_data, only: cells_grid, cells_band, cells_hit, CELL_CHARS, CELL_BACKGROUND_INHERIT, CELL_BACKGROUND_NONE
    use :: ui_draw, only: ui_draw_list, STAT_REBUILT, STAT_PATCHED, STAT_SECTIONS
    use :: ui_layout, only: layout_transform
    use :: ui_shapes, only: UI_FLOATS, AT_FILL, AT_GEOMETRY
    implicit none

    type(ui_draw_list) :: list
    type(type_face) :: none(0)
    integer, target :: fake_textures(2)
    type(c_ptr) :: font_texture
    integer :: failures

    failures = 0
    font_texture = c_loc(fake_textures(1))

    call check_measure_and_band()
    call check_hit()
    call check_drawing()
    call check_patch()
    call check_scroll()
    call check_visible_only()
    call check_life()

    if (failures > 0) then
        print '(a, i0, a)', "ui_cells_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "ui_cells_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    ! Ein Gitter für die reinen Abfragen: 4 Spalten [2 3 1 4] Zeichen mit Abständen [1 0 2 0], Spalte 2 ausgeblendet,
    ! 5 Zeilen mit Höhen [0 40 0 0 0] (Zeilenhöhe 20, also 20 + 40 + 20 + 20 + 20). Vorschub 10.
    subroutine configure_sample(grid)
        type(cells_grid), intent(inout) :: grid
        integer :: i

        grid%alive = .true.
        grid%columns = 4
        grid%rows = 5
        allocate (grid%code(CELL_CHARS, 20), grid%fore(20), grid%back(20))
        allocate (grid%row_back(5), grid%hidden(4), grid%column_chars(4), grid%column_gap(4), grid%row_height(5))
        grid%code = 0
        grid%fore = 0
        grid%back = CELL_BACKGROUND_INHERIT
        grid%row_back = CELL_BACKGROUND_NONE
        grid%hidden = [0, 1, 0, 0]
        grid%column_chars = [2.0, 3.0, 1.0, 4.0]
        grid%column_gap = [1.0, 0.0, 2.0, 0.0]
        grid%row_height = [0.0, 40.0, 0.0, 0.0, 0.0]
        grid%advance = 10.0
        grid%line_height = 20.0
        grid%content_w = 100.0
        grid%content_h = 120.0
        grid%scroll_x = 0.0
        grid%scroll_y = 0.0
        do i = 1, 20
            grid%code(1, i) = 64 + i
            grid%code(2, i) = 100 + i
        end do
    end subroutine configure_sample

    subroutine release_sample(grid)
        type(cells_grid), intent(inout) :: grid
        if (associated(grid%code)) deallocate (grid%code)
        if (associated(grid%fore)) deallocate (grid%fore)
        if (associated(grid%back)) deallocate (grid%back)
        if (associated(grid%row_back)) deallocate (grid%row_back)
        if (associated(grid%hidden)) deallocate (grid%hidden)
        if (associated(grid%column_chars)) deallocate (grid%column_chars)
        if (associated(grid%column_gap)) deallocate (grid%column_gap)
        if (associated(grid%row_height)) deallocate (grid%row_height)
    end subroutine release_sample

    subroutine check_measure_and_band()
        type(cells_grid) :: grid
        integer :: r1, r2, c1, c2

        call configure_sample(grid)
        call check("Maße: Inhalt 100 x 120 (Spalte 2 ausgeblendet)", grid%content_w == 100.0 .and. grid%content_h == 120.0)
        call cells_band(grid, 60.0, 50.0, r1, r2, c1, c2)
        call check("Bereich: Zeilen 1 bis 2, Spalten 1 bis 3", r1 == 1 .and. r2 == 2 .and. c1 == 1 .and. c2 == 3)
        grid%scroll_y = 20.0
        call cells_band(grid, 60.0, 50.0, r1, r2, c1, c2)
        call check("Bereich mit Versatz: Zeilen 2 bis 3", r1 == 2 .and. r2 == 3)
        grid%scroll_y = 40.0
        call cells_band(grid, 60.0, 50.0, r1, r2, c1, c2)
        call check("Bereich mit Versatz: hoehere Zeile zaehlt ganz (2 bis 4)", r1 == 2 .and. r2 == 4)
        grid%scroll_y = 0.0
        call cells_band(grid, 0.0, 50.0, r1, r2, c1, c2)
        call check("Bereich: leere Flaeche ergibt nichts", r1 == 0 .and. c1 == 0)
        call release_sample(grid)
    end subroutine check_measure_and_band

    subroutine check_hit()
        type(cells_grid) :: grid
        integer :: row, column, code

        call configure_sample(grid)
        call cells_hit(grid, 5.0, 5.0, row, column, code)
        call check("Treffer: erste Zelle, erstes Zeichen", row == 1 .and. column == 1 .and. code == 65)
        call cells_hit(grid, 15.0, 5.0, row, column, code)
        call check("Treffer: zweites Zeichen derselben Zelle", row == 1 .and. column == 1 .and. code == 101)
        call cells_hit(grid, 25.0, 5.0, row, column, code)
        call check("Treffer: Abstand zwischen Spalten trifft nichts", column == -1)
        call cells_hit(grid, 35.0, 25.0, row, column, code)
        call check("Treffer: ausgeblendete Spalte uebersprungen, hoehere Zeile", row == 2 .and. column == 3)
        call cells_hit(grid, 65.0, 5.0, row, column, code)
        call check("Treffer: vierte Spalte, breite Spalte", row == 1 .and. column == 4)
        call cells_hit(grid, 5.0, 65.0, row, column, code)
        call check("Treffer: dritte Zeile nach der hoeheren", row == 3)
        grid%scroll_y = 20.0
        call cells_hit(grid, 5.0, 5.0, row, column, code)
        call check("Treffer mit Versatz: Zeile 2", row == 2)
        call cells_hit(grid, 5.0, 45.0, row, column, code)
        call check("Treffer mit Versatz: Zeile 3", row == 3)
        grid%scroll_x = 10.0
        call cells_hit(grid, 5.0, 5.0, row, column, code)
        call check("Treffer mit waagerechtem Versatz: Spalte 1, Zeichen 2", row == 2 .and. column == 1 .and. code == 105)
        call release_sample(grid)
    end subroutine check_hit

    ! Richtet ein Element mit Gitter in der Zeichenliste ein; liefert Elementplatz und Abschnitt.
    subroutine setup_element(columns, rows, width, height, slot, section)
        integer, intent(in) :: columns, rows
        real(c_float), intent(in) :: width, height
        integer, intent(out) :: slot, section
        integer :: handle, g, i

        call list%elements%init()
        handle = list%elements%create(-1, ELEMENT_CELLS, 0)
        slot = list%elements%resolve(handle)
        call check("Gitter angelegt", list%elements%cells%configure(slot, columns, rows, 0, 20.0))
        g = list%elements%cells%grid_of(slot)
        associate (grid => list%elements%cells%grids(g))
            grid%column_chars = 1.0
            grid%column_gap = 0.0
            grid%row_height = 0.0
            do i = 1, columns*rows
                grid%code(1, i) = 65 + mod(i, 26)
            end do
        end associate
        list%elements%layout%size(slot) = 20.0
        list%elements%layout%font(slot) = 0
        list%elements%rect(:, slot) = [0.0, 0.0, width, height]
        call list%elements%invalidate(slot)
        handle = list%create_cells(slot)
        list%elements%visual(slot) = handle
        section = list%cells_slot(handle)
        call list%sync_elements()
        call list%settle(none, font_texture)
    end subroutine setup_element

    ! Stellt die Beispielmaße am eingerichteten Gitter ein und nimmt danach neu auf.
    subroutine sample_geometry(slot)
        integer, intent(in) :: slot
        integer :: g

        g = list%elements%cells%grid_of(slot)
        associate (grid => list%elements%cells%grids(g))
            grid%hidden = [0, 1, 0, 0]
            grid%column_chars = [2.0, 3.0, 1.0, 4.0]
            grid%column_gap = [1.0, 0.0, 2.0, 0.0]
            grid%row_height = [0.0, 40.0, 0.0, 0.0, 0.0]
        end associate
        call list%elements%cells%geometry_changed(slot)
        call list%cells_update(list%elements%handle_of(slot))
        call list%settle(none, font_texture)
    end subroutine sample_geometry

    subroutine check_drawing()
        integer :: slot, section, start, room, count, runs
        real(c_float) :: values(UI_FLOATS)

        call list%clear()
        call setup_element(4, 5, 60.0, 50.0, slot, section)
        call sample_geometry(slot)
        call list%section_range(0, section, start, room, count, runs)
        call check("Zeichnen: nur sichtbare Zellen (2 x 2 x 4 + Flaeche)", count == 17)
        values = list%instance_values(start)
        call check("Zeichnen: Flaeche im Platz 0 unsichtbar", all(values(AT_GEOMETRY:AT_GEOMETRY + 3) == 0.0))
        values = list%instance_values(start + 2)
        call check("Zeichnen: erstes Zeichen an x 0, y 0, Zellbreite 10", values(AT_GEOMETRY) == 0.0 .and. &
                   values(AT_GEOMETRY + 1) == 0.0 .and. values(AT_GEOMETRY + 2) == 10.0 .and. &
                   values(AT_GEOMETRY + 3) == 20.0)
        call check("Zeichnen: ein Stueck mit der Schrift", runs == 1)
    end subroutine check_drawing

    subroutine check_patch()
        integer :: slot, section, start, room, count, runs, i, g
        real(c_float), allocatable :: before(:, :)
        real(c_float) :: values(UI_FLOATS)
        logical :: same, changed

        call list%clear()
        call setup_element(4, 5, 60.0, 50.0, slot, section)
        call sample_geometry(slot)
        call list%section_range(0, section, start, room, count, runs)
        allocate (before(UI_FLOATS, count))
        do i = 0, count - 1
            before(:, i + 1) = list%instance_values(start + i)
        end do
        g = list%elements%cells%grid_of(slot)
        associate (grid => list%elements%cells%grids(g))
            grid%code(1, 1) = 90
            grid%code(2, 1) = 89
        end associate
        call list%elements%cells%mark_range(slot, 1, 1, 1, 1)
        call list%cells_update(list%elements%handle_of(slot))
        call list%settle(none, font_texture)
        same = .true.
        changed = .false.
        do i = 0, count - 1
            values = list%instance_values(start + i)
            if (i >= 2 .and. i <= 4) then
                if (any(values /= before(:, i + 1))) changed = .true.
            else if (any(values /= before(:, i + 1))) then
                same = .false.
            end if
        end do
        call check("Aenderung: nur die Exemplare der Zelle geschrieben", same .and. changed)
        call check("Aenderung: kein Neuaufnehmen, ein Schreibvorgang", list%stat(STAT_REBUILT) == 0 .and. &
                   list%stat(STAT_PATCHED) == 1)
        ! Auch ein geänderter Hintergrund schreibt nur seinen Platz (1 + L).
        do i = 0, count - 1
            before(:, i + 1) = list%instance_values(start + i)
        end do
        list%elements%cells%grids(g)%back(1) = 5
        call list%elements%cells%mark_range(slot, 1, 1, 1, 1)
        call list%cells_update(list%elements%handle_of(slot))
        call list%settle(none, font_texture)
        values = list%instance_values(start + 1)
        call check("Hintergrund: Farbe der Palette am Platz der Zelle", &
                   all(abs(values(AT_FILL:AT_FILL + 3) - [0.85, 0.75, 0.10, 1.0]) < 1.0e-5))
        call check("Hintergrund: nur sein Exemplar geschrieben", &
                   any(list%instance_values(start + 1) /= before(:, 2)) .and. &
                   all(list%instance_values(start) == before(:, 1)))
        deallocate (before)
    end subroutine check_patch

    subroutine check_scroll()
        integer :: slot, section, start, room, count, runs, g, rebuilt
        real(c_float) :: offset(2), clip(4)
        real(c_float) :: values(UI_FLOATS), before_row2(UI_FLOATS)

        call list%clear()
        call setup_element(4, 5, 60.0, 50.0, slot, section)
        call sample_geometry(slot)
        call list%section_range(0, section, start, room, count, runs)
        values = list%instance_values(start + 2)
        call check("Bildlauf: erstes Zeichen bei y 0", values(AT_GEOMETRY + 1) == 0.0)
        ! Zeile 2 liegt im Ring auf Platz 1 (modulo(2-1, 2)); ihre Zelle L = 2 beginnt bei 1 + 4 * 2, ihr erstes
        ! Zeichen bei 1 + 4 * 2 + 1 = 10.
        before_row2 = list%instance_values(start + 10)
        call check("Bildlauf: Zeile 2 im Ringplatz bei y 20", before_row2(AT_GEOMETRY + 1) == 20.0)
        ! Weniger als eine Zeile: derselbe sichtbare Bereich, kein Neuschreiben.
        g = list%elements%cells%grid_of(slot)
        list%elements%cells%grids(g)%scroll_y = 5.0
        list%elements%layout%scroll(:, slot) = [0.0, 5.0]
        call list%cells_update(list%elements%handle_of(slot))
        call list%settle(none, font_texture)
        call check("Bildlauf innerhalb der Zeile: nichts neu aufgenommen", list%stat(STAT_REBUILT) == 0)
        call layout_transform(list%elements, slot, offset, clip)
        call check("Bildlauf innerhalb der Zeile: Versatz 5", offset(2) == -5.0)
        ! Genau eine Zeilenhöhe: Zeilen 2 bis 3, die Exemplare bleiben an ihren Inhaltsorten.
        list%elements%cells%grids(g)%scroll_y = 20.0
        list%elements%layout%scroll(:, slot) = [0.0, 20.0]
        call list%cells_update(list%elements%handle_of(slot))
        call list%settle(none, font_texture)
        call layout_transform(list%elements, slot, offset, clip)
        call check("Bildlauf um eine Zeile: Versatz genau eine Zeilenhöhe", offset(2) == -20.0)
        call list%section_range(0, section, start, room, count, runs)
        values = list%instance_values(start + 10)
        call check("Bildlauf um eine Zeile: Zeilen 2 bis 3, gleiche Zahl Exemplare", count == 17)
        call check("Bildlauf um eine Zeile: bleibende Zeile behaelt ihr Exemplar", &
                   all(values == before_row2) .and. values(AT_GEOMETRY + 1) == 20.0)
        values = list%instance_values(start + 2)
        call check("Bildlauf um eine Zeile: neue Zeile 3 im freien Ringplatz (y 60)", &
                   values(AT_GEOMETRY + 1) == 60.0)
        rebuilt = list%stat(STAT_REBUILT)
        call check("Bildlauf um eine Zeile: kein Neuaufnehmen, nur die neue Zeile", &
                   rebuilt == 0 .and. list%stat(STAT_PATCHED) == 1)
    end subroutine check_scroll

    subroutine check_visible_only()
        integer :: slot, section, start, room, count, runs, total

        call list%clear()
        call setup_element(8, 100, 80.0, 50.0, slot, section)
        call list%section_range(0, section, start, room, count, runs)
        total = 1 + 4 * 8 * 100
        call check("Sichtbarer Bereich: weit weniger als alle Zellen", count > 0 .and. count < total)
        call check("Sichtbarer Bereich: nur die Zeilen der Flaeche (3 x 8 x 4 + Flaeche)", count == 1 + 4 * 3 * 8)
    end subroutine check_visible_only

    subroutine check_life()
        integer :: slot, section, g

        call list%clear()
        call setup_element(2, 2, 20.0, 20.0, slot, section)
        g = list%elements%cells%grid_of(slot)
        call check("Lebensdauer: Gitter angelegt", g > 0 .and. list%elements%cells%count == 1)
        call list%remove_element(list%elements%handle_of(slot))
        call check("Lebensdauer: Element und Gitter entfernt", list%elements%cells%count == 0 .and. &
                   list%stat(STAT_SECTIONS) == 0)
    end subroutine check_life

end program ui_cells_check
