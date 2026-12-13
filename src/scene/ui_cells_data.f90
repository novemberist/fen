! Zellraster ohne Grafik: je Element ein Gitter aus Spalten und Zeilen mit festen Adressen für LuaJIT
! (FFI) und Fortran. Je Zelle bis zu drei Zeichen (UTF-32), eine Vordergrundnummer und eine Hintergrundnummer in die
! Palette des Stils; Hintergrund auch je Zeile. Spalten tragen ihre Breite in Zeichen und einen Abstand, Zeilen ihre
! Höhe. Nur der sichtbare Bereich wird gezeichnet (ui_draw.f90); Bildlauf ist ein Versatz des Zeichenabschnitts und
! schreibt keine Exemplare neu.
!
! Keine Anwendungslogik: Beschriftungen, Farben nach Zustand und eine erhöhte Cursorzeile bleiben beim Skript; eine
! höhere Zeile ist hier nur ein Wert im Feld row_height. Die Felder eines Gitters entstehen einmal bei configure und
! wechseln ihren Speicher danach nie (Regel für Skript-Zeiger).
module ui_cells_data
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    implicit none
    private

    public :: cells_store, cells_grid, cells_band, cells_hit, CELL_CHARS, CELLS_MAX_COLUMNS, CELLS_MAX_ROWS, &
              CELLS_MAX_CELLS, CELLS_GRIDS, CELL_BACKGROUND_INHERIT, CELL_BACKGROUND_NONE

    ! Zeichen je Zelle (UTF-32, 0: leer) und Grenzen eines Gitters.
    integer, parameter :: CELL_CHARS = 3
    integer, parameter :: CELLS_MAX_COLUMNS = 1024, CELLS_MAX_ROWS = 65536
    integer, parameter :: CELLS_MAX_CELLS = 1048576
    integer, parameter :: CELLS_GRIDS = 256
    ! back einer Zelle: -1 erbt den Zeilenhintergrund, -2 ausdrücklich keiner; 0 bis 16 sind Palettennummern.
    integer, parameter :: CELL_BACKGROUND_INHERIT = -1, CELL_BACKGROUND_NONE = -2

    type :: cells_grid
        logical :: alive = .false.
        integer :: columns = 0, rows = 0
        ! Je Zelle (Spalte 1 bis columns zeilenweise): code(1:CELL_CHARS, cell), vorne/hinten als Palettennummer.
        integer(c_int), pointer :: code(:, :) => null()
        integer(c_int), pointer :: fore(:) => null(), back(:) => null()
        ! Je Zeile: Hintergrundnummer (ab 0 Palettennummer, CELL_BACKGROUND_NONE: keiner).
        integer(c_int), pointer :: row_back(:) => null()
        ! Je Spalte: ausgeblendet (1) oder sichtbar (0); Breite in Zeichen, Abstand in Zeichen.
        integer(c_int), pointer :: hidden(:) => null()
        real(c_float), pointer :: column_chars(:) => null(), column_gap(:) => null()
        ! Je Zeile: Höhe in Einheiten der Oberfläche; 0 oder kleiner: Zeilenhöhe der Schrift (line_height).
        real(c_float), pointer :: row_height(:) => null()
        ! Bildlauf in Einheiten, auf den Inhalt geklemmt; der Zeichenabschnitt verschiebt damit seine Exemplare.
        real(c_float) :: scroll_x = 0.0_c_float, scroll_y = 0.0_c_float
        ! Maße der Festschrift (Vorschub und Zeilenhöhe) und Inhalt bei diesen Maßen.
        real(c_float) :: advance = 14.0_c_float, line_height = 28.0_c_float
        logical :: metrics_known = .false.
        real(c_float) :: content_w = 0.0_c_float, content_h = 0.0_c_float
        integer :: font = 0
        real(c_float) :: size = 28.0_c_float
        ! Elementfläche (aus dem Stil oder einer Farbe) hinter den Zellen zeichnen.
        logical :: background = .false.
        ! Alles neu aufnehmen; sonst gilt nur der geänderte Bereich.
        logical :: full_dirty = .true.
        integer :: first_row = 0, last_row = 0, first_column = 0, last_column = 0
    end type cells_grid

    ! Vorrat der Gitter und Zuordnung Elementplatz → Gitterplatz. Die Folge der Plätze ist fest; ein freier Platz wird
    ! zuerst vergeben (kleinste Nummer zuerst), damit Läufe wiederholbar sind.
    type :: cells_store
        type(cells_grid), allocatable :: grids(:)
        integer, allocatable :: of_slot(:)
        ! Dichte Liste der Elementplätze mit Gitter (für Maße, Zeichnen und Abfragen, ohne alle Elemente zu prüfen).
        integer, allocatable :: members(:)
        integer :: capacity = 0, used = 0, count = 0, member_count = 0
    contains
        procedure :: init => cells_init
        procedure :: reset => cells_reset
        procedure :: configure
        procedure :: grid_of
        procedure :: set_metrics
        procedure :: geometry_changed
        procedure :: mark_range
        procedure :: take_changes
        procedure :: set_scroll
        procedure :: touch_all
    end type cells_store

contains

    subroutine cells_init(self, n)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: n
        integer :: i

        if (self%capacity /= 0) return
        self%capacity = max(1, n)
        allocate (self%of_slot(self%capacity), self%members(self%capacity), self%grids(CELLS_GRIDS))
        self%of_slot = 0
        do i = 1, CELLS_GRIDS
            call drop_grid(self%grids(i))
        end do
        self%used = 0
        self%count = 0
        self%member_count = 0
    end subroutine cells_init

    ! Gibt das Gitter eines Elements frei (Entfernen, Weltleeren, Wiedervergabe des Platzes). Die Adressen der Felder
    ! gelten danach nicht mehr; ein Skript hat den Zeiger dann nicht mehr zu benutzen.
    subroutine cells_reset(self, slot)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        integer :: g

        if (slot < 1 .or. slot > self%capacity) return
        g = self%of_slot(slot)
        if (g == 0) return
        call drop_grid(self%grids(g))
        self%of_slot(slot) = 0
        call drop_member(self, slot)
        self%count = max(0, self%count - 1)
    end subroutine cells_reset

    subroutine drop_member(self, slot)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        integer :: i, at

        at = 0
        do i = 1, self%member_count
            if (self%members(i) == slot) then
                at = i
                exit
            end if
        end do
        if (at == 0) return
        self%members(at:self%member_count - 1) = self%members(at + 1:self%member_count)
        self%member_count = self%member_count - 1
    end subroutine drop_member

    subroutine drop_grid(grid)
        type(cells_grid), intent(inout) :: grid

        if (associated(grid%code)) deallocate (grid%code)
        if (associated(grid%fore)) deallocate (grid%fore)
        if (associated(grid%back)) deallocate (grid%back)
        if (associated(grid%row_back)) deallocate (grid%row_back)
        if (associated(grid%hidden)) deallocate (grid%hidden)
        if (associated(grid%column_chars)) deallocate (grid%column_chars)
        if (associated(grid%column_gap)) deallocate (grid%column_gap)
        if (associated(grid%row_height)) deallocate (grid%row_height)
        nullify (grid%code, grid%fore, grid%back, grid%row_back, grid%hidden, grid%column_chars, grid%column_gap, &
                 grid%row_height)
        grid%alive = .false.
        grid%columns = 0
        grid%rows = 0
        grid%scroll_x = 0.0_c_float
        grid%scroll_y = 0.0_c_float
        grid%content_w = 0.0_c_float
        grid%content_h = 0.0_c_float
        grid%background = .false.
        grid%metrics_known = .false.
        grid%full_dirty = .true.
        grid%first_row = 0
        grid%last_row = 0
        grid%first_column = 0
        grid%last_column = 0
    end subroutine drop_grid

    ! Legt das Gitter eines Elements an (einmal je Element; ein zweites Mal wird abgewiesen, weil die Adressen der
    ! Felder fest bleiben). Liefert wahr bei Erfolg.
    logical function configure(self, slot, columns, rows, font, size) result(ok)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot, columns, rows, font
        real(c_float), intent(in) :: size
        integer :: g, i

        ok = .false.
        if (slot < 1) return
        call self%init(max(slot, 1))
        if (slot > self%capacity) return
        if (self%of_slot(slot) /= 0) return
        if (columns < 1 .or. columns > CELLS_MAX_COLUMNS) return
        if (rows < 1 .or. rows > CELLS_MAX_ROWS) return
        if (columns > CELLS_MAX_CELLS / rows) return
        if (font < 0) return
        if (.not. (size > 0.0_c_float)) return
        if (size > 1.0e6_c_float) return
        ! Erster freier Platz in fester Folge.
        g = 0
        do i = 1, CELLS_GRIDS
            if (.not. self%grids(i)%alive) then
                g = i
                exit
            end if
        end do
        if (g == 0) return
        call drop_grid(self%grids(g))
        associate (grid => self%grids(g))
            grid%alive = .true.
            grid%columns = columns
            grid%rows = rows
            allocate (grid%code(CELL_CHARS, columns*rows), grid%fore(columns*rows), grid%back(columns*rows))
            allocate (grid%row_back(rows), grid%hidden(columns), grid%column_chars(columns), grid%column_gap(columns))
            allocate (grid%row_height(rows))
            grid%code = 0
            grid%fore = 0
            grid%back = CELL_BACKGROUND_INHERIT
            grid%row_back = CELL_BACKGROUND_NONE
            grid%hidden = 0
            grid%column_chars = 1.0_c_float
            grid%column_gap = 0.0_c_float
            grid%row_height = 0.0_c_float
            grid%font = font
            grid%size = size
            grid%metrics_known = .false.
            grid%full_dirty = .true.
            grid%first_row = 0
            grid%last_row = 0
            grid%first_column = 0
            grid%last_column = 0
            call measure(grid)
        end associate
        self%of_slot(slot) = g
        self%used = max(self%used, slot)
        self%count = self%count + 1
        self%member_count = self%member_count + 1
        self%members(self%member_count) = slot
        ok = .true.
    end function configure

    ! Gitterplatz eines Elementplatzes; 0, wenn das Element kein Gitter hat.
    pure integer function grid_of(self, slot) result(g)
        class(cells_store), intent(in) :: self
        integer, intent(in) :: slot

        g = 0
        if (slot < 1 .or. slot > self%capacity) return
        g = self%of_slot(slot)
    end function grid_of

    ! Maße der Festschrift (Vorschub und Zeilenhöhe) setzen; ändern sie sich, wird alles neu aufgenommen.
    subroutine set_metrics(self, slot, advance, line_height)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: advance, line_height
        integer :: g

        g = self%grid_of(slot)
        if (g == 0) return
        if (.not. (advance > 0.0_c_float .and. line_height > 0.0_c_float)) return
        if (self%grids(g)%advance == advance .and. self%grids(g)%line_height == line_height) return
        self%grids(g)%advance = advance
        self%grids(g)%line_height = line_height
        call measure(self%grids(g))
        self%grids(g)%full_dirty = .true.
    end subroutine set_metrics

    ! Spaltenbreiten, Abstände, Zeilenhöhen oder ausgeblendete Spalten haben sich geändert: Inhalt neu rechnen.
    subroutine geometry_changed(self, slot)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        integer :: g

        g = self%grid_of(slot)
        if (g == 0) return
        call measure(self%grids(g))
        self%grids(g)%full_dirty = .true.
    end subroutine geometry_changed

    subroutine measure(grid)
        type(cells_grid), intent(inout) :: grid
        real(c_float) :: x, y, h
        integer :: column, row

        x = 0.0_c_float
        do column = 1, grid%columns
            if (grid%hidden(column) /= 0) cycle
            x = x + max(grid%column_chars(column), 0.0_c_float) * grid%advance
            x = x + max(grid%column_gap(column), 0.0_c_float) * grid%advance
        end do
        grid%content_w = x
        y = 0.0_c_float
        do row = 1, grid%rows
            h = grid%row_height(row)
            if (h <= 0.0_c_float) h = grid%line_height
            y = y + h
        end do
        grid%content_h = y
        if (grid%scroll_x > max(0.0_c_float, grid%content_w)) grid%scroll_x = max(0.0_c_float, grid%content_w)
        if (grid%scroll_y > max(0.0_c_float, grid%content_h)) grid%scroll_y = max(0.0_c_float, grid%content_h)
    end subroutine measure

    ! Meldet einen geänderten Bereich (1-basiert, einschließlich); 0 heißt: nichts geändert.
    subroutine mark_range(self, slot, first_row, last_row, first_column, last_column)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot, first_row, last_row, first_column, last_column
        integer :: g

        g = self%grid_of(slot)
        if (g == 0) return
        associate (grid => self%grids(g))
            if (first_row < 1 .or. last_row > grid%rows .or. first_row > last_row) return
            if (first_column < 1 .or. last_column > grid%columns .or. first_column > last_column) return
            if (grid%first_row == 0) then
                grid%first_row = first_row
                grid%last_row = last_row
                grid%first_column = first_column
                grid%last_column = last_column
            else
                grid%first_row = min(grid%first_row, first_row)
                grid%last_row = max(grid%last_row, last_row)
                grid%first_column = min(grid%first_column, first_column)
                grid%last_column = max(grid%last_column, last_column)
            end if
        end associate
    end subroutine mark_range

    ! Nimmt den gemerkten Bereich zurück und liefert ihn; full_dirty sagt, ob alles neu muss.
    subroutine take_changes(self, slot, full_dirty, first_row, last_row, first_column, last_column)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        logical, intent(out) :: full_dirty
        integer, intent(out) :: first_row, last_row, first_column, last_column
        integer :: g

        full_dirty = .false.
        first_row = 0
        last_row = 0
        first_column = 0
        last_column = 0
        g = self%grid_of(slot)
        if (g == 0) return
        full_dirty = self%grids(g)%full_dirty
        first_row = self%grids(g)%first_row
        last_row = self%grids(g)%last_row
        first_column = self%grids(g)%first_column
        last_column = self%grids(g)%last_column
        self%grids(g)%full_dirty = .false.
        self%grids(g)%first_row = 0
        self%grids(g)%last_row = 0
        self%grids(g)%first_column = 0
        self%grids(g)%last_column = 0
    end subroutine take_changes

    ! Bildlauf setzen, auf den Inhalt minus Fläche geklemmt; liefert wahr, wenn sich der Versatz änderte.
    logical function set_scroll(self, slot, x, y, width, height) result(changed)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: x, y, width, height
        integer :: g
        real(c_float) :: sx, sy

        changed = .false.
        g = self%grid_of(slot)
        if (g == 0) return
        if (.not. all(abs([x, y, width, height]) <= 1.0e12_c_float)) return
        associate (grid => self%grids(g))
            sx = max(0.0_c_float, min(x, grid%content_w - max(width, 0.0_c_float)))
            sy = max(0.0_c_float, min(y, grid%content_h - max(height, 0.0_c_float)))
            if (sx == grid%scroll_x .and. sy == grid%scroll_y) return
            grid%scroll_x = sx
            grid%scroll_y = sy
            changed = .true.
        end associate
    end function set_scroll

    subroutine touch_all(self, slot)
        class(cells_store), intent(inout) :: self
        integer, intent(in) :: slot
        integer :: g

        g = self%grid_of(slot)
        if (g == 0) return
        self%grids(g)%full_dirty = .true.
    end subroutine touch_all

    ! Sichtbare Zeilen und Spalten im Rechteck der Fläche (view_w × view_h) beim jetzigen Versatz. Beide Bereiche sind
    ! zusammenhängend; 0 heißt leer. Ausgeblendete Spalten zählen nicht.
    pure subroutine cells_band(grid, view_w, view_h, first_row, last_row, first_column, last_column)
        type(cells_grid), intent(in) :: grid
        real(c_float), intent(in) :: view_w, view_h
        integer, intent(out) :: first_row, last_row, first_column, last_column
        real(c_float) :: y, h, x, w, view_bottom, view_right
        integer :: row, column

        first_row = 0
        last_row = 0
        first_column = 0
        last_column = 0
        if (.not. grid%alive) return
        if (view_w <= 0.0_c_float .or. view_h <= 0.0_c_float) return
        view_bottom = grid%scroll_y + view_h
        y = 0.0_c_float
        do row = 1, grid%rows
            h = grid%row_height(row)
            if (h <= 0.0_c_float) h = grid%line_height
            if (y + h > grid%scroll_y .and. y < view_bottom) then
                if (first_row == 0) first_row = row
                last_row = row
            else if (y >= view_bottom) then
                exit
            end if
            y = y + h
        end do
        view_right = grid%scroll_x + view_w
        x = 0.0_c_float
        do column = 1, grid%columns
            if (grid%hidden(column) /= 0) cycle
            w = max(grid%column_chars(column), 0.0_c_float) * grid%advance
            if (x + w > grid%scroll_x .and. x < view_right .and. w > 0.0_c_float) then
                if (first_column == 0) first_column = column
                last_column = column
            else if (x >= view_right) then
                exit
            end if
            x = x + w + max(grid%column_gap(column), 0.0_c_float) * grid%advance
        end do
    end subroutine cells_band

    ! Treffer an einem Punkt in Einheiten der Oberfläche, gemessen ab der sichtbaren linken oberen Ecke des Elements
    ! (also ohne den Versatz äußerer Rollbereiche). Liefert Zeile und Spalte ab 1 und das Zeichen unter dem Punkt;
    ! -1/-1/0 außerhalb, in einem Abstand oder auf einem leeren Zeichenplatz.
    pure subroutine cells_hit(grid, local_x, local_y, row, column, code)
        type(cells_grid), intent(in) :: grid
        real(c_float), intent(in) :: local_x, local_y
        integer, intent(out) :: row, column, code
        real(c_float) :: content_x, content_y, y, h, x, w, slot
        integer :: r, c, cell

        row = -1
        column = -1
        code = 0
        if (.not. grid%alive) return
        ! Punkt in Inhaltskoordinaten (Bildlauf addiert).
        content_x = local_x + grid%scroll_x
        content_y = local_y + grid%scroll_y
        if (content_x < 0.0_c_float .or. content_x >= grid%content_w) return
        if (content_y < 0.0_c_float .or. content_y >= grid%content_h) return
        y = 0.0_c_float
        do r = 1, grid%rows
            h = grid%row_height(r)
            if (h <= 0.0_c_float) h = grid%line_height
            if (content_y >= y .and. content_y < y + h) then
                row = r
                exit
            end if
            y = y + h
        end do
        if (row < 0) return
        x = 0.0_c_float
        do c = 1, grid%columns
            if (grid%hidden(c) /= 0) cycle
            w = max(grid%column_chars(c), 0.0_c_float) * grid%advance
            if (w > 0.0_c_float .and. content_x >= x .and. content_x < x + w) then
                column = c
                exit
            end if
            x = x + w + max(grid%column_gap(c), 0.0_c_float) * grid%advance
        end do
        if (column < 0) return
        cell = (row - 1) * grid%columns + column
        slot = floor((content_x - x) / grid%advance) + 1.0_c_float
        if (slot >= 1.0_c_float .and. slot <= min(real(CELL_CHARS, c_float), grid%column_chars(column))) then
            code = grid%code(int(slot), cell)
        end if
    end subroutine cells_hit

end module ui_cells_data
