! Bearbeitungsstand je Element (Schreibmarke, Anker der Markierung, Vorschlag des IME) und die kleine Liste der
! Elemente, die ihn tragen. Ohne Grafik und ohne SDL: Der Zeichenweg liest hier nur, was er zeichnen soll.
! Marke und Anker sind Bytepositionen im UTF-8-Text des Elements (0 bis Länge), wie text_selection.fnl sie führt.
module ui_text_data
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private
    public :: text_edit_arrays

    ! Farbe der Marke und der Markierung, solange das Skript keine setzt.
    real(c_float), parameter, public :: DEFAULT_CARET_COLOR(4) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]
    real(c_float), parameter, public :: DEFAULT_SELECTION_COLOR(4) = [0.25_c_float, 0.45_c_float, 0.85_c_float, 0.45_c_float]

    type :: text_edit_arrays
        ! Bearbeitungsstand. editing: Das Element nimmt Text an und zeigt Marke und Markierung.
        logical, allocatable :: editing(:)
        integer, allocatable :: caret(:), anchor(:)
        ! Vorschlag des IME als Spanne im Text (Bytes, 0 bis Länge); length 0: keiner.
        integer, allocatable :: composition_start(:), composition_length(:)
        real(c_float), allocatable :: caret_color(:, :), selection_color(:, :)
        ! Blinken der Marke nach dem Schrittzähler; der Eingabeschritt setzt es.
        logical :: blink_on = .true.
        ! Dichte Liste der bearbeiteten Elemente (Plätze), damit der Zeichenweg nicht alle Plätze durchgeht.
        integer, allocatable :: slots(:), place(:)
        integer :: count = 0
    contains
        procedure :: init => text_edit_init
        procedure :: reset => text_edit_reset
        procedure :: add => text_edit_add
        procedure :: drop => text_edit_drop
    end type text_edit_arrays
contains
    subroutine text_edit_init(self, n)
        class(text_edit_arrays), intent(inout) :: self
        integer, intent(in) :: n
        integer :: i
        allocate (self%editing(n), self%caret(n), self%anchor(n))
        allocate (self%composition_start(n), self%composition_length(n))
        allocate (self%caret_color(4, n), self%selection_color(4, n))
        allocate (self%slots(n), self%place(n))
        self%place = 0
        self%count = 0
        do i = 1, n
            call self%reset(i)
        end do
    end subroutine

    ! Setzt den Platz zurück und nimmt ihn aus der Liste.
    subroutine text_edit_reset(self, s)
        class(text_edit_arrays), intent(inout) :: self
        integer, intent(in) :: s
        call self%drop(s)
        self%editing(s) = .false.
        self%caret(s) = 0
        self%anchor(s) = 0
        self%composition_start(s) = 0
        self%composition_length(s) = 0
        self%caret_color(:, s) = DEFAULT_CARET_COLOR
        self%selection_color(:, s) = DEFAULT_SELECTION_COLOR
    end subroutine

    subroutine text_edit_add(self, s)
        class(text_edit_arrays), intent(inout) :: self
        integer, intent(in) :: s
        if (s < 1 .or. s > size(self%place)) return
        if (self%place(s) /= 0) return
        self%count = self%count + 1
        self%slots(self%count) = s
        self%place(s) = self%count
    end subroutine

    ! Nimmt den Platz aus der Liste (letzter Eintrag rückt nach); O(1), Reihenfolge ist bedeutungslos.
    subroutine text_edit_drop(self, s)
        class(text_edit_arrays), intent(inout) :: self
        integer, intent(in) :: s
        integer :: p, moved
        if (s < 1 .or. s > size(self%place)) return
        p = self%place(s)
        if (p == 0) return
        moved = self%slots(self%count)
        self%slots(p) = moved
        self%place(moved) = p
        self%place(s) = 0
        self%count = self%count - 1
    end subroutine
end module ui_text_data
