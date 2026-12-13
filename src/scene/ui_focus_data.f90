! Fokusdaten im Elementspeicher; alle gespeicherten Ziele sind Kennungen mit Generation.
module ui_focus_data
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private
    integer, parameter, public :: UI_FOCUSABLE = 1, UI_FOCUS_SCOPE = 2, UI_TAKES_ARROWS = 4
    ! Das Fokusziel will auch die Wiederholung einer gehaltenen Taste und das Loslassen sehen.
    ! Ohne dieses Bit entstehen die Ereignisse 18 und 19 nie.
    integer, parameter, public :: UI_KEY_EVENTS = 8
    ! Das Fokusziel bekommt auch F1 bis F11 (SDL-Scancodes 58 bis 68) als `key`. Ohne dieses Bit gehören sie der
    ! Entwicklung und erreichen das Ziel nie.
    integer, parameter, public :: UI_FUNCTION_KEYS = 16
    ! Code-Hilfe (Skripteditor): Das Fokusziel nimmt Tab selbst (als `key` 43), statt den Fokus weiterzugeben. Der
    ! Skripteditor setzt es nur, solange seine Vorschlagsliste offen ist; Strg+Tab wechselt weiter den Bereich.
    integer, parameter, public :: UI_TAKES_TAB = 32
    integer, parameter, public :: UI_FOCUSED = 8, UI_FOCUS_WITHIN = 16
    ! Fokus kam über die Tastatur (oder ausdrücklich vom Skript), nicht über einen Mausdruck: Nur dann zeichnen die
    ! Stile ihren Fokusrahmen (`:focus-visible`); nach einem Mausklick bleibt er aus. Textfelder zeichnen ihren
    ! eigenen Rahmen unabhängig davon.
    integer, parameter, public :: UI_FOCUS_VISIBLE = 64
    integer, parameter, public :: UI_FOCUS_EVENT = 14, UI_BLUR_EVENT = 15, UI_KEY_EVENT = 16, UI_SHORTCUT_EVENT = 17
    integer, parameter, public :: UI_KEY_REPEAT_EVENT = 18, UI_KEY_UP_EVENT = 19
    integer, parameter, public :: UI_LEFT = 1, UI_RIGHT = 2, UI_UP = 3, UI_DOWN = 4
    type, public :: focus_arrays
        integer, allocatable :: flags(:), neighbors(:, :), scope(:), remembered(:)
        integer, allocatable :: stack(:), saved_focus(:), saved_scope(:)
        logical, allocatable :: automatic(:), visible(:)
        integer :: current = -1, active = -1, stack_count = 0
        ! Fokus freigegeben, Bereich behalten (focus_release): focus_prepare sucht dann kein neues Ziel.
        logical :: scope_only = .false.
        integer :: repeat_direction = 0, repeat_age = 0, delay = 24, interval = 6
        real(c_float) :: threshold = 0.5_c_float
    contains
        procedure :: init
        procedure :: reset
    end type
contains
    subroutine init(self, n)
        class(focus_arrays), intent(inout) :: self
        integer, intent(in) :: n
        allocate(self%flags(n), self%neighbors(4, n), self%scope(n), self%remembered(n))
        allocate(self%stack(n), self%saved_focus(n), self%saved_scope(n), self%automatic(n), self%visible(n))
        self%flags = 0
        self%neighbors = -1
        self%scope = 0
        self%remembered = -1
        self%visible = .true.
    end subroutine
    subroutine reset(self, s)
        class(focus_arrays), intent(inout) :: self
        integer, intent(in) :: s
        self%flags(s) = 0
        self%neighbors(:, s) = -1
        self%scope(s) = 0
        self%remembered(s) = -1
        self%visible(s) = .true.
    end subroutine
end module
