! Zeigerdaten ohne SDL: Eigenschaften je Platz, Ereignisse mit generationsgeprüften Kennungen.
module ui_pointer_data
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private
    integer, parameter, public :: UI_HIT = 1, UI_IGNORE = 2, UI_DISABLED = 4, UI_DRAG = 8, UI_DROP = 16, &
                                  UI_MODAL = 32, UI_WHEEL = 64, UI_CAPTURE = 128
    integer, parameter, public :: UI_HOVER = 1, UI_PRESSED = 2, UI_DRAG_OVER = 4
    ! Vom Skript gesetzt und über Schritte erhalten; FOCUSED (8) und FOCUS_WITHIN (16) stehen in ui_focus_data.
    integer, parameter, public :: UI_SELECTED = 32
    integer, parameter, public :: UI_ENTER = 1, UI_LEAVE = 2, UI_PRESS = 3, UI_RELEASE = 4, UI_CLICK = 5, &
        UI_DOUBLE_CLICK = 6, UI_DRAG_START = 7, UI_DRAG_MOVE = 8, UI_DRAG_END = 9, UI_DROP_EVENT = 10, &
        UI_WHEEL_EVENT = 11, UI_HOLD = 12, UI_CANCEL = 13
    integer, parameter, public :: UI_MOUSE_MASK = 1, UI_KEY_MASK = 2, UI_TEXT_MASK = 4, UI_WHEEL_MASK = 8
    integer, parameter, public :: UI_BUTTONS = 5, UI_EVENT_CAPACITY = 256
    type, public :: pointer_event
        integer :: kind = 0, target = -1, related = -1, button = 0
        real(c_float) :: point(2) = 0, motion(2) = 0, wheel(2) = 0
        integer :: key = 0, mods = 0
    end type
    type, public :: pointer_arrays
        integer, allocatable :: flags(:), state(:), cursor(:)
        logical, allocatable :: available(:), hittable(:)
        real(c_float), allocatable :: visible_rect(:, :), bounds(:, :)
        type(pointer_event) :: events(UI_EVENT_CAPACITY)
        integer :: event_count = 0, overflow = 0, consumed = 0, modal = 0, hover = -1, shape = 0
        integer :: pressed(UI_BUTTONS) = -1, captured(UI_BUTTONS) = -1, clicks(UI_BUTTONS) = 0
        integer :: last_click(UI_BUTTONS) = -1, age(UI_BUTTONS) = 31
        real(c_float) :: travel(2, UI_BUTTONS) = 0, press_point(2, UI_BUTTONS) = 0
        real(c_float) :: last_point(2, UI_BUTTONS) = 0, previous(2) = 0
        logical :: dragging(UI_BUTTONS) = .false., down(UI_BUTTONS) = .false.
    contains
        procedure :: init
        procedure :: reset
    end type
contains
    subroutine init(self, n)
        class(pointer_arrays), intent(inout) :: self
        integer, intent(in) :: n
        allocate(self%flags(n), self%state(n), self%cursor(n), self%available(n), self%hittable(n))
        allocate(self%visible_rect(4, n), self%bounds(4, n))
        self%flags = 0
        self%state = 0
        self%cursor = 0
        self%available = .false.
        self%hittable = .false.
        self%visible_rect = 0
        self%bounds = 0
    end subroutine
    subroutine reset(self, s)
        class(pointer_arrays), intent(inout) :: self
        integer, intent(in) :: s
        self%flags(s) = 0
        self%state(s) = 0
        self%cursor(s) = 0
    end subroutine
end module
