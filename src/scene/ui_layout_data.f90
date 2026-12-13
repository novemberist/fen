! Layoutdaten je Platz; keine Objekte oder Rückrufe im Rechenweg. Texte/Spalten wachsen nur beim Setzen.
module ui_layout_data
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private
    public :: layout_arrays, layout_text, layout_columns
    integer, parameter, public :: LAYOUT_FREE = 0, LAYOUT_STACK = 1, LAYOUT_LINE = 2, LAYOUT_GRID = 3, &
                                  LAYOUT_ANCHOR = 4, LAYOUT_SCROLL = 5
    integer, parameter, public :: ALIGN_FILL = 0, ALIGN_START = 1, ALIGN_CENTER = 2, ALIGN_END = 3
    real(c_float), parameter, public :: LAYOUT_INFINITY = 1.0e20_c_float
    type :: layout_text
        character(:), allocatable :: source, shown
        ! map(k) ist die Byteposition im Quelltext (0 bis Länge) zur Grenze k im ausgegebenen Text (0 = davor,
        ! Länge = danach). Sie hält den Umbruch fest: gefaltete Leerzeichen und eingefügte Zeilenwechsel bilden
        ! mehrere Quellbytes auf eine Grenze ab. caret_x und index_at lesen sie.
        integer, allocatable :: map(:)
        real(c_float) :: width = -1, intrinsic(2) = 0, minimum = 0
        logical :: dirty = .true.
    end type
    type :: layout_columns
        ! Art: 0 fest, 1 passend, 2 wachsend.
        integer, allocatable :: kind(:)
        real(c_float), allocatable :: value(:), need(:), want(:), width(:)
    end type
    type :: layout_arrays
        integer, allocatable :: mode(:), direction(:), align(:, :), cross(:), justify(:), font(:), scroll_parent(:)
        ! Drehung eines Textelements um 90° (0 keine, 1 gegen den Uhrzeigersinn, 2 im Uhrzeigersinn).
        integer, allocatable :: rotation(:)
        logical, allocatable :: pending(:), path(:), wrap(:), hidden(:), shown(:), enabled(:), active(:), clip(:)
        real(c_float), allocatable :: fixed(:, :), minimum(:, :), maximum(:, :), grow(:), margin(:, :), padding(:, :)
        real(c_float), allocatable :: gap(:, :), anchor(:, :), offset(:, :), scroll(:, :), requested_scroll(:, :)
        real(c_float), allocatable :: content(:, :), size(:)
        real(c_float), allocatable :: need(:, :), want(:, :), fit(:), widths(:), extent(:), run(:), cross_size(:)
        integer, allocatable :: row(:), changed_first(:), changed_last(:)
        type(layout_text), allocatable :: text(:)
        type(layout_columns), allocatable :: columns(:)
        logical :: dirty = .false.
        integer :: changed_count = 0, visited = 0
    contains
        procedure :: init => layout_init
        procedure :: reset => layout_reset
    end type
contains
    subroutine layout_init(self, n)
        class(layout_arrays), intent(inout) :: self
        integer, intent(in) :: n
        integer :: i
        allocate(self%mode(n), self%direction(n), self%align(2, n), self%cross(n), self%justify(n), self%font(n), self%rotation(n))
        allocate(self%pending(n), self%path(n), self%wrap(n), self%hidden(n), self%shown(n), self%enabled(n), self%active(n))
        allocate(self%clip(n))
        allocate(self%fixed(2, n), self%minimum(2, n), self%maximum(2, n), self%grow(n), self%margin(4, n), self%padding(4, n))
        allocate(self%gap(2, n), self%anchor(2, n), self%offset(2, n), self%scroll(2, n), self%content(2, n), self%size(n))
        allocate(self%requested_scroll(2, n))
        allocate(self%need(2, n), self%want(2, n), self%fit(n), self%widths(n), self%extent(n), self%run(n), self%cross_size(n))
        allocate(self%row(n), self%changed_first(n), self%changed_last(n), self%scroll_parent(n), self%text(n), self%columns(n))
        do i = 1, n
            call self%reset(i)
        end do
    end subroutine
    subroutine layout_reset(self, s)
        class(layout_arrays), intent(inout) :: self
        integer, intent(in) :: s
        self%mode(s) = LAYOUT_FREE
        self%direction(s) = 1
        self%align(:, s) = -1
        self%cross(s) = ALIGN_FILL
        self%justify(s) = ALIGN_START
        self%font(s) = 0
        self%rotation(s) = 0
        self%pending(s) = .false.
        self%path(s) = .false.
        self%wrap(s) = .false.
        self%hidden(s) = .false.
        self%shown(s) = .true.
        self%enabled(s) = .false.
        self%active(s) = .false.
        self%clip(s) = .false.
        self%fixed(:, s) = -1
        self%minimum(:, s) = 0
        self%maximum(:, s) = LAYOUT_INFINITY
        self%grow(s) = 0
        self%margin(:, s) = 0
        self%padding(:, s) = 0
        self%gap(:, s) = 0
        self%anchor(:, s) = 0
        self%offset(:, s) = 0
        self%scroll(:, s) = 0
        self%requested_scroll(:, s) = 0
        self%content(:, s) = 0
        self%size(s) = 28
        self%need(:, s) = 0
        self%want(:, s) = 0
        self%fit(s) = 0
        self%widths(s) = 0
        self%extent(s) = 0
        self%run(s) = 0
        self%cross_size(s) = 0
        self%row(s) = 0
        self%scroll_parent(s) = 0
        self%text(s) = layout_text()
        self%columns(s) = layout_columns()
    end subroutine
end module
