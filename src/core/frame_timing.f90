! Sammelt Zeiten pro Frame und fasst sie zusammen (Median, 99,9-%-Perzentil, Maximum, verpasste Frames):
! mit tick die Dauer ganzer Frames, mit begin_section und end_section einen Abschnitt innerhalb des Frames.
module frame_timing
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none
    private

    public :: frame_timer

    integer, parameter :: MAX_SAMPLES = 200000

    type :: frame_timer
        private
        integer(int64), allocatable :: ticks(:)
        integer(int64) :: clock_rate = 1
        integer(int64) :: previous = 0
        integer(int64) :: section_start = 0
        integer(int64) :: latest = 0
        integer :: count = 0
    contains
        procedure :: start
        procedure :: tick
        procedure :: skip
        procedure :: begin_section
        procedure :: end_section
        procedure :: record
        procedure :: last_seconds
        procedure :: report
    end type frame_timer

contains

    subroutine start(self)
        class(frame_timer), intent(inout) :: self

        if (.not. allocated(self%ticks)) allocate (self%ticks(MAX_SAMPLES))
        self%count = 0
        call system_clock(self%previous, self%clock_rate)
    end subroutine start

    ! Am Ende jedes Frames aufrufen; liefert die Dauer des Frames in Sekunden.
    function tick(self) result(seconds)
        class(frame_timer), intent(inout) :: self
        real(real64) :: seconds

        integer(int64) :: now

        call system_clock(now)
        seconds = real(now - self%previous, real64) / real(self%clock_rate, real64)
        self%latest = now - self%previous
        if (self%count < MAX_SAMPLES) then
            self%count = self%count + 1
            self%ticks(self%count) = now - self%previous
        end if
        self%previous = now
    end function tick

    ! Lässt die Zeit seit dem letzten tick verfallen, ohne Messwert: nach Arbeit, die nicht zum Bild gehört (ein
    ! Bildschirmfoto mitten im Lauf).
    subroutine skip(self)
        class(frame_timer), intent(inout) :: self

        call system_clock(self%previous)
    end subroutine skip

    subroutine begin_section(self)
        class(frame_timer), intent(inout) :: self

        call system_clock(self%section_start)
    end subroutine begin_section

    ! Hält die Zeit seit begin_section als Messwert fest.
    subroutine end_section(self)
        class(frame_timer), intent(inout) :: self

        integer(int64) :: now

        call system_clock(now)
        self%latest = now - self%section_start
        if (self%count < MAX_SAMPLES) then
            self%count = self%count + 1
            self%ticks(self%count) = now - self%section_start
        end if
    end subroutine end_section

    ! Hält eine anderswo gemessene Dauer in Sekunden als Messwert fest.
    subroutine record(self, seconds)
        class(frame_timer), intent(inout) :: self
        real(real64), intent(in) :: seconds

        self%latest = nint(seconds * real(self%clock_rate, real64), int64)
        if (self%count < MAX_SAMPLES) then
            self%count = self%count + 1
            self%ticks(self%count) = self%latest
        end if
    end subroutine record

    ! Der zuletzt gemessene Wert (von tick oder end_section) in Sekunden.
    pure function last_seconds(self) result(seconds)
        class(frame_timer), intent(in) :: self
        real(real64) :: seconds

        seconds = real(self%latest, real64) / real(self%clock_rate, real64)
    end function last_seconds

    ! Gibt Median, 99,9-%-Perzentil und Maximum aus, mit count_missed auch die Zahl verpasster Frames.
    ! Als verpasst gilt ein Frame ab dem Anderthalbfachen des Medians (sinnvoll nur mit VSync).
    ! Die ersten skip Frames (Aufwärmphase) bleiben außen vor, sofern danach noch welche übrig sind.
    subroutine report(self, label, skip, count_missed)
        class(frame_timer), intent(in) :: self
        character(len=*), intent(in) :: label
        integer, intent(in) :: skip
        logical, intent(in) :: count_missed

        integer(int64), allocatable :: sorted(:)
        integer(int64) :: median
        integer :: first

        first = merge(skip + 1, 1, self%count > skip)
        if (self%count < first) return
        sorted = self%ticks(first:self%count)
        call sort(sorted)
        median = sorted((size(sorted) + 1) / 2)
        print '(2a, f0.3, a, f0.3, a, f0.3, a)', label, ": Median ", to_ms(median), " ms, 99,9 % ", &
            to_ms(sorted(max(1, nint(0.999 * size(sorted))))), " ms, Maximum ", to_ms(sorted(size(sorted))), " ms"
        if (count_missed) print '(2a, i0, a, i0)', label, ": verpasst ", count(sorted > 3 * median / 2), " von ", size(sorted)

    contains

        pure function to_ms(ticks) result(value)
            integer(int64), intent(in) :: ticks
            real(real64) :: value

            value = 1.0e3_real64 * real(ticks, real64) / real(self%clock_rate, real64)
        end function to_ms

    end subroutine report

    pure recursive subroutine sort(values)
        integer(int64), intent(inout) :: values(:)

        integer(int64) :: pivot, swap
        integer :: low, high

        if (size(values) < 2) return
        pivot = values((size(values) + 1) / 2)
        low = 1
        high = size(values)
        do while (low <= high)
            do while (values(low) < pivot)
                low = low + 1
            end do
            do while (values(high) > pivot)
                high = high - 1
            end do
            if (low <= high) then
                swap = values(low)
                values(low) = values(high)
                values(high) = swap
                low = low + 1
                high = high - 1
            end if
        end do
        call sort(values(:high))
        call sort(values(low:))
    end subroutine sort

end module frame_timing
