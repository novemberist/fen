! Verzögerte Pegel: kleine Energiesummen je Millisekunde, keine Tonkopie und keine Änderung der Mischung.
! Die wirkliche Verzögerung des Geräts ist nicht aus dem SDL-Eingangsvorrat bekannt; ausdrücklich einstellen.
module audio_levels
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: audio_rate, only: MIX_RATE
    implicit none
    private
    public :: level_history, set_level_delay, level_delay, level_epoch
    integer, parameter :: BIN_FRAMES = MIX_RATE / 1000
    integer, parameter :: HISTORY_BINS = 601 ! 500 ms Verzögerung + 100 ms Messfenster + ein angebrochener Abschnitt.
    integer :: delay_bins = 0
    integer(int64) :: level_epoch = 0_int64

    type :: level_history
        real(real64) :: energy(HISTORY_BINS) = 0.0_real64
        real(real64) :: pending = 0.0_real64
        integer :: partial = 0, head = 0, count = 0
        integer(int64) :: epoch = -1_int64
    contains
        procedure :: reset
        procedure :: push
        procedure :: silence
        procedure :: read => read_level
    end type level_history
contains
    subroutine set_level_delay(seconds)
        real(c_float), intent(in) :: seconds
        integer :: wanted

        wanted = 0
        if (ieee_is_finite(seconds)) then
            wanted = nint(min(max(seconds, 0.0_c_float), 0.5_c_float) * 1000.0_c_float)
        end if
        if (wanted == delay_bins) return
        delay_bins = wanted
        level_epoch = level_epoch + 1_int64
    end subroutine set_level_delay

    pure function level_delay() result(seconds)
        real(c_float) :: seconds
        seconds = real(delay_bins, c_float) / 1000.0_c_float
    end function level_delay

    subroutine reset(self)
        class(level_history), intent(inout) :: self
        self%energy = 0.0_real64
        self%pending = 0.0_real64
        self%partial = 0
        self%head = 0
        self%count = 0
        self%epoch = level_epoch
    end subroutine reset

    ! samples bleibt vor Lautstärke/Filter. Hinter dem Ende zählt Stille, Schleifen zählen auch über die Naht.
    subroutine push(self, samples, frames, cursor, loop)
        class(level_history), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: samples(:, :)
        integer, intent(in) :: frames, cursor
        logical, intent(in) :: loop
        integer :: i, at, source_frames, right
        real(real64) :: squares

        if (self%epoch /= level_epoch) call self%reset()
        source_frames = size(samples, 2)
        right = min(2, size(samples, 1))
        do i = 1, frames
            at = cursor + i
            if (loop .and. source_frames > 0) at = modulo(at - 1, max(source_frames, 1)) + 1
            squares = 0.0_real64
            if (at >= 1 .and. at <= source_frames) then
                squares = real(samples(1, at), real64)**2 + real(samples(right, at), real64)**2
            end if
            call add_energy(self, squares)
        end do
    end subroutine push

    subroutine silence(self, frames)
        class(level_history), intent(inout) :: self
        integer, intent(in) :: frames
        integer :: i
        if (self%epoch /= level_epoch) call self%reset()
        do i = 1, frames
            call add_energy(self, 0.0_real64)
        end do
    end subroutine silence

    subroutine add_energy(self, squares)
        class(level_history), intent(inout) :: self
        real(real64), intent(in) :: squares
        self%pending = self%pending + squares
        self%partial = self%partial + 1
        if (self%partial < BIN_FRAMES) return
        self%head = modulo(self%head, HISTORY_BINS) + 1
        self%energy(self%head) = self%pending
        self%count = min(self%count + 1, HISTORY_BINS)
        self%partial = 0
        self%pending = 0.0_real64
    end subroutine add_energy

    pure function read_level(self, seconds) result(effective)
        class(level_history), intent(in) :: self
        real(c_float), intent(in) :: seconds
        real(c_float) :: effective
        integer :: window, held, i, at
        real(real64) :: squares

        effective = 0.0_c_float
        if (self%epoch /= level_epoch) return
        window = 30
        if (ieee_is_finite(seconds)) window = nint(min(max(seconds, 0.001_c_float), 0.1_c_float) * 1000.0_c_float)
        held = min(window, max(self%count - delay_bins, 0))
        squares = 0.0_real64
        do i = 0, held - 1
            at = modulo(self%head - 1 - delay_bins - i, HISTORY_BINS) + 1
            squares = squares + self%energy(at)
        end do
        effective = real(sqrt(squares / real(2 * window * BIN_FRAMES, real64)), c_float)
    end function read_level
end module audio_levels
