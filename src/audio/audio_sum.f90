! Die Summe des Mischers: was nach allen Stimmen und der Musik noch mit dem ganzen Signal geschieht, bevor es ans
! Gerät und in den Mitschnitt geht. Zwei Stufen, beide ohne Wirkung und ohne Rechenzeit, solange niemand sie verlangt
! (die Ausgabe ist dann Bit für Bit die ohne dieses Modul):
!   Tiefpass   zweiter Ordnung nach Butterworth (12 dB je Oktave, keine Überhöhung an der Grenzfrequenz), gerechnet
!              als Zustandsfilter mit trapezförmiger Integration: Diese Form bleibt stabil, wenn sich die
!              Grenzfrequenz je Abtastwert ändert, und ihr Frequenzgang ist genau der des analogen Vorbilds mit
!              verzerrter Frequenzachse: |H(f)|² = 1 / (1 + (tan(π f / R) / tan(π fc / R))⁴) mit der Abtastrate R.
!              Die Grenzfrequenz gleitet in der verlangten Zeit zum Ziel, in gleichen Tonschritten (je Abtastwert
!              derselbe Faktor), nie schneller als in SHORTEST_SECONDS.
!   Dämpfung   ein Faktor zwischen 0 und 1, der in der verlangten Zeit geradlinig zum Ziel gleitet.
! Ein und Aus des Tiefpasses: „Aus“ heißt, dass das Filter nicht im Weg liegt. Dazwischen liegt ein Überblenden:
! Beim Einschalten beginnt das Filter ganz offen (LOWPASS_OPEN) mit leerem Gedächtnis, und über BLEND_FRAMES
! Abtastwerte geht die Ausgabe vom ungefilterten auf das gefilterte Signal über, während die Grenzfrequenz schon zum
! Ziel gleitet. Beim Ausschalten gleitet sie erst ganz auf, dann blendet die Ausgabe über BLEND_FRAMES zurück, und
! erst danach liegt das Filter nicht mehr im Weg. Beide Signale und das Mischverhältnis sind stetig, also knackt nichts.
module audio_sum
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    ! Gemeinsame Abtastrate; der Mischer verwendet dieselbe Konstante.
    use :: audio_rate, only: MIX_RATE
    implicit none
    private

    public :: sum_stage, voice_stage, lowpass_kernel, fade_kernel, lowpass_response

    ! Ganz offen: Von hier an gilt eine Grenzfrequenz als „kein Filter“. Unter der halben Abtastrate, damit der
    ! Tangens endlich bleibt.
    real(c_float), parameter, public :: LOWPASS_OPEN = 20000.0_c_float
    real(c_float), parameter, public :: LOWPASS_LOWEST = 20.0_c_float
    ! Kürzer gleitet nichts, auch wenn das Skript 0 verlangt: Ein Sprung der Grenzfrequenz oder der Dämpfung knackt.
    real(c_float), parameter, public :: SHORTEST_SECONDS = 0.02_c_float
    real(c_float), parameter, public :: LONGEST_SECONDS = 3600.0_c_float
    ! Dauer des Überblendens zwischen ungefiltert und gefiltert: 10 ms.
    integer, parameter, public :: BLEND_FRAMES = MIX_RATE / 100

    ! Dämpfung des Filters: 1/Q mit Q = 1/√2 (Butterworth).
    real(real64), parameter :: DAMPING = sqrt(2.0_real64)
    real(real64), parameter :: PI = 3.14159265358979323846_real64
    ! Kleiner wird das Gedächtnis des Filters nicht: Darunter gilt es als null, sonst rechnete es nach dem Verstummen
    ! lange mit Zahlen, die der Prozessor nur sehr langsam verarbeitet (Denormale).
    real(real64), parameter :: SILENT = 1.0e-25_real64

    ! Fester Zustand einer Stimme; die Summe ergänzt nur ihren wachsenden Arbeitsraum.
    type :: voice_stage
        ! Tiefpass. filtering: das Filter liegt im Weg. closing: Das Ziel ist „aus“.
        logical :: filtering = .false.
        logical :: closing = .false.
        real(real64) :: cutoff = real(LOWPASS_OPEN, real64)      ! Grenzfrequenz jetzt
        real(real64) :: goal = real(LOWPASS_OPEN, real64)        ! und wohin sie gleitet
        real(real64) :: ratio = 1.0_real64                        ! Faktor je Abtastwert auf dem Weg dorthin
        integer :: glide_left = 0                                 ! so viele Abtastwerte gleitet sie noch
        real(real64) :: factor = 0.0_real64                       ! tan(π cutoff / MIX_RATE)
        integer :: blend_at = 0                                   ! Anteil des Gefilterten in BLEND_FRAMES-teln
        real(real64) :: memory(2, 2) = 0.0_real64                 ! (Speicher, Kanal): das Gedächtnis des Filters
        ! Dämpfung.
        real(c_float) :: volume = 1.0_c_float, volume_goal = 1.0_c_float, volume_step = 0.0_c_float
        integer :: volume_left = 0
        real(c_float) :: volume_start = 1.0_c_float
        integer :: volume_at = 0
    contains
        procedure :: set_lowpass
        procedure :: lowpass_goal
        procedure :: set_volume
        procedure :: idle
        procedure :: process_voice
        procedure :: suspend
    end type voice_stage

    type, extends(voice_stage) :: sum_stage
        ! Nur die Ausgabe-Summe hält einen Arbeitsraum für beliebig lange Blöcke.
        real(real64), allocatable :: factors(:)
        real(c_float), allocatable :: blends(:)
    contains
        procedure :: process
    end type sum_stage

contains

    ! Zahl der Abtastwerte eines Übergangs von seconds Sekunden, in den Grenzen von oben.
    pure function glide_frames(seconds) result(frames)
        real(c_float), intent(in) :: seconds
        integer :: frames

        real(c_float) :: used

        ! Verschachtelt gefragt: Keine Zahl (NaN) fällt so auf die kürzeste Zeit.
        used = SHORTEST_SECONDS
        if (seconds > SHORTEST_SECONDS) used = min(seconds, LONGEST_SECONDS)
        frames = max(nint(used * real(MIX_RATE, c_float)), 1)
    end function glide_frames

    ! Verlangt eine Grenzfrequenz in Hertz, zu der der Tiefpass in seconds Sekunden gleitet. 0, weniger, LOWPASS_OPEN
    ! und mehr heißen „aus“: Das Filter gleitet auf und liegt danach nicht mehr im Weg.
    pure subroutine set_lowpass(self, cutoff, seconds)
        class(voice_stage), intent(inout) :: self
        real(c_float), intent(in) :: cutoff, seconds

        logical :: on

        on = .false.
        if (cutoff > 0.0_c_float) on = cutoff < LOWPASS_OPEN
        if (on) then
            if (.not. self%filtering) then
                self%filtering = .true.
                self%cutoff = real(LOWPASS_OPEN, real64)
                self%factor = tan(PI * self%cutoff / MIX_RATE)
                self%blend_at = 0
                self%memory = 0.0_real64
            end if
            self%closing = .false.
            self%goal = real(max(cutoff, LOWPASS_LOWEST), real64)
        else
            if (.not. self%filtering) return
            self%closing = .true.
            self%goal = real(LOWPASS_OPEN, real64)
        end if
        self%glide_left = 0
        if (self%goal /= self%cutoff) then
            self%glide_left = glide_frames(seconds)
            self%ratio = exp(log(self%goal / self%cutoff) / real(self%glide_left, real64))
        end if
    end subroutine set_lowpass

    ! Die Grenzfrequenz, die zuletzt verlangt wurde; 0, wenn der Tiefpass aus ist oder gerade ausgeht.
    pure function lowpass_goal(self) result(cutoff)
        class(voice_stage), intent(in) :: self
        real(c_float) :: cutoff

        cutoff = 0.0_c_float
        if (self%filtering .and. .not. self%closing) cutoff = real(self%goal, c_float)
    end function lowpass_goal

    ! Verlangt die Dämpfung volume (0 stumm bis 1 unverändert), zu der die Summe in seconds Sekunden gleitet.
    pure subroutine set_volume(self, volume, seconds)
        class(voice_stage), intent(inout) :: self
        real(c_float), intent(in) :: volume, seconds

        ! Keine Zahl (NaN) lässt alles, wie es ist.
        if (.not. volume >= 0.0_c_float) then
            if (.not. volume < 0.0_c_float) return
        end if
        self%volume_goal = min(max(volume, 0.0_c_float), 1.0_c_float)
        self%volume_left = 0
        self%volume_start = self%volume
        self%volume_at = 0
        if (self%volume_goal /= self%volume) then
            self%volume_left = glide_frames(seconds)
            self%volume_step = (self%volume_goal - self%volume) / real(self%volume_left, c_float)
        end if
    end subroutine set_volume

    ! Ob die Summe unberührt bleibt (dann ruft niemand process, und die Ausgabe ist Bit für Bit die des Mischers).
    pure function idle(self) result(untouched)
        class(voice_stage), intent(in) :: self
        logical :: untouched

        untouched = .not. self%filtering .and. self%volume_left == 0 .and. self%volume == 1.0_c_float
    end function idle

    ! Führt den Block samples (2, Abtastwerte) durch Tiefpass und Dämpfung und rückt deren Übergänge so weit vor.
    subroutine process(self, samples)
        class(sum_stage), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: samples(:, :)

        integer :: total, ramp

        total = size(samples, 2)
        if (total == 0) return
        if (self%filtering) then
            if (.not. allocated(self%factors)) allocate (self%factors(total), self%blends(total))
            if (size(self%factors) < total) then
                deallocate (self%factors, self%blends)
                allocate (self%factors(total), self%blends(total))
            end if
            ! Der Weg der Grenzfrequenz und des Überblendens über den Block. Den Tangens braucht es nur, solange die
            ! Grenzfrequenz gleitet.
            call prepare_filter(self, self%factors(:total), self%blends(:total))
            call lowpass_kernel(samples, self%factors(:total), self%blends(:total), self%memory)
            if (self%closing .and. self%glide_left == 0 .and. self%blend_at == 0) then
                ! Ganz auf und ganz zurückgeblendet: Die letzten Abtastwerte des Blocks waren schon ungefiltert.
                self%filtering = .false.
                self%closing = .false.
                self%memory = 0.0_real64
            end if
        end if

        if (self%volume_left > 0) then
            ramp = min(self%volume_left, total)
            call fade_kernel(samples(:, :ramp), self%volume + self%volume_step, self%volume_step)
            self%volume_left = self%volume_left - ramp
            if (self%volume_left == 0) then
                self%volume = self%volume_goal
            else
                self%volume = self%volume + self%volume_step * real(ramp, c_float)
            end if
            if (ramp < total .and. self%volume /= 1.0_c_float) call fade_kernel(samples(:, ramp + 1:), self%volume, 0.0_c_float)
        else if (self%volume /= 1.0_c_float) then
            call fade_kernel(samples, self%volume, 0.0_c_float)
        end if
    end subroutine process

    ! Gemeinsamer Weg der Grenzfrequenz für Summe und einzelne Stimmen.
    subroutine prepare_filter(self, factors, blends)
        class(voice_stage), intent(inout) :: self
        real(real64), contiguous, intent(out) :: factors(:)
        real(c_float), contiguous, intent(out) :: blends(:)
        integer :: i

        do i = 1, size(factors)
            if (self%glide_left > 0) then
                self%glide_left = self%glide_left - 1
                if (self%glide_left == 0) then
                    self%cutoff = self%goal
                else
                    self%cutoff = self%cutoff * self%ratio
                end if
                self%factor = tan(PI * self%cutoff / MIX_RATE)
            end if
            if (self%closing .and. self%glide_left == 0) then
                self%blend_at = max(self%blend_at - 1, 0)
            else
                self%blend_at = min(self%blend_at + 1, BLEND_FRAMES)
            end if
            factors(i) = self%factor
            blends(i) = real(self%blend_at, c_float) / real(BLEND_FRAMES, c_float)
        end do
    end subroutine prepare_filter

    ! Nur der Lesezeiger läuft stumm weiter. Übergänge stehen; kein alter Nachklang beim Wiederhören.
    ! Das erneute Überblenden beginnt bei null und wird vom Lautstärkeübergang der Stimme begleitet.
    pure subroutine suspend(self)
        class(voice_stage), intent(inout) :: self

        self%memory = 0.0_real64
        self%blend_at = 0
    end subroutine suspend

    ! Fester Arbeitsraum, unabhängig von der Blockgröße: keine Anlage je Block.
    ! Die Dämpfung rückt ausdrücklich je Abtastwert vor; Rundungen hängen dadurch nicht an Blockgrenzen.
    subroutine process_voice(self, samples)
        class(voice_stage), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: samples(:, :)
        integer, parameter :: CHUNK = 128
        real(real64) :: factors(CHUNK)
        real(c_float) :: blends(CHUNK)
        integer :: first, last, i

        do first = 1, size(samples, 2), CHUNK
            last = min(first + CHUNK - 1, size(samples, 2))
            if (self%filtering) then
                call prepare_filter(self, factors(:last - first + 1), blends(:last - first + 1))
                call lowpass_kernel(samples(:, first:last), factors(:last - first + 1), &
                                    blends(:last - first + 1), self%memory, preserve_dry=.true.)
                if (self%closing .and. self%glide_left == 0 .and. self%blend_at == 0) then
                    self%filtering = .false.
                    self%closing = .false.
                    self%memory = 0.0_real64
                end if
            end if
            do i = first, last
                if (self%volume_left > 0) then
                    self%volume_at = self%volume_at + 1
                    self%volume_left = self%volume_left - 1
                    if (self%volume_left == 0) then
                        self%volume = self%volume_goal
                    else
                        self%volume = self%volume_start + self%volume_step * real(self%volume_at, c_float)
                    end if
                end if
                if (self%volume /= 1.0_c_float) then
                    samples(1, i) = samples(1, i) * self%volume
                    samples(2, i) = samples(2, i) * self%volume
                end if
            end do
        end do
    end subroutine process_voice

    ! Der Tiefpass über einen Block: factor(i) ist tan(π fc / R) für den Abtastwert i, blend(i) der Anteil des
    ! Gefilterten an der Ausgabe (0: das Signal bleibt, 1: nur das Gefilterte). memory (Speicher, Kanal) trägt das
    ! Gedächtnis über die Blöcke. Jeder Abtastwert hängt am vorigen: eine einfache Schleife, beide Kanäle nebeneinander.
    pure subroutine lowpass_kernel(samples, factor, blend, memory, preserve_dry)
        real(c_float), contiguous, intent(inout) :: samples(:, :)
        real(real64), contiguous, intent(in) :: factor(:)
        real(c_float), contiguous, intent(in) :: blend(:)
        real(real64), intent(inout) :: memory(2, 2)
        ! Nur Stimmen: Bei Mischanteil null die Eingabe einschließlich negativer null nicht neu ausrechnen.
        logical, optional, intent(in) :: preserve_dry

        real(real64) :: first(2), second(2), a1, a2, a3, input(2), band(2), low(2), rest(2)
        integer :: i
        logical :: exact_dry

        exact_dry = .false.
        if (present(preserve_dry)) exact_dry = preserve_dry
        first = memory(1, :)
        second = memory(2, :)
        do i = 1, size(samples, 2)
            a1 = 1.0_real64 / (1.0_real64 + factor(i) * (factor(i) + DAMPING))
            a2 = factor(i) * a1
            a3 = factor(i) * a2
            input = real(samples(:, i), real64)
            rest = input - second
            band = a1 * first + a2 * rest
            low = second + a2 * first + a3 * rest
            first = 2.0_real64 * band - first
            second = 2.0_real64 * low - second
            first = merge(first, 0.0_real64, abs(first) >= SILENT)
            second = merge(second, 0.0_real64, abs(second) >= SILENT)
            if (.not. exact_dry .or. blend(i) > 0.0_c_float) then
                samples(:, i) = real(input + real(blend(i), real64) * (low - input), c_float)
            end if
        end do
        memory(1, :) = first
        memory(2, :) = second
    end subroutine lowpass_kernel

    ! Malnimmt mit einer Lautstärke, die bei gain beginnt und je Abtastwert um slope wächst.
    pure subroutine fade_kernel(samples, gain, slope)
        real(c_float), contiguous, intent(inout) :: samples(:, :)
        real(c_float), intent(in) :: gain, slope

        integer :: i

        do concurrent (i = 1:size(samples, 2))
            samples(1, i) = samples(1, i) * (gain + slope * real(i - 1, c_float))
            samples(2, i) = samples(2, i) * (gain + slope * real(i - 1, c_float))
        end do
    end subroutine fade_kernel

    ! Was der Tiefpass mit der Grenzfrequenz cutoff von einem Ton der Frequenz frequency übrig lässt (Faktor der
    ! Amplitude, eingeschwungen): die Formel aus dem Kopf, für Prüfungen und Handbuch.
    pure function lowpass_response(frequency, cutoff) result(share)
        real(c_float), intent(in) :: frequency, cutoff
        real(c_float) :: share

        real(real64) :: warped

        warped = tan(PI * real(frequency, real64) / MIX_RATE) / tan(PI * real(cutoff, real64) / MIX_RATE)
        share = real(1.0_real64 / sqrt(1.0_real64 + warped**4), c_float)
    end function lowpass_response

end module audio_sum
