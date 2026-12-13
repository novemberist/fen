! Kurze prozedurale Klänge: feste Rechenfolge, lokaler Zufall, Mono in der Rate des Mischers.
! Filter, Phase und farbiges Rauschen hängen von der vorigen Probe ab, deshalb bewusst seriell.
module synth_sounds
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: audio_rate, only: MIX_RATE
    implicit none
    private
    public :: synth_render, synth_valid, synth_key, SYNTH_DEFAULTS
    integer, parameter, public :: MAX_SYNTH_SECONDS = 5 ! Höchstens fünf Sekunden je Effekt, sonst abgelehnt.
    integer, parameter, public :: SYNTH_COUNT = 29
    integer, parameter, public :: S_WAVE = 1
    integer, parameter, public :: S_NOISE = 2
    integer, parameter, public :: S_DELAY = 3
    integer, parameter, public :: S_ATTACK = 4
    integer, parameter, public :: S_HOLD = 5
    integer, parameter, public :: S_DECAY = 6
    integer, parameter, public :: S_SUSTAIN = 7
    integer, parameter, public :: S_RELEASE = 8
    integer, parameter, public :: S_FREQUENCY = 9
    integer, parameter, public :: S_SLIDE = 10
    integer, parameter, public :: S_ACCELERATION = 11
    integer, parameter, public :: S_DUTY = 12
    integer, parameter, public :: S_DUTY_SLIDE = 13
    integer, parameter, public :: S_VIBRATO_DEPTH = 14
    integer, parameter, public :: S_VIBRATO_RATE = 15
    integer, parameter, public :: S_JUMP = 16
    integer, parameter, public :: S_JUMP_TIME = 17
    integer, parameter, public :: S_REPEAT = 18
    integer, parameter, public :: S_LOWPASS = 19
    integer, parameter, public :: S_LOWPASS_SLIDE = 20
    integer, parameter, public :: S_HIGHPASS = 21
    integer, parameter, public :: S_HIGHPASS_SLIDE = 22
    integer, parameter, public :: S_RESONANCE = 23
    integer, parameter, public :: S_COMB_DELAY = 24
    integer, parameter, public :: S_COMB_SWEEP = 25
    integer, parameter, public :: S_COMB_MIX = 26
    integer, parameter, public :: S_DRIVE = 27
    integer, parameter, public :: S_CRUSH = 28
    integer, parameter, public :: S_VOLUME = 29
    real(c_float), parameter :: SYNTH_DEFAULTS(SYNTH_COUNT) = [ &
        3.0_c_float, 0.0_c_float, 0.0_c_float, 0.005_c_float, 0.04_c_float, &
        0.08_c_float, 0.4_c_float, 0.12_c_float, 440.0_c_float, 0.0_c_float, &
        0.0_c_float, 0.5_c_float, 0.0_c_float, 0.0_c_float, 8.0_c_float, &
        0.0_c_float, 0.08_c_float, 0.0_c_float, 20000.0_c_float, 0.0_c_float, &
        0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
        0.0_c_float, 0.0_c_float, 0.0_c_float, 0.5_c_float]
    real(c_float), parameter :: LOWER(SYNTH_COUNT) = [ &
        0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
        0.0_c_float, 0.0_c_float, 0.0_c_float, 20.0_c_float, -16000.0_c_float, &
        -16000.0_c_float, 0.02_c_float, -2.0_c_float, 0.0_c_float, 0.0_c_float, &
        -48.0_c_float, 0.0_c_float, 0.0_c_float, 20.0_c_float, -20000.0_c_float, &
        0.0_c_float, -20000.0_c_float, 0.0_c_float, 0.0_c_float, -0.05_c_float, &
        -1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float]
    real(c_float), parameter :: UPPER(SYNTH_COUNT) = [ &
        4.0_c_float, 2.0_c_float, 5.0_c_float, 5.0_c_float, 5.0_c_float, &
        5.0_c_float, 1.0_c_float, 5.0_c_float, 16000.0_c_float, 16000.0_c_float, &
        16000.0_c_float, 0.98_c_float, 2.0_c_float, 1.0_c_float, 100.0_c_float, &
        48.0_c_float, 5.0_c_float, 5.0_c_float, 20000.0_c_float, 20000.0_c_float, &
        20000.0_c_float, 20000.0_c_float, 0.95_c_float, 0.05_c_float, 0.05_c_float, &
        1.0_c_float, 20.0_c_float, 16.0_c_float, 1.0_c_float]
    real(real64), parameter :: PI = 3.14159265358979323846_real64
contains
    pure function synth_valid(p, seed) result(ok)
        real(c_float), intent(in) :: p(SYNTH_COUNT)
        integer(c_int), intent(in) :: seed
        logical :: ok
        integer :: i

        ok = .false.
        if (seed < 0) return
        if (.not. all(ieee_is_finite(p))) return
        if (any(p < LOWER) .or. any(p > UPPER)) return
        do i = 1, SYNTH_COUNT
            select case (i)
            case (S_WAVE, S_NOISE, S_CRUSH)
                if (p(i) /= real(int(p(i)), c_float)) return
            end select
        end do
        if (sum(real(p(S_DELAY:S_DECAY), real64)) + real(p(S_RELEASE), real64) > MAX_SYNTH_SECONDS) return
        if (sum(real(p(S_ATTACK:S_DECAY), real64)) + real(p(S_RELEASE), real64) <= 0) return
        ok = .true.
    end function synth_valid

    ! Vollständige Bitmuster, kein Hash und keine Dezimalrundung; negative null wird zu null vereinheitlicht.
    function synth_key(p, seed) result(key)
        real(c_float), intent(in) :: p(SYNTH_COUNT)
        integer(c_int), intent(in) :: seed
        character(len=8 * (SYNTH_COUNT + 1)) :: key
        integer :: i
        integer(int32) :: bits

        write (key(1:8), '(z8.8)') seed
        do i = 1, SYNTH_COUNT
            bits = 0_int32
            if (p(i) /= 0.0_c_float) bits = transfer(p(i), bits)
            write (key(8 * i + 1:8 * (i + 1)), '(z8.8)') bits
        end do
    end function synth_key

    pure function envelope(t, p) result(gain)
        real(real64), intent(in) :: t, p(SYNTH_COUNT)
        real(real64) :: gain, elapsed

        gain = 0
        elapsed = t - p(S_DELAY)
        if (elapsed <= 0) return
        if (elapsed < p(S_ATTACK)) then
            gain = elapsed / p(S_ATTACK)
            return
        end if
        elapsed = elapsed - p(S_ATTACK)
        if (elapsed < p(S_HOLD)) then
            gain = 1
            return
        end if
        elapsed = elapsed - p(S_HOLD)
        if (elapsed < p(S_DECAY)) then
            gain = 1 + (p(S_SUSTAIN) - 1) * elapsed / p(S_DECAY)
            return
        end if
        elapsed = elapsed - p(S_DECAY)
        if (elapsed < p(S_RELEASE)) gain = p(S_SUSTAIN) * (1 - elapsed / p(S_RELEASE))
    end function envelope

    ! Integer-Produkte bleiben unter 2^63, auch für den größten Startwert; keine globale Zufallsfolge.
    function white_noise(state) result(value)
        integer(int64), intent(inout) :: state
        real(real64) :: value

        state = modulo(1103515245_int64 * state + 12345_int64, 2147483648_int64)
        value = real(state, real64) / 1073741824.0_real64 - 1.0_real64
    end function white_noise

    ! Zustandsfilter mit trapezförmiger Integration, niedrige und hohe Ausgabe, Resonanz über 1/Q.
    function filter_sample(input, cutoff, damping, memory, high) result(value)
        real(real64), intent(in) :: input, cutoff, damping
        real(real64), intent(inout) :: memory(2)
        logical, intent(in) :: high
        real(real64) :: value, factor, a1, a2, a3, band_value, low_value, rest

        factor = tan(PI * cutoff / MIX_RATE)
        a1 = 1 / (1 + factor * (factor + damping))
        a2 = factor * a1
        a3 = factor * a2
        rest = input - memory(2)
        band_value = a1 * memory(1) + a2 * rest
        low_value = memory(2) + a2 * memory(1) + a3 * rest
        memory(1) = 2 * band_value - memory(1)
        memory(2) = 2 * low_value - memory(2)
        if (abs(memory(1)) < 1e-25_real64) memory(1) = 0
        if (abs(memory(2)) < 1e-25_real64) memory(2) = 0
        value = low_value
        if (high) value = input - damping * band_value - low_value
    end function filter_sample

    subroutine synth_render(parameters, seed, samples, ok)
        real(c_float), intent(in) :: parameters(SYNTH_COUNT)
        integer(c_int), intent(in) :: seed
        real(c_float), allocatable, intent(out) :: samples(:, :)
        logical, intent(out) :: ok
        ! 50 ms Kammverzögerung, fester Arbeitsraum statt Anlage je Probe.
        integer, parameter :: COMB_FRAMES = MIX_RATE / 20 + 1
        real(real64) :: p(SYNTH_COUNT), ring(COMB_FRAMES), phase, t, local_time, pitch, duty_value, value
        real(real64) :: duration, gain, lp_memory(2), hp_memory(2), colors(3), noise_value, damping, cutoff
        real(real64) :: delay_frames, fraction, delayed, steps
        integer(int64) :: state
        integer :: i, frames, place, distance, previous, older, status

        ok = synth_valid(parameters, seed)
        if (.not. ok) return
        p = real(parameters, real64)
        do i = 1, SYNTH_COUNT
            if (p(i) == 0) p(i) = 0.0_real64
        end do
        duration = sum(p(S_DELAY:S_DECAY)) + p(S_RELEASE)
        ! Eine letzte exakt stille Probe, auch wenn das Ende genau auf einem Abtastwert liegt.
        frames = ceiling(duration * MIX_RATE) + 1
        allocate (samples(1, frames), stat=status)
        ok = status == 0
        if (.not. ok) return
        samples = 0.0_c_float
        phase = 0
        lp_memory = 0
        hp_memory = 0
        colors = 0
        ring = 0
        state = int(seed, int64)
        damping = 2 - 1.9_real64 * p(S_RESONANCE)
        do i = 1, frames - 1
            t = real(i - 1, real64) / MIX_RATE
            gain = envelope(t, p)
            if (t < p(S_DELAY)) cycle
            local_time = t - p(S_DELAY)
            if (p(S_REPEAT) > 0) local_time = modulo(local_time, p(S_REPEAT))
            pitch = p(S_FREQUENCY) + p(S_SLIDE) * local_time + 0.5_real64 * p(S_ACCELERATION) * local_time**2
            if (local_time >= p(S_JUMP_TIME)) pitch = pitch * 2**(p(S_JUMP) / 12)
            pitch = pitch * (1 + p(S_VIBRATO_DEPTH) * sin(2 * PI * p(S_VIBRATO_RATE) * local_time))
            pitch = max(20.0_real64, min(16000.0_real64, pitch))
            duty_value = max(0.02_real64, min(0.98_real64, p(S_DUTY) + p(S_DUTY_SLIDE) * local_time))
            select case (int(p(S_WAVE)))
            case (0)
                value = merge(1.0_real64, -1.0_real64, phase < duty_value)
            case (1)
                value = 2 * phase - 1
            case (2)
                value = 1 - 4 * abs(phase - 0.5_real64)
            case (3)
                value = sin(2 * PI * phase)
            case (4)
                noise_value = white_noise(state)
                select case (int(p(S_NOISE)))
                case (0)
                    value = noise_value
                case (1)
                    ! Drei Zeitmaßstäbe als begrenzte Näherung für rosa Rauschen, keine exakte 1/f-Quelle.
                    colors = colors + [0.002_real64, 0.02_real64, 0.2_real64] * (noise_value - colors)
                    value = (sum(colors) + noise_value) / 4
                case (2)
                    colors(1) = 0.995_real64 * colors(1) + 0.005_real64 * noise_value
                    value = colors(1)
                end select
            end select
            phase = modulo(phase + pitch / MIX_RATE, 1.0_real64)
            cutoff = max(20.0_real64, min(20000.0_real64, p(S_LOWPASS) + p(S_LOWPASS_SLIDE) * local_time))
            if (cutoff < 20000) value = filter_sample(value, cutoff, damping, lp_memory, .false.)
            cutoff = max(0.0_real64, min(20000.0_real64, p(S_HIGHPASS) + p(S_HIGHPASS_SLIDE) * local_time))
            if (cutoff > 0) value = filter_sample(value, max(20.0_real64, cutoff), damping, hp_memory, .true.)
            place = modulo(i - 1, COMB_FRAMES) + 1
            ring(place) = value
            if (p(S_COMB_MIX) /= 0) then
                delay_frames = max(1.0_real64, min(real(COMB_FRAMES - 1, real64), &
                    (p(S_COMB_DELAY) + p(S_COMB_SWEEP) * local_time) * MIX_RATE))
                distance = int(delay_frames)
                fraction = delay_frames - distance
                previous = modulo(place - 1 - distance, COMB_FRAMES) + 1
                older = modulo(previous - 2, COMB_FRAMES) + 1
                delayed = ring(previous) + fraction * (ring(older) - ring(previous))
                value = (value + p(S_COMB_MIX) * delayed) / (1 + abs(p(S_COMB_MIX)))
            end if
            if (p(S_DRIVE) > 0) value = tanh(value * (1 + p(S_DRIVE))) / tanh(1 + p(S_DRIVE))
            if (p(S_CRUSH) > 0) then
                steps = 2**int(p(S_CRUSH) - 1)
                value = anint(max(-1.0_real64, min(1.0_real64, value)) * steps) / steps
            end if
            samples(1, i) = real(max(-1.0_real64, min(1.0_real64, value)) * gain * p(S_VOLUME), c_float)
        end do
    end subroutine synth_render
end module synth_sounds
