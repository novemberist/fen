! Area: audio
! Modultest der Synthese: Grenzen, Hüllkurve, Tonhöhe, Filter, Zufall und Threadunabhängigkeit.
program synth_sounds_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    use, intrinsic :: iso_fortran_env, only: int32, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite, ieee_value, ieee_quiet_nan, ieee_positive_inf
    use :: audio_rate, only: MIX_RATE
    use :: synth_sounds
    use :: parallel, only: set_thread_count
    implicit none
    real(c_float) :: p(SYNTH_COUNT), changed(SYNTH_COUNT)
    real(c_float), allocatable :: a(:, :), b(:, :), c(:, :)
    logical :: ok
    integer :: failures, crossings, i, wave_kind, color
    real(real64) :: seconds

    failures = 0
    p = SYNTH_DEFAULTS
    p(S_DELAY) = 0.02_c_float
    call synth_render(p, 1_c_int, a, ok)
    call check("Vorgaben gültig", ok)
    if (.not. ok) error stop 1
    seconds = sum(real(p(S_DELAY:S_DECAY), real64)) + real(p(S_RELEASE), real64)
    call check("Mono und genaue Länge", size(a, 1) == 1 .and. size(a, 2) == ceiling(seconds * MIX_RATE) + 1)
    call check("Stille vor Anstieg", all(a(1, :int(p(S_DELAY) * MIX_RATE) + 1) == 0))
    call check("erste und letzte Probe still", a(1, 1) == 0 .and. a(1, size(a, 2)) == 0)
    call check("endlich und begrenzt", all(ieee_is_finite(a)) .and. maxval(abs(a)) <= 1)

    ! Eine Sekunde mit bekanntem Sinus, die Übergänge liegen außerhalb des Messfensters.
    p = SYNTH_DEFAULTS
    p(S_ATTACK) = 0.01_c_float
    p(S_HOLD) = 1.0_c_float
    p(S_DECAY) = 0
    p(S_RELEASE) = 0.01_c_float
    p(S_SUSTAIN) = 1
    p(S_FREQUENCY) = 1000
    call synth_render(p, 1_c_int, a, ok)
    if (.not. ok) error stop 1
    crossings = 0
    do i = MIX_RATE / 10 + 1, MIX_RATE * 9 / 10
        if (a(1, i - 1) <= 0 .and. a(1, i) > 0) crossings = crossings + 1
    end do
    call check("Sinusgrundfrequenz über Nulldurchgänge", abs(real(crossings, real64) / 0.8_real64 - 1000) < 2)
    p(S_LOWPASS) = 200
    call synth_render(p, 1_c_int, b, ok)
    if (.not. ok) error stop 1
    call check("Tiefpass dämpft hohen Ton", power(b) < power(a) * 0.01_real64)
    p(S_LOWPASS) = 20000
    p(S_HIGHPASS) = 5000
    call synth_render(p, 1_c_int, b, ok)
    if (.not. ok) error stop 1
    call check("Hochpass dämpft tiefen Ton", power(b) < power(a) * 0.01_real64)

    ! Anstieg, Spitzenhaltezeit, Abfall und Ausklang ohne Schwingung der Probe (Rechteck nahe Gleichanteil).
    p = SYNTH_DEFAULTS
    p(S_WAVE) = 0
    p(S_FREQUENCY) = 20
    p(S_DUTY) = 0.98_c_float
    p(S_ATTACK) = 0.1_c_float
    p(S_HOLD) = 0.1_c_float
    p(S_DECAY) = 0.1_c_float
    p(S_RELEASE) = 0.1_c_float
    p(S_SUSTAIN) = 0.4_c_float
    p(S_VOLUME) = 1
    call synth_render(p, 1_c_int, a, ok)
    if (.not. ok) error stop 1
    call check("Anstieg halber Pegel", abs(abs(a(1, 2401)) - 0.5_c_float) < 0.001_c_float)
    call check("Halten voller Pegel", abs(a(1, 7201)) == 1)
    call check("Abfall zum Sustainpegel", abs(abs(a(1, 12001)) - 0.7_c_float) < 0.001_c_float)
    call check("Ausklang halber Sustainpegel", abs(abs(a(1, 16801)) - 0.2_c_float) < 0.001_c_float)

    do wave_kind = 0, 4
        do color = 0, 2
            p = SYNTH_DEFAULTS
            p(S_WAVE) = real(wave_kind, c_float)
            p(S_NOISE) = real(color, c_float)
            p(S_SLIDE) = -2000
            p(S_ACCELERATION) = 3000
            p(S_DUTY_SLIDE) = 1
            p(S_VIBRATO_DEPTH) = 0.1_c_float
            p(S_JUMP) = 7
            p(S_REPEAT) = 0.07_c_float
            p(S_LOWPASS) = 1000
            p(S_LOWPASS_SLIDE) = 5000
            p(S_HIGHPASS) = 40
            p(S_HIGHPASS_SLIDE) = 300
            p(S_RESONANCE) = 0.95_c_float
            p(S_COMB_DELAY) = 0.01_c_float
            p(S_COMB_SWEEP) = -0.02_c_float
            p(S_COMB_MIX) = -0.8_c_float
            p(S_DRIVE) = 3
            p(S_CRUSH) = 5
            call set_thread_count(1)
            call synth_render(p, 37_c_int, a, ok)
            if (.not. ok) error stop 1
            call check("Alle Wellen/Farben endlich und begrenzt", all(ieee_is_finite(a)) .and. maxval(abs(a)) <= 1)
            call synth_render(p, 37_c_int, b, ok)
            call check("gleicher Startwert bitgleich", same_bits(a, b))
            call set_thread_count(4)
            call synth_render(p, 37_c_int, c, ok)
            call check("ein gegen vier Threads bitgleich", same_bits(a, c))
        end do
    end do
    call set_thread_count(1)
    p = SYNTH_DEFAULTS
    p(S_WAVE) = 4
    call synth_render(p, 1_c_int, a, ok)
    call synth_render(p, 2_c_int, b, ok)
    call check("anderer Rauschstartwert verschieden", .not. same_bits(a, b))
    call check("Schlüssel unterscheidet Startwert", synth_key(p, 1_c_int) /= synth_key(p, 2_c_int))
    changed = p
    changed(S_FREQUENCY) = nearest(p(S_FREQUENCY), 1.0_c_float)
    call check("Schlüssel bewahrt jedes Parameterbit", synth_key(p, 1_c_int) /= synth_key(changed, 1_c_int))
    changed = p
    changed(S_SLIDE) = -0.0_c_float
    call check("negative null hat denselben Schlüssel", synth_key(p, 1_c_int) == synth_key(changed, 1_c_int))
    p(S_VOLUME) = 0
    call synth_render(p, huge(1_c_int), a, ok)
    if (.not. ok) error stop 1
    call check("Lautstärke null und größter Startwert", all(a == 0))
    changed = p
    changed(S_VOLUME) = -0.0_c_float
    call synth_render(changed, huge(1_c_int), b, ok)
    if (.not. ok) error stop 1
    call check("negative null auch bei Proben vereinheitlicht", same_bits(a, b))

    p = SYNTH_DEFAULTS
    p(S_ATTACK) = 0
    p(S_HOLD) = 5
    p(S_DECAY) = 0
    p(S_RELEASE) = 0
    call synth_render(p, 0_c_int, a, ok)
    if (.not. ok) error stop 1
    call check("fünf Sekunden zulässig", size(a, 2) == MAX_SYNTH_SECONDS * MIX_RATE + 1)
    p(S_DELAY) = 0.001_c_float
    call synth_render(p, 0_c_int, a, ok)
    call check("mehr als fünf Sekunden ohne Proben abgelehnt", .not. ok .and. .not. allocated(a))
    p = SYNTH_DEFAULTS
    p(S_HOLD) = 0
    p(S_ATTACK) = 0
    p(S_DECAY) = 0
    p(S_RELEASE) = 0
    call check("leere Hüllkurve abgelehnt", .not. synth_valid(p, 1_c_int))
    p = SYNTH_DEFAULTS
    p(S_WAVE) = 0.5_c_float
    call check("nicht ganzzahlige Welle abgelehnt", .not. synth_valid(p, 1_c_int))
    p = SYNTH_DEFAULTS
    p(S_FREQUENCY) = ieee_value(0.0_c_float, ieee_quiet_nan)
    call check("NaN abgelehnt", .not. synth_valid(p, 1_c_int))
    p(S_FREQUENCY) = ieee_value(0.0_c_float, ieee_positive_inf)
    call check("Unendlich abgelehnt", .not. synth_valid(p, 1_c_int))
    p(S_FREQUENCY) = -1
    call check("negative Frequenz abgelehnt", .not. synth_valid(p, 1_c_int))
    call check("negativer Startwert abgelehnt", .not. synth_valid(SYNTH_DEFAULTS, -1_c_int))
    if (failures > 0) error stop 1
    print '(a)', "synth_sounds_check: alle Prüfungen bestanden"
contains
    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition
        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    function same_bits(first, second) result(same)
        real(c_float), intent(in) :: first(:, :), second(:, :)
        logical :: same
        same = .false.
        if (any(shape(first) /= shape(second))) return
        same = all(transfer(first, [0_int32], size(first)) == transfer(second, [0_int32], size(second)))
    end function same_bits

    function power(samples) result(value)
        real(c_float), intent(in) :: samples(:, :)
        real(real64) :: value
        value = sum(real(samples(1, MIX_RATE / 10:MIX_RATE * 9 / 10), real64)**2)
    end function power
end program synth_sounds_check
