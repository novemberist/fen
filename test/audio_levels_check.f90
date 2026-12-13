! Area: audio
! Verzögerter Pegel: feste Messabschnitte, wechselnde Mischblöcke, Schleifen, Ende und Wiedervergabe.
program audio_levels_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int32
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: audio_levels, only: level_history, set_level_delay, level_delay
    use :: audio_mixer, only: mixer, sound_data, listener_view
    implicit none
    type(level_history) :: whole, parts
    type(mixer) :: dry, delayed
    type(sound_data) :: sounds(1)
    type(listener_view) :: listener
    real(c_float) :: a(2, 800), b(2, 800), pulse(1, 48000), value
    integer :: i, at, count, h1, h2, fresh, failures

    failures = 0
    call check('Vorgabe aus', level_delay() == 0.0_c_float)
    call set_level_delay(0.06_c_float)
    pulse = 0.0_c_float
    pulse(:, 4801:9600) = 0.5_c_float
    call whole%push(pulse, 7680, 0, .false.)
    call check('vor dem verzögerten Anstieg Stille', whole%read(0.001_c_float) == 0.0_c_float)
    call whole%push(pulse, 48, 7680, .false.)
    call check('Anstieg genau um 60 ms versetzt', whole%read(0.001_c_float) == 0.5_c_float)
    call check('das Messfenster zählt vorherige Stille', abs(whole%read(0.03_c_float) - &
        0.5_c_float / sqrt(30.0_c_float)) < 1e-6_c_float)
    pulse(:, 40001:) = 0.25_c_float
    call whole%reset()
    at = 0
    do while (at < 48000)
        count = min(modulo(at, 137) + 1, 48000 - at)
        call parts%push(pulse, count, at, .false.)
        at = at + count
    end do
    call whole%push(pulse, 48000, 0, .false.)
    call check('Blocklänge und Ringüberlauf ohne Einfluss', whole%read(0.1_c_float) == parts%read(0.1_c_float) .and. whole%read(0.1_c_float) > 0.0_c_float)
    pulse = 0.5_c_float
    call whole%push(pulse, 48000, 0, .true.)
    call check('Ringüberlauf hält den Pegel', whole%read(0.1_c_float) == 0.5_c_float)
    call set_level_delay(0.5_c_float)
    call check('Ändern verwirft alte Messwerte', whole%read(0.1_c_float) == 0.0_c_float)
    call whole%push(pulse, 28800, 0, .true.)
    call check('größte Verzögerung und größtes Fenster', whole%read(0.1_c_float) == 0.5_c_float)
    call set_level_delay(99.0_c_float)
    call check('oberhalb der Grenze begrenzt', level_delay() == 0.5_c_float)
    call set_level_delay(ieee_value(0.0_c_float, ieee_quiet_nan))
    call check('NaN schaltet aus', level_delay() == 0.0_c_float)

    allocate (sounds(1)%samples(1, 4800))
    sounds(1)%samples = 0.5_c_float
    h1 = dry%play(1, 0.7_c_float, .false.)
    h2 = delayed%play(1, 0.7_c_float, .false.)
    do i = 1, 12
        call set_level_delay(0.0_c_float)
        call dry%mix(sounds, listener, a)
        call set_level_delay(0.06_c_float)
        call delayed%mix(sounds, listener, b)
        call check('Pegelweg verändert keine Tonbits', all(transfer(a, [0_int32], size(a)) == &
            transfer(b, [0_int32], size(b))))
    end do
    ! Ein frischer Durchgang ohne Einstellungswechsel: Verlauf läuft nach dem natürlichen Ende weiter.
    h2 = delayed%play(1, 0.0_c_float, .false.)
    do i = 1, 7
        call delayed%mix(sounds, listener, b)
    end do
    value = delayed%level(sounds, h2, 0.001_c_float)
    call check('stumm und nach natürlichem Ende verzögert gemessen', value == 0.5_c_float)
    do i = 1, 5
        call delayed%mix(sounds, listener, b)
    end do
    call check('nach dem Ausklang Stille', delayed%level(sounds, h2, 0.03_c_float) == 0.0_c_float)
    fresh = delayed%play(1, 1.0_c_float, .true.)
    call check('Wiedervergabe entwertet alte Pegel sofort', delayed%level(sounds, h2, 0.03_c_float) == 0.0_c_float)
    do i = 1, 10
        call delayed%mix(sounds, listener, b)
    end do
    call check('Schleifennaht', delayed%level(sounds, fresh, 0.1_c_float) == 0.5_c_float)
    call delayed%stop(fresh)
    call delayed%mix(sounds, listener, b)
    call check('Stop nimmt den versetzten Pegel nicht vorweg', delayed%level(sounds, fresh, 0.001_c_float) == 0.5_c_float)
    call set_level_delay(0.0_c_float)
    if (failures > 0) stop 1
    print '(a)', 'audio_levels_check: alle Prüfungen bestanden'
contains
    subroutine check(label, ok)
        character(len=*), intent(in) :: label
        logical, intent(in) :: ok
        if (ok) return
        failures = failures + 1
        print '(2a)', 'FEHLER: ', label
    end subroutine check
end program audio_levels_check
