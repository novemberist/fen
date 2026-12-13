! Area: audio
! Modultest für den Ausgabestrom (audio_output) mit dem Dummy-Treiber von SDL, ohne Tonausgabe: ein synthetischer Ton
! (make-sound), dann Musik aus einer Vorbis-Datei im Strom, dann die Pause; alles im Mitschnitt, der als WAV-Datei
! entsteht. Geprüft: der Ton im Mitschnitt gleicht Bit für Bit dem direkten Mischen, die Musik klingt, die Pause blendet
! aus und hält den Mitschnitt an, Kopf und Länge der WAV-Datei stimmen.
program audio_output_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int16, int32
    use :: audio_mixer, only: MIX_RATE, listener_view, mixer
    use :: audio_music, only: music_open, music_play, music_playing
    use :: audio_output, only: audio_make, audio_record, audio_start, audio_stop, audio_streaming, audio_update, &
                               sounds, voices
    use :: files, only: read_binary_file
    use :: sdl3_hints, only: SDL_HINT_AUDIO_DRIVER, SDL_HINT_OVERRIDE, sdl_set_hint_with_priority
    use :: synth_sounds, only: SYNTH_DEFAULTS
    implicit none

    character(len=*), parameter :: PATH = "build/tmp/audio_output_check.wav"
    real(c_float), parameter :: DT = 1.0_c_float / 64.0_c_float
    integer, parameter :: STEP = MIX_RATE / 64, TONE_STEPS = 12, MUSIC_STEPS = 20, HOLD_STEPS = 5
    type(listener_view) :: listener
    type(mixer) :: direct
    real(c_float) :: wanted(2, TONE_STEPS * STEP)
    real(c_float), allocatable :: got(:, :)
    integer(c_int8_t), allocatable :: bytes(:)
    character(len=:), allocatable :: error
    integer :: failures, sound, handle, music, i, frames
    real :: level

    failures = 0
    if (.not. sdl_set_hint_with_priority(SDL_HINT_AUDIO_DRIVER, "dummy", int(SDL_HINT_OVERRIDE))) &
        call check("Dummy-Treiber wählbar", .false.)
    call audio_start()
    call check("der Strom zum Gerät ist offen", audio_streaming())
    call audio_record(PATH)

    sound = audio_make(SYNTH_DEFAULTS, 7_c_int)
    call check("make-sound liefert einen Klang", sound > 0)
    if (sound <= 0) error stop 1
    handle = voices%play(sound, 0.8_c_float, .false.)
    call check("gleiche Kennung im direkten Mischer", direct%play(sound, 0.8_c_float, .false.) == handle)
    do i = 1, TONE_STEPS
        call audio_update(DT, .true., listener)
        call direct%mix(sounds(:sound), listener, wanted(:, (i - 1) * STEP + 1:i * STEP))
    end do

    music = music_open("test/reference/test_vorbis.ogg", error)
    call check("Musik lässt sich öffnen", music > 0)
    call music_play(music, .false.)
    do i = 1, MUSIC_STEPS
        call audio_update(DT, .true., listener)
    end do
    call check("Musik spielt noch", music_playing(music))
    do i = 1, HOLD_STEPS
        call audio_update(DT, .true., listener, hold=.true.)
    end do
    call check("der Strom ist nach den Schritten noch offen", audio_streaming())
    call audio_stop()

    if (.not. read_binary_file(PATH, bytes)) then
        call check("Mitschnitt lesbar", .false.)
    else
        frames = (TONE_STEPS + MUSIC_STEPS + 1) * STEP
        call check("WAV-Kopf", transfer(bytes(1:4), "abcd") == "RIFF" .and. transfer(bytes(9:16), "abcdefgh") == &
                   "WAVEfmt " .and. transfer(bytes(37:40), "abcd") == "data")
        call check("Gleitkomma, Stereo, Mischrate", transfer(bytes(21:22), 0_int16) == 3_int16 .and. &
                   transfer(bytes(23:24), 0_int16) == 2_int16 .and. transfer(bytes(25:28), 0_int32) == MIX_RATE)
        call check("Länge: Ton, Musik und ein ausblendender Block der Pause", &
                   transfer(bytes(41:44), 0_int32) == frames * 8 .and. size(bytes) == 44 + frames * 8)
        if (size(bytes) == 44 + frames * 8) then
            got = reshape(transfer(bytes(45:), 0.0_c_float, 2 * frames), [2, frames])
            call check("der Ton ist nicht stumm", maxval(abs(wanted)) > 0.05)
            call check("Ton Bit für Bit wie direkt gemischt", all(got(:, :TONE_STEPS * STEP) == wanted))
            associate (part => got(:, TONE_STEPS * STEP + 1:(TONE_STEPS + MUSIC_STEPS) * STEP))
                level = sqrt(sum(real(part)**2) / real(size(part)))
                call check("die Musik klingt", level > 0.05)
                call check("und bleibt im Bereich", maxval(abs(part)) <= 1.0)
            end associate
            call check("die Pause blendet bis zur Stille aus", all(got(:, frames) == 0.0_c_float) .and. &
                       maxval(abs(got(:, frames - STEP + 1))) > 0.0_c_float)
        end if
    end if
    open (newunit=i, file=PATH, status="old", iostat=frames)
    if (frames == 0) close (i, status="delete")

    if (failures > 0) then
        print '(a, i0, a)', "audio_output_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "audio_output_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program audio_output_check
