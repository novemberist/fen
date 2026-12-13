! Skript-API: Klänge und Stimmen.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_audio
    use, intrinsic :: iso_fortran_env, only: int64
    use :: load_messages, only: note_file_load, load_stamp, LOAD_NOTE_MUSIC
    use, intrinsic :: iso_c_binding, only: c_bool, c_double, c_float, c_int
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: audio_levels, only: set_level_delay, level_delay
    use :: project, only: asset_path
    use :: audio_output, only: audio_buffer_frames, audio_make, audio_release, audio_release_path, audio_release_unused, &
        audio_load, audio_set_device_buffer, audio_sound_info, audio_sound_seconds, audio_voice_level, &
        audio_voice_offset, audio_voice_sample_position, audio_voice_seek_start, output_stage, sounds, voices
    use :: audio_music, only: music_close, music_duration, music_level, music_open, music_pause, music_play, music_playing, &
        music_seek, music_set_volume, music_time
    use :: audio_mixer, only: FALLOFF_NATURAL, FALLOFF_LINEAR
    use :: engine_world, only: scene_entities
    implicit none
    private

    public :: api_set_level_delay, api_level_delay
    public :: api_set_audio_buffer, api_audio_buffer
    public :: api_make_sound
    public :: api_voice_pause, api_voice_resume, api_voice_state, api_voice_progress, api_voice_offset
    public :: api_voice_sample_position, api_voice_seek_start
    public :: api_voice_set_lowpass, api_voice_lowpass, api_voice_set_damping, api_voice_damping
    public :: api_voice_set_pitch, api_voice_pitch
    public :: api_voice_set_falloff, api_voice_falloff
    public :: api_release_sound, api_release_sound_path, api_release_unused_sounds
    public :: api_set_master_volume, api_sound_channels, api_sound_duration, api_sound_load, api_sound_play, api_sound_play_at, &
        api_voice_follow, api_voice_playing, api_voice_set_position, api_voice_set_range, api_voice_set_volume, &
        api_voice_stop, api_music, api_remove_music, api_music_play, api_music_pause, api_music_set_volume, &
        api_music_set_time, api_music_time, api_music_duration, api_music_playing, api_set_output_lowpass, &
        api_output_lowpass, api_set_output_volume, api_output_volume, api_voice_level, api_music_level

contains

    ! 0-basierte Kennung aus api/script_api.txt als 1-basierter Platz des Rechens. Huge(int) liefe beim +1 über;
    ! die Rechenschicht weist den Platz 0 ohnehin ab. Alle übrigen Werte bekommen +1.
    pure integer(c_int) function id_slot(id) result(slot)
        integer(c_int), intent(in) :: id

        slot = 0
        if (id < 0 .or. id >= huge(id)) return
        slot = id + 1
    end function id_slot

    subroutine api_set_level_delay(seconds)
        real(c_float), intent(in) :: seconds
        call set_level_delay(seconds)
    end subroutine api_set_level_delay

    function api_level_delay() result(seconds)
        real(c_float) :: seconds
        seconds = level_delay()
    end function api_level_delay

    ! Setzt die Puffergröße des Geräts: 32 bis 4096 Abtastwerte. Vor dem ersten Ton nur der Hinweis, danach werden
    ! beide Ströme geschlossen und neu geöffnet (Lücke bis 60 ms).
    function api_set_audio_buffer(frames) result(ok)
        integer(c_int), intent(in) :: frames
        logical(c_bool) :: ok

        ok = logical(audio_set_device_buffer(int(frames)), c_bool)
    end function api_set_audio_buffer

    ! Gewünschte Puffergröße des Geräts in Abtastwerten; 0, wenn keine Angabe gilt.
    function api_audio_buffer() result(frames)
        integer(c_int) :: frames

        frames = int(audio_buffer_frames(), c_int)
    end function api_audio_buffer

    function api_make_sound(seed, wave, noise, delay, attack, hold, decay, &
        sustain, release, frequency, slide, acceleration, duty, duty_slide, &
        vibrato_depth, vibrato_rate, jump, jump_time, repeat, lowpass, lowpass_slide, &
        highpass, highpass_slide, resonance, comb_delay, comb_sweep, comb_mix, drive, &
        crush, volume) result(sound)
        integer(c_int), intent(in) :: seed
        real(c_float), intent(in) :: wave, noise, delay, attack, hold, decay
        real(c_float), intent(in) :: sustain, release, frequency, slide, acceleration, duty
        real(c_float), intent(in) :: duty_slide, vibrato_depth, vibrato_rate, jump, jump_time, repeat
        real(c_float), intent(in) :: lowpass, lowpass_slide, highpass, highpass_slide, resonance, comb_delay
        real(c_float), intent(in) :: comb_sweep, comb_mix, drive, crush, volume
        integer(c_int) :: sound

        sound = int(audio_make([ &
            wave, noise, delay, attack, hold, decay, &
            sustain, release, frequency, slide, acceleration, duty, &
            duty_slide, vibrato_depth, vibrato_rate, jump, jump_time, repeat, &
            lowpass, lowpass_slide, highpass, highpass_slide, resonance, comb_delay, &
            comb_sweep, comb_mix, drive, crush, volume], seed) - 1, c_int)
    end function api_make_sound


    ! Öffnet ein Musikstück (Ogg Vorbis), das im Strom gespielt wird; liefert seine Nummer ab 0 oder -1.
    function api_music(path) result(music)
        character(len=*), intent(in) :: path
        integer(c_int) :: music

        character(len=:), allocatable :: error

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        music = int(music_open(asset_path(path), error) - 1, c_int)
        if (music < 0) then
            print '(4a)', "music: ", path, ": ", error
        else
            allocate (character(len=len(path) + 256) :: load_line)
            write (load_line, '(3a, f0.1, a)') "Musik geöffnet: ", path, " (", music_duration(id_slot(int(music))), " s)"
            call note_file_load(LOAD_NOTE_MUSIC, load_line, asset_path(path), load_started)
        end if
    end function api_music

    subroutine api_remove_music(music)
        integer(c_int), intent(in) :: music

        call music_close(id_slot(int(music)))
    end subroutine api_remove_music

    subroutine api_music_play(music, loop)
        integer(c_int), intent(in) :: music
        logical(c_bool), intent(in) :: loop

        call music_play(id_slot(int(music)), logical(loop))
    end subroutine api_music_play

    subroutine api_music_pause(music)
        integer(c_int), intent(in) :: music

        call music_pause(id_slot(int(music)))
    end subroutine api_music_pause

    subroutine api_music_set_volume(music, volume, seconds)
        integer(c_int), intent(in) :: music
        real(c_float), intent(in) :: volume, seconds

        call music_set_volume(id_slot(int(music)), volume, seconds)
    end subroutine api_music_set_volume

    subroutine api_music_set_time(music, seconds)
        integer(c_int), intent(in) :: music
        real(c_float), intent(in) :: seconds

        call music_seek(id_slot(int(music)), seconds)
    end subroutine api_music_set_time

    function api_music_time(music) result(seconds)
        integer(c_int), intent(in) :: music
        real(c_float) :: seconds

        seconds = music_time(id_slot(int(music)))
    end function api_music_time

    function api_music_duration(music) result(seconds)
        integer(c_int), intent(in) :: music
        real(c_float) :: seconds

        seconds = music_duration(id_slot(int(music)))
    end function api_music_duration

    function api_music_playing(music) result(playing)
        integer(c_int), intent(in) :: music
        logical(c_bool) :: playing

        playing = logical(music_playing(id_slot(int(music))), c_bool)
    end function api_music_playing

    function api_sound_load(path) result(sound)
        character(len=*), intent(in) :: path
        integer(c_int) :: sound

        sound = int(audio_load(asset_path(path)) - 1, c_int)
    end function api_sound_load

    function api_release_sound(sound) result(freed)
        integer(c_int), intent(in) :: sound
        logical(c_bool) :: freed

        freed = logical(audio_release(id_slot(int(sound))), c_bool)
    end function api_release_sound

    function api_release_sound_path(path) result(freed)
        character(len=*), intent(in) :: path
        logical(c_bool) :: freed

        freed = logical(audio_release_path(asset_path(path)), c_bool)
    end function api_release_sound_path

    function api_release_unused_sounds() result(freed)
        integer(c_int) :: freed

        freed = int(audio_release_unused(), c_int)
    end function api_release_unused_sounds

    function api_sound_duration(sound) result(seconds)
        integer(c_int), intent(in) :: sound
        real(c_float) :: seconds

        seconds = audio_sound_seconds(id_slot(int(sound)))
    end function api_sound_duration

    ! Kanalzahl des geladenen Klangs (1 mono, 2 stereo), aus dem, was er im Speicher hat; 0, wenn es ihn nicht gibt.
    function api_sound_channels(sound) result(channels)
        integer(c_int), intent(in) :: sound
        integer(c_int) :: channels

        integer :: frames, stored_channels, rate

        channels = 0_c_int
        if (audio_sound_info(id_slot(int(sound)), frames, stored_channels, rate)) &
            channels = int(stored_channels, c_int)
    end function api_sound_channels

    function api_sound_play(sound, volume, loop) result(voice)
        integer(c_int), intent(in) :: sound
        real(c_float), intent(in) :: volume
        logical(c_bool), intent(in) :: loop
        integer(c_int) :: voice

        voice = -1
        ! Eine nicht endliche Lautstärke spielt nicht: +Inf oder NaN brächten die Wahl der hörbaren Stimmen durcheinander.
        if (.not. ieee_is_finite(volume)) return
        if (audio_sound_seconds(id_slot(int(sound))) <= 0.0_c_float) return
        voice = int(voices%play(id_slot(int(sound)), max(volume, 0.0_c_float), logical(loop)), c_int)
    end function api_sound_play

    function api_sound_play_at(sound, x, y, z, volume, loop) result(voice)
        integer(c_int), intent(in) :: sound
        real(c_float), intent(in) :: x, y, z, volume
        logical(c_bool), intent(in) :: loop
        integer(c_int) :: voice

        integer :: slot

        voice = api_sound_play(sound, volume, loop)
        slot = voices%slot_of(int(voice))
        if (slot == 0) return
        voices%voices(slot)%spatial = .true.
        voices%voices(slot)%position = [x, y, z]
    end function api_sound_play_at

    subroutine api_voice_stop(voice)
        integer(c_int), intent(in) :: voice

        call voices%stop(int(voice))
    end subroutine api_voice_stop

    function api_voice_playing(voice) result(playing)
        integer(c_int), intent(in) :: voice
        logical(c_bool) :: playing

        playing = voices%slot_of(int(voice)) > 0
    end function api_voice_playing

    ! Anhalten und Fortsetzen je Stimme; getrennt von der Pause der Musik (music_pause).
    function api_voice_pause(voice) result(done)
        integer(c_int), intent(in) :: voice
        logical(c_bool) :: done

        done = logical(voices%pause_voice(int(voice)), c_bool)
    end function api_voice_pause

    function api_voice_resume(voice) result(done)
        integer(c_int), intent(in) :: voice
        logical(c_bool) :: done

        done = logical(voices%resume_voice(int(voice)), c_bool)
    end function api_voice_resume

    function api_voice_state(voice) result(status)
        integer(c_int), intent(in) :: voice
        integer(c_int) :: status

        status = int(voices%state(int(voice)), c_int)
    end function api_voice_state

    ! Gemischter Fortschritt in Abtastwerten; als double, damit lange Schleifen nicht überlaufen (genau bis 2^53).
    function api_voice_progress(voice) result(frames)
        integer(c_int), intent(in) :: voice
        real(c_double) :: frames

        frames = real(voices%progress(int(voice)), c_double)
    end function api_voice_progress

    function api_voice_offset(voice) result(frames)
        integer(c_int), intent(in) :: voice
        integer(c_int) :: frames

        frames = int(audio_voice_offset(int(voice)), c_int)
    end function api_voice_offset

    function api_voice_sample_position(voice) result(sample)
        integer(c_int), intent(in) :: voice
        real(c_double) :: sample

        sample = real(audio_voice_sample_position(int(voice)), c_double)
    end function api_voice_sample_position

    function api_voice_seek_start(voice, sample) result(ok)
        integer(c_int), intent(in) :: voice
        real(c_double), intent(in) :: sample
        logical(c_bool) :: ok

        ok = audio_voice_seek_start(int(voice), sample)
    end function api_voice_seek_start

    subroutine api_voice_set_volume(voice, volume)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: volume

        integer :: slot

        ! Nicht endlich: die bisherige Lautstärke bleibt.
        if (.not. ieee_is_finite(volume)) return
        slot = voices%slot_of(int(voice))
        if (slot > 0) voices%voices(slot)%volume = max(volume, 0.0_c_float)
    end subroutine api_voice_set_volume

    subroutine api_voice_set_lowpass(voice, cutoff, seconds)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: cutoff, seconds
        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot > 0) call voices%voices(slot)%stage%set_lowpass(cutoff, seconds)
    end subroutine api_voice_set_lowpass

    function api_voice_lowpass(voice) result(cutoff)
        integer(c_int), intent(in) :: voice
        real(c_float) :: cutoff
        integer :: slot

        cutoff = 0.0_c_float
        slot = voices%slot_of(int(voice))
        if (slot > 0) cutoff = voices%voices(slot)%stage%lowpass_goal()
    end function api_voice_lowpass

    subroutine api_voice_set_damping(voice, volume, seconds)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: volume, seconds
        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot > 0) call voices%voices(slot)%stage%set_volume(volume, seconds)
    end subroutine api_voice_set_damping

    function api_voice_damping(voice) result(volume)
        integer(c_int), intent(in) :: voice
        real(c_float) :: volume
        integer :: slot

        volume = 1.0_c_float
        slot = voices%slot_of(int(voice))
        if (slot > 0) volume = voices%voices(slot)%stage%volume_goal
    end function api_voice_damping

    ! Tonhöhe nur dieser Stimme. Der Ton eines geöffneten Videos bleibt bei 1: Sein Bild läuft im Originaltempo,
    ! ein verstellter Ton wäre nicht mehr synchron (retained setzt nur audio_adopt mit retain, also der Videoton).
    subroutine api_voice_set_pitch(voice, factor, seconds)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: factor, seconds
        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot == 0) return
        if (voice_is_video(voices%voices(slot)%sound)) return
        call voices%voices(slot)%set_pitch(factor, seconds)
    end subroutine api_voice_set_pitch

    function api_voice_pitch(voice) result(factor)
        integer(c_int), intent(in) :: voice
        real(c_float) :: factor
        integer :: slot

        factor = 1.0_c_float
        slot = voices%slot_of(int(voice))
        if (slot > 0) factor = real(voices%voices(slot)%pitch_goal, c_float)
    end function api_voice_pitch

    ! Der Klang eines geöffneten Videos: Er bleibt geladen, auch ohne Stimme, und läuft im Originaltempo zum Bild.
    pure function voice_is_video(index) result(video)
        integer, intent(in) :: index
        logical :: video

        video = .false.
        if (index < 1) return
        if (index > size(sounds)) return
        video = sounds(index)%retained
    end function voice_is_video

    subroutine api_voice_set_position(voice, x, y, z)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: x, y, z

        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot == 0) return
        voices%voices(slot)%spatial = .true.
        voices%voices(slot)%follow = -1
        voices%voices(slot)%position = [x, y, z]
    end subroutine api_voice_set_position

    subroutine api_voice_follow(voice, entity)
        integer(c_int), intent(in) :: voice, entity

        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot == 0 .or. scene_entities%resolve(int(entity)) < 0) return
        voices%voices(slot)%spatial = .true.
        ! Gemerkt wird die Kennung: Sie verrät später, ob es dieselbe Entity noch gibt.
        voices%voices(slot)%follow = int(entity)
        voices%voices(slot)%position = scene_entities%position_of(scene_entities%resolve(int(entity)))
    end subroutine api_voice_follow

    subroutine api_voice_set_range(voice, reference, maximum)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: reference, maximum

        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot == 0) return
        ! Gespeichert wird reference ab 0 (die geradlinige Kurve braucht near=0); die natürliche Kurve rechnet selbst
        ! mit mindestens 0,01, maximum liegt mindestens 0,01 darüber.
        voices%voices(slot)%reference = max(reference, 0.0_c_float)
        voices%voices(slot)%maximum = max(maximum, max(reference, 0.01_c_float) + 0.01_c_float)
    end subroutine api_voice_set_range

    ! Abfallkurve einer räumlichen Stimme; unbekannte Werte und ungültige Kennungen tun nichts.
    subroutine api_voice_set_falloff(voice, falloff)
        integer(c_int), intent(in) :: voice, falloff

        integer :: slot

        slot = voices%slot_of(int(voice))
        if (slot == 0) return
        if (falloff /= FALLOFF_NATURAL .and. falloff /= FALLOFF_LINEAR) return
        voices%voices(slot)%falloff = int(falloff)
    end subroutine api_voice_set_falloff

    ! Abfallkurve der Stimme (0 natürlich, 1 geradlinig); -1, wenn die Kennung nicht gilt.
    function api_voice_falloff(voice) result(falloff)
        integer(c_int), intent(in) :: voice
        integer(c_int) :: falloff

        integer :: slot

        falloff = -1
        slot = voices%slot_of(int(voice))
        if (slot == 0) return
        falloff = int(voices%voices(slot)%falloff, c_int)
    end function api_voice_falloff

    subroutine api_set_master_volume(volume)
        real(c_float), intent(in) :: volume

        ! Nicht endlich: die bisherige Gesamtlautstärke bleibt (+Inf ließe die Wahl der hörbaren Stimmen scheitern).
        if (.not. ieee_is_finite(volume)) return
        voices%master = max(volume, 0.0_c_float)
    end subroutine api_set_master_volume

    ! Tiefpass auf alles, was zu hören ist (Stimmen und Musik): cutoff in Hertz, 0 nimmt ihn weg.
    subroutine api_set_output_lowpass(cutoff, seconds)
        real(c_float), intent(in) :: cutoff, seconds

        call output_stage%set_lowpass(cutoff, seconds)
    end subroutine api_set_output_lowpass

    function api_output_lowpass() result(cutoff)
        real(c_float) :: cutoff

        cutoff = output_stage%lowpass_goal()
    end function api_output_lowpass

    subroutine api_set_output_volume(volume, seconds)
        real(c_float), intent(in) :: volume, seconds

        call output_stage%set_volume(volume, seconds)
    end subroutine api_set_output_volume

    function api_output_volume() result(volume)
        real(c_float) :: volume

        volume = output_stage%volume_goal
    end function api_output_volume

    function api_voice_level(voice, seconds) result(effective)
        integer(c_int), intent(in) :: voice
        real(c_float), intent(in) :: seconds
        real(c_float) :: effective

        effective = audio_voice_level(int(voice), seconds)
    end function api_voice_level

    function api_music_level(music, seconds) result(effective)
        integer(c_int), intent(in) :: music
        real(c_float), intent(in) :: seconds
        real(c_float) :: effective

        effective = music_level(id_slot(int(music)), seconds)
    end function api_music_level

end module api_audio
