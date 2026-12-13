! Klang der Engine: lädt WAV-Dateien (mit Cache nach Pfad), mischt die laufenden Stimmen und gibt das Ergebnis an
! das Audiogerät. Der Mischer mischt im Haupt-Thread, einmal pro Frame und so viel, dass immer ein kleiner Vorrat
! beim Gerät liegt; SDL ruft dafür keine Fortran-Prozedur aus einem anderen Thread auf. Gibt es kein Audiogerät, läuft
! alles weiter, nur ohne Ton.
module audio_output
    use :: load_messages, only: note_file_load, load_stamp, LOAD_NOTE_SOUND
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_f_pointer, c_float, c_funptr, c_int, c_int8_t, c_loc, &
                                           c_null_funptr, c_null_ptr, c_ptr, c_size_t
    use, intrinsic :: iso_fortran_env, only: int16, int32, int64, real64, uint32 => int32
    use :: audio_mixer, only: MIX_RATE, listener_view, mixer, sound_data
    use :: synth_sounds, only: synth_render, synth_valid, synth_key, SYNTH_COUNT
    use :: audio_music, only: close_all_music, mix_music
    use :: audio_sum, only: SHORTEST_SECONDS, sum_stage
    use :: vorbis, only: vorbis_stream
    use :: sdl3_audio, only: SDL_AUDIO_F32LE, SDL_AUDIO_S16LE, SDL_AUDIO_U8, sdl_audio_spec, sdl_destroy_audio_stream, sdl_get_audio_stream_queued, &
                             sdl_load_wav_io, sdl_put_audio_stream_data, sdl_resume_audio_stream_device
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_hints, only: SDL_HINT_AUDIO_DEVICE_SAMPLE_FRAMES, sdl_set_hint
    use :: sdl3_init, only: SDL_INIT_AUDIO, sdl_init_sub_system
    use :: sdl3_memory, only: sdl_io_from_const_mem
    use :: files, only: read_binary_file
    use :: string_map_module, only: string_map
    use :: runtime_limits, only: limit_miss
    use :: scratch_files, only: scratch_claim, scratch_discard, scratch_finish
    implicit none
    private

    public :: audio_streaming, audio_start, audio_stop, audio_load, audio_update, audio_record, audio_report, audio_sound_seconds, audio_adopt, audio_make
    public :: audio_voice_level, audio_voice_offset, audio_restore_output, audio_release, audio_release_path, audio_release_unused, audio_unretain
    public :: audio_voice_sample_position, audio_voice_seek_start
    public :: audio_sound_info
    public :: audio_set_device_buffer, audio_buffer_frames

    type(mixer), public :: voices
    type(sound_data), allocatable, public, protected :: sounds(:)
    ! Tiefpass und Dämpfung auf alles, was der Mischer ausgibt, samt Musik (audio_sum).
    type(sum_stage), public :: output_stage

    ! So viel Klang soll beim Gerät vorrätig liegen. Weniger verkürzt die Verzögerung, reißt aber ab, sobald ein
    ! Frame länger dauert als der Vorrat.
    real, parameter :: QUEUE_SECONDS = 0.06
    ! Mehr wird in einem Frame nicht gemischt, auch nach einer langen Pause nicht.
    integer, parameter :: MAX_BLOCK = MIX_RATE / 5
    integer, parameter :: BYTES_PER_FRAME = 8        ! zwei Kanäle, je vier Bytes
    integer(int64), parameter :: VORBIS_PCM_BUDGET = 128_int64 * 1024 * 1024
    integer(int64), parameter :: WAV_INPUT_LIMIT = 128_int64 * 1024 * 1024
    integer(int64), parameter :: WAV_PCM_BUDGET = 128_int64 * 1024 * 1024

    type(c_ptr) :: stream = c_null_ptr
    type(string_map) :: index_by_synth
    type(string_map) :: index_by_path
    ! Höchste je vergebene Nummer, auch nach Freigaben; Plätze werden nie wiederverwendet.
    integer :: sound_count = 0
    integer :: requests = 0, cache_hits = 0, failures = 0
    real(c_float), allocatable, target :: block(:, :)
    real :: carried_frames = 0.0
    ! Ob der Ton angehalten ist (die Pause der Entwicklung, siehe audio_update).
    logical :: held = .false.
    ! Gewünschte Puffergröße des Geräts in Abtastwerten: 0 = keine Angabe, dann setzt die Engine keinen Hinweis und
    ! SDL wählt. Gesetzt vor audio_start (project.game oder --audio-buffer) oder zur Laufzeit mit set-audio-buffer;
    ! dann wird der Strom geschlossen und neu geöffnet.
    integer :: buffer_frames = 0
    ! Mitschnitt: alles Gemischte, am Ende als WAV-Datei geschrieben.
    character(len=:), allocatable :: record_path
    real(c_float), allocatable :: recorded(:, :)
    integer :: recorded_frames = 0

    ! Eigene Schnittstellen, wo die des Bindings nicht passen.
    interface
        ! Im Binding ist callback eine Prozedur; ohne Rückruf muss hier aber NULL stehen können.
        function open_audio_device_stream(device, spec, callback, user_data) bind(C, name="SDL_OpenAudioDeviceStream") &
            result(opened)
            import :: c_funptr, c_ptr, sdl_audio_spec, uint32
            implicit none
            integer(uint32), value, intent(in) :: device
            type(sdl_audio_spec), intent(in) :: spec
            type(c_funptr), value, intent(in) :: callback
            type(c_ptr), value, intent(in) :: user_data
            type(c_ptr) :: opened
        end function open_audio_device_stream

        ! Im Binding ist src_data ein einzelnes Byte mit intent(out); gemeint ist der Zeiger auf die Quelldaten.
        function convert_audio_samples(source_spec, source_data, source_bytes, target_spec, target_data, target_bytes) &
            bind(C, name="SDL_ConvertAudioSamples") result(ok)
            import :: c_bool, c_int, c_ptr, sdl_audio_spec
            implicit none
            type(sdl_audio_spec), intent(in) :: source_spec, target_spec
            type(c_ptr), value, intent(in) :: source_data
            integer(c_int), value, intent(in) :: source_bytes
            type(c_ptr), intent(out) :: target_data
            integer(c_int), intent(out) :: target_bytes
            logical(c_bool) :: ok
        end function convert_audio_samples

        ! SDL_free fehlt im Binding; damit gibt man Speicher zurück, den SDL angelegt hat.
        subroutine sdl_free_memory(memory) bind(C, name="SDL_free")
            import :: c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: memory
        end subroutine sdl_free_memory
    end interface

contains

    ! Öffnet das Standard-Ausgabegerät. Scheitert das, bleibt die Engine stumm; ein Fehler ist es nicht.
    subroutine audio_start()
        ! Kennung des Standard-Ausgabegeräts (SDL_AUDIO_DEVICE_DEFAULT_PLAYBACK), als Bitmuster 0xFFFFFFFF.
        integer(uint32), parameter :: DEFAULT_PLAYBACK = -1_uint32
        type(sdl_audio_spec) :: spec

        allocate (sounds(16), block(2, MAX_BLOCK))
        if (.not. sdl_init_sub_system(SDL_INIT_AUDIO)) then
            print '(2a)', "Hinweis: kein Ton (SDL_InitSubSystem): ", sdl_get_error()
            return
        end if
        spec = mix_spec()
        stream = open_audio_device_stream(DEFAULT_PLAYBACK, spec, c_null_funptr, c_null_ptr)
        if (.not. c_associated(stream)) then
            print '(2a)', "Hinweis: kein Ton (SDL_OpenAudioDeviceStream): ", sdl_get_error()
            return
        end if
        if (.not. resume_stream()) then
            print '(2a)', "Hinweis: Audiogerät startet nicht, Ton im Bildtakt ohne Gerät: ", sdl_get_error()
            call drop_stream()
        end if
    end subroutine audio_start

    ! Setzt den Hauptstrom fort.
    logical function resume_stream() result(ok)
        ok = sdl_resume_audio_stream_device(stream)
    end function resume_stream

    ! Schließt einen Hauptstrom, der nicht läuft: Ein angehaltener Strom holte nichts ab, seine Warteschlange bliebe
    ! voll, und audio_update mischte nichts mehr (Stimmen und Musik stünden). Ohne Strom mischt es im Bildtakt weiter.
    subroutine drop_stream()
        if (c_associated(stream)) call sdl_destroy_audio_stream(stream)
        stream = c_null_ptr
    end subroutine drop_stream

    ! Gewünschte Puffergröße des Geräts (Abtastwerte); 0, wenn keine Angabe gilt und SDL wählt.
    function audio_buffer_frames() result(frames)
        integer :: frames

        frames = buffer_frames
    end function audio_buffer_frames

    ! Setzt die Puffergröße des Geräts. Vor audio_start genügt der Hinweis; läuft schon ein Strom, wird er
    ! geschlossen, der Hinweis gesetzt und der Strom neu geöffnet — in dieser Folge, damit das Gerät zwischen den
    ! Öffnungen wirklich zu ist und SDL den Hinweis anwendet. Der Strom verliert dabei seinen Vorrat (Lücke bis 60 ms,
    ! nur auf ausdrücklichen Wunsch). false nur bei ungültiger Größe oder wenn SDL den Hinweis nicht annimmt; dann
    ! bleibt alles, wie es war.
    function audio_set_device_buffer(frames) result(ok)
        integer, intent(in) :: frames
        logical :: ok

        integer(uint32), parameter :: DEFAULT_PLAYBACK = -1_uint32
        type(sdl_audio_spec) :: spec
        character(len=16) :: value

        ok = .false.
        if (frames < 32 .or. frames > 4096) return
        write (value, '(i0)') frames
        if (.not. sdl_set_hint(SDL_HINT_AUDIO_DEVICE_SAMPLE_FRAMES, trim(value))) then
            print '(2a)', "Hinweis: SDL nimmt die Puffergröße des Geräts nicht an: ", trim(value)
            return
        end if
        buffer_frames = frames
        ok = .true.
        ! Vor audio_start oder ohne offenen Strom ist nichts neu zu öffnen.
        if (.not. allocated(block)) return
        if (.not. c_associated(stream)) return
        call sdl_destroy_audio_stream(stream)
        stream = c_null_ptr
        spec = mix_spec()
        stream = open_audio_device_stream(DEFAULT_PLAYBACK, spec, c_null_funptr, c_null_ptr)
        if (.not. c_associated(stream)) then
            print '(2a)', "Hinweis: kein Ton nach der neuen Puffergröße (SDL_OpenAudioDeviceStream): ", sdl_get_error()
        else if (.not. resume_stream()) then
            print '(2a)', "Hinweis: Audiogerät startet nach der neuen Puffergröße nicht, Ton im Bildtakt: ", sdl_get_error()
            call drop_stream()
        end if
    end function audio_set_device_buffer

    ! Schreibt den Mitschnitt, falls einer läuft, und schließt das Gerät.
    subroutine audio_stop()
        if (allocated(record_path)) then
            if (write_wav(record_path, recorded(:, :recorded_frames))) then
                print '(3a, f0.2, a)', "Mitschnitt gespeichert: ", record_path, " (", real(recorded_frames) / MIX_RATE, " s)"
            else
                print '(2a)', "Mitschnitt nicht schreibbar: ", record_path
            end if
            deallocate (record_path)
        end if
        call close_all_music()
        if (c_associated(stream)) call sdl_destroy_audio_stream(stream)
        stream = c_null_ptr
    end subroutine audio_stop

    ! Schneidet ab jetzt alles Gemischte mit; audio_stop schreibt es nach path (WAV, 32 Bit Gleitkomma, Stereo).
    subroutine audio_record(path)
        character(len=*), intent(in) :: path

        record_path = path
        allocate (recorded(2, 4 * MIX_RATE))
        recorded_frames = 0
    end subroutine audio_record

    pure function mix_spec() result(spec)
        type(sdl_audio_spec) :: spec

        ! Das Binding wählt bei SDL_AUDIO_F32 immer die Big-Endian-Variante (derselbe Fehler wie bei den
        ! Pixelformaten); deshalb hier ausdrücklich Little-Endian.
        spec%format = int(SDL_AUDIO_F32LE, c_int)
        spec%channels = 2
        spec%freq = MIX_RATE
    end function mix_spec

    ! Verdoppelt die Liste der Klänge. Die Abtastwerte ziehen um, statt kopiert zu werden: Eine Zuweisung der Liste
    ! hielte alles Geladene für den Augenblick doppelt.
    subroutine grow_sounds()
        type(sound_data), allocatable :: larger(:)
        integer :: i

        allocate (larger(2 * size(sounds)))
        do i = 1, sound_count
            call move_alloc(sounds(i)%samples, larger(i)%samples)
            call move_alloc(sounds(i)%path, larger(i)%path)
            call move_alloc(sounds(i)%synth_key, larger(i)%synth_key)
            larger(i)%retained = sounds(i)%retained
        end do
        call move_alloc(larger, sounds)
    end subroutine grow_sounds

    ! Lädt die WAV-Datei path, falls noch nicht geschehen, und liefert die Nummer des Klangs (ab 1); 0, wenn sie
    ! nicht ladbar ist (das wird einmal gemeldet).
    function audio_load(path) result(index)
        character(len=*), intent(in) :: path
        integer :: index

        type(sdl_audio_spec) :: file_spec, spec
        type(c_ptr) :: input_stream, file_data, converted
        integer(c_int8_t), allocatable, target :: input_bytes(:)
        integer(uint32) :: file_bytes
        integer(c_int) :: converted_bytes
        real(c_float), pointer :: samples(:, :)
        integer :: frames

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        requests = requests + 1
        if (index_by_path%find(path, index)) then
            if (index == 0) then
                cache_hits = cache_hits + 1
                return
            end if
            if (allocated(sounds(index)%samples)) then
                cache_hits = cache_hits + 1
                return
            end if
            ! Freigegeben: Der Pfad bekommt beim Laden eine neue, niemals wiederverwendete Nummer.
        end if

        index = 0
        if (ends_with(path, ".ogg") .or. ends_with(path, ".OGG")) then
            index = load_vorbis(path)
        else if (.not. read_binary_file(path, input_bytes, WAV_INPUT_LIMIT)) then
            print '(3a)', "Klang nicht ladbar (", path, "): Datei nicht lesbar oder über Speichergrenze"
        else if (size(input_bytes) == 0) then
            print '(3a)', "Klang nicht ladbar (", path, "): leere Datei"
        else
            input_stream = sdl_io_from_const_mem(c_loc(input_bytes), size(input_bytes, kind=c_size_t))
            if (.not. c_associated(input_stream)) then
                print '(4a)', "Klang nicht ladbar (", path, "): ", sdl_get_error()
            else if (.not. sdl_load_wav_io(input_stream, .true._c_bool, file_spec, file_data, file_bytes)) then
                print '(4a)', "Klang nicht ladbar (", path, "): ", sdl_get_error()
            else
                deallocate (input_bytes)
                spec = mix_spec()
                if (.not. wav_conversion_fits(file_spec, file_bytes)) then
                    print '(3a)', "Klang nicht umwandelbar (", path, "): ungültige Länge oder Abtastwerte über Speichergrenze"
                else if (.not. convert_audio_samples(file_spec, file_data, int(file_bytes, c_int), spec, converted, &
                                                     converted_bytes)) then
                    print '(4a)', "Klang nicht umwandelbar (", path, "): ", sdl_get_error()
                else
                    frames = int(converted_bytes) / BYTES_PER_FRAME
                    if (sound_count == size(sounds)) call grow_sounds()
                    sound_count = sound_count + 1
                    index = sound_count
                    call c_f_pointer(converted, samples, [2, frames])
                    call store_samples(index, samples, int(file_spec%channels))
                    call sdl_free_memory(converted)
                    allocate (character(len=len(path) + 256) :: load_line)
                    write (load_line, '(3a, f0.2, a, i0, a, i0, a)') "Klang geladen: ", path, " (", real(frames) / MIX_RATE, " s, ", &
                        file_spec%freq, " Hz, ", file_spec%channels, trim(merge(" Kanal)  ", " Kanäle)", file_spec%channels == 1))
                    call note_file_load(LOAD_NOTE_SOUND, load_line, path, load_started)
                end if
                call sdl_free_memory(file_data)
            end if
        end if
        if (index == 0) failures = failures + 1
        if (index > 0) sounds(index)%path = path
        call index_by_path%set(path, index)
    end function audio_load

    pure logical function wav_conversion_fits(spec, byte_count) result(ok)
        type(sdl_audio_spec), intent(in) :: spec
        integer(uint32), intent(in) :: byte_count
        integer(int64) :: input_frame_bytes, input_frames, output_frames

        ok = .false.
        if (byte_count <= 0 .or. byte_count > min(int(huge(0_c_int), int64), WAV_PCM_BUDGET)) return
        if (spec%freq <= 0 .or. spec%channels <= 0) return
        input_frame_bytes = int(spec%channels, int64) * (iand(spec%format, int(z'ff', c_int)) / 8)
        if (input_frame_bytes <= 0) return
        if (mod(int(byte_count, int64), input_frame_bytes) /= 0) return
        input_frames = int(byte_count, int64) / input_frame_bytes
        output_frames = (input_frames * MIX_RATE + spec%freq - 1) / spec%freq
        ok = output_frames <= WAV_PCM_BUDGET / BYTES_PER_FRAME
    end function wav_conversion_fits

    ! Erzeugt nur beim ersten Auftrag Mono-Proben, ohne Umrechnung oder Änderung am Mischweg.
    function audio_make(parameters, seed) result(index)
        real(c_float), intent(in) :: parameters(SYNTH_COUNT)
        integer(c_int), intent(in) :: seed
        integer :: index
        character(len=8 * (SYNTH_COUNT + 1)) :: key
        real(c_float), allocatable :: generated(:, :)
        logical :: ok

        index = 0
        if (.not. allocated(sounds)) return
        requests = requests + 1
        if (.not. synth_valid(parameters, seed)) then
            failures = failures + 1
            print '(a)', "make-sound: ungültige Parameter oder mehr als fünf Sekunden"
            return
        end if
        key = synth_key(parameters, seed)
        if (index_by_synth%find(key, index)) then
            cache_hits = cache_hits + 1
            return
        end if
        call synth_render(parameters, seed, generated, ok)
        if (.not. ok) then
            index = 0
            failures = failures + 1
            print '(a)', "make-sound: kein Speicher für die Proben"
            return
        end if
        if (sound_count == size(sounds)) call grow_sounds()
        sound_count = sound_count + 1
        index = sound_count
        call move_alloc(generated, sounds(index)%samples)
        sounds(index)%synth_key = key
        call index_by_synth%set(key, index)
    end function audio_make

    ! Nimmt Abtastwerte, die schon im Speicher liegen, als Klang auf (etwa den Ton eines Videos) und liefert seine
    ! Nummer ab 1; 0, wenn sie sich nicht umwandeln lassen. samples: die Bytes hintereinander, Kanäle verschränkt,
    ! niederwertiges Byte zuerst; bits ist 8 (ohne Vorzeichen), 16 (mit Vorzeichen) oder 32 (Gleitkomma).
    ! retain hält den Klang für einen Besitzer ohne Stimme fest (Video); audio_unretain löst das später.
    function audio_adopt(samples, rate, channels, bits, retain) result(index)
        integer(c_int8_t), intent(in), target :: samples(:)
        integer, intent(in) :: rate, channels, bits
        logical, intent(in), optional :: retain
        integer :: index

        type(sdl_audio_spec) :: source_spec, spec
        type(c_ptr) :: converted
        integer(c_int) :: converted_bytes
        real(c_float), pointer :: mixed(:, :)
        integer :: frames

        index = 0
        if (size(samples) == 0 .or. rate < 1 .or. channels < 1 .or. .not. allocated(sounds)) return
        select case (bits)
        case (8); source_spec%format = int(SDL_AUDIO_U8, c_int)
        case (16); source_spec%format = int(SDL_AUDIO_S16LE, c_int)
        case (32); source_spec%format = int(SDL_AUDIO_F32LE, c_int)
        case default; return
        end select
        source_spec%channels = int(channels, c_int)
        source_spec%freq = int(rate, c_int)
        spec = mix_spec()
        if (.not. convert_audio_samples(source_spec, c_loc(samples), int(size(samples), c_int), spec, converted, &
                                        converted_bytes)) then
            print '(2a)', "Klang nicht umwandelbar: ", sdl_get_error()
            return
        end if
        frames = int(converted_bytes) / BYTES_PER_FRAME
        if (sound_count == size(sounds)) call grow_sounds()
        sound_count = sound_count + 1
        index = sound_count
        call c_f_pointer(converted, mixed, [2, frames])
        call store_samples(index, mixed, channels)
        if (present(retain)) sounds(index)%retained = retain
        call sdl_free_memory(converted)
    end function audio_adopt

    ! SDL rechnet nach Stereo um: Bei Mono behalten wir nur dessen ersten Kanal; die Umrechnung (einschließlich
    ! Resampling) bleibt die von SDL. Keine Kopie eines Array-Ausschnitts.
    subroutine store_samples(index, converted, channels)
        integer, intent(in) :: index, channels
        real(c_float), intent(in) :: converted(:, :)
        integer :: i

        if (channels == 1) then
            allocate (sounds(index)%samples(1, size(converted, 2)))
            do concurrent (i = 1:size(converted, 2))
                sounds(index)%samples(1, i) = converted(1, i)
            end do
        else
            sounds(index)%samples = converted
        end if
    end subroutine store_samples

    ! Ein geschlossenes Video braucht seinen Ton nicht mehr; die Abtastwerte bleiben bis zur Freigabe geladen.
    subroutine audio_unretain(index)
        integer, intent(in) :: index

        if (index < 1 .or. index > sound_count) return
        sounds(index)%retained = .false.
    end subroutine audio_unretain

    function audio_release(index) result(freed)
        integer, intent(in) :: index
        logical :: freed, removed

        freed = .false.
        if (.not. allocated(sounds)) return
        freed = voices%release_sound(sounds(:sound_count), index)
        if (.not. freed) return
        if (allocated(sounds(index)%synth_key)) then
            removed = index_by_synth%remove(sounds(index)%synth_key)
            deallocate (sounds(index)%synth_key)
        end if
        if (allocated(sounds(index)%path)) then
            removed = index_by_path%remove(sounds(index)%path)
            deallocate (sounds(index)%path)
        end if
    end function audio_release

    function audio_release_path(path) result(freed)
        character(len=*), intent(in) :: path
        logical :: freed
        integer :: index

        freed = .false.
        if (index_by_path%find(path, index)) freed = audio_release(index)
    end function audio_release_path

    function audio_release_unused() result(freed)
        integer :: freed, i

        freed = 0
        do i = 1, sound_count
            if (audio_release(i)) freed = freed + 1
        end do
    end function audio_release_unused

    ! Entpackt eine Ogg-Vorbis-Datei ganz und nimmt sie als Klang auf; 0, wenn es nicht geht. Für kurze Klänge;
    ! Musik läuft besser im Strom (audio_music).
    function load_vorbis(path) result(index)
        character(len=*), intent(in) :: path
        integer :: index

        type(vorbis_stream) :: source
        character(len=:), allocatable :: error
        real(c_float), allocatable, target :: samples(:, :), larger(:, :), piece(:, :)
        integer(c_int8_t), pointer :: raw(:)
        integer :: total, count, allocation_status, rate, channels
        integer(int64) :: bytes_per_input, piece_bytes, required, capacity, max_frames, output_frames
        logical :: finished

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        index = 0
        call source%open_file(path, error)
        if (.not. source%ready) then
            print '(4a)', "Klang nicht ladbar (", path, "): ", error
            return
        end if
        bytes_per_input = int(source%channels, int64) * (storage_size(0.0_c_float) / 8)
        piece_bytes = bytes_per_input * source%largest_block()
        max_frames = (VORBIS_PCM_BUDGET - piece_bytes) / bytes_per_input
        allocate (piece(source%channels, source%largest_block()), stat=allocation_status)
        if (allocation_status == 0) allocate (samples(source%channels, min(4096_int64, max_frames)), &
                                              stat=allocation_status)
        if (allocation_status /= 0) then
            print '(3a)', "Klang nicht ladbar (", path, "): kein Speicher für Vorbis-Abtastwerte"
            return
        end if
        total = 0
        do
            call source%read(piece, count, finished)
            if (finished) exit
            required = int(total, int64) + count
            if (required > size(samples, 2, kind=int64)) then
                if (required > max_frames) then
                    print '(3a)', "Klang nicht ladbar (", path, "): Vorbis-Abtastwerte über Speichergrenze"
                    return
                end if
                capacity = min(max_frames, max(required, 2_int64 * size(samples, 2, kind=int64)))
                ! Reichen die Plätze nur ohne das alte Feld, dieses vor dem letzten Wachstum freigeben.
                ! Die bereits gelesenen Pakete stammen aus demselben geöffneten Strom.
                if (capacity + size(samples, 2, kind=int64) > max_frames) then
                    deallocate (samples)
                    allocate (samples(source%channels, max_frames), stat=allocation_status)
                    if (allocation_status == 0) then
                        call source%rewind()
                        total = 0
                        cycle
                    end if
                else
                    allocate (larger(source%channels, capacity), stat=allocation_status)
                end if
                if (allocation_status /= 0) then
                    print '(3a)', "Klang nicht ladbar (", path, "): kein Speicher für Vorbis-Abtastwerte"
                    return
                end if
                larger(:, :total) = samples(:, :total)
                call move_alloc(larger, samples)
            end if
            samples(:, total + 1:total + count) = piece(:, :count)
            total = total + count
        end do
        if (total == 0) then
            print '(3a)', "Klang nicht ladbar (", path, "): kein Ton in der Datei"
            return
        end if
        output_frames = (int(total, int64) * MIX_RATE + source%rate - 1) / source%rate
        if (output_frames * BYTES_PER_FRAME > VORBIS_PCM_BUDGET) then
            print '(3a)', "Klang nicht ladbar (", path, "): umgerechnete Vorbis-Abtastwerte über Speichergrenze"
            return
        end if
        rate = source%rate
        channels = source%channels
        deallocate (piece)
        call source%close()
        call c_f_pointer(c_loc(samples), raw, [bytes_per_input * total])
        index = audio_adopt(raw, rate, channels, 32)
        if (index > 0) then
            allocate (character(len=len(path) + 256) :: load_line)
            write (load_line, '(3a, f0.2, a, i0, a, i0, a)') "Klang geladen: ", path, " (", real(total) / rate, " s, ", &
                rate, " Hz, ", channels, trim(merge(" Kanal, Vorbis)  ", " Kanäle, Vorbis)", channels == 1))
            call note_file_load(LOAD_NOTE_SOUND, load_line, path, load_started)
        end if
    end function load_vorbis

    pure function ends_with(text, ending) result(yes)
        character(len=*), intent(in) :: text, ending
        logical :: yes

        yes = .false.
        if (len(text) >= len(ending)) yes = text(len(text) - len(ending) + 1:) == ending
    end function ends_with

    ! Dauer des Klangs mit der Nummer index in Sekunden; 0, wenn es ihn nicht gibt.
    pure function audio_sound_seconds(index) result(seconds)
        integer, intent(in) :: index
        real(c_float) :: seconds

        seconds = 0.0_c_float
        if (index < 1 .or. index > sound_count) return
        if (allocated(sounds(index)%samples)) seconds = real(size(sounds(index)%samples, 2), c_float) / MIX_RATE
    end function audio_sound_seconds

    ! Einmal pro Frame: mischt nach, was dem Gerät am Vorrat fehlt. Mit fixed_step wird stattdessen genau so viel
    ! gemischt, wie dt Sekunden entsprechen; dann ergibt derselbe Ablauf immer denselben Mitschnitt. Ohne Gerät
    ! laufen die Stimmen ebenfalls im Takt von dt weiter.
    ! hold: Die Pause der Entwicklung gilt. Der erste Block danach blendet aus, dann entsteht kein Ton mehr und keine
    ! Stimme rückt vor; der erste Block ohne hold blendet wieder ein. Der Ton ist dem Bild danach um den einen
    ! ausgeblendeten Block voraus (rund 1/60 s). advance: in der Pause dt Sekunden stumm vorrücken (Einzelschritt).
    subroutine audio_update(dt, fixed_step, listener, hold, advance)
        real(c_float), intent(in) :: dt
        logical, intent(in) :: fixed_step
        type(listener_view), intent(in) :: listener
        logical, intent(in), optional :: hold, advance

        real(c_float), allocatable :: larger(:, :)
        integer :: frames, queued, i
        logical :: want_hold

        if (.not. allocated(block)) return
        want_hold = .false.
        if (present(hold)) want_hold = hold
        if (want_hold .and. held) then
            ! Still. Ein Einzelschritt rückt die Stimmen um seine Dauer weiter, ohne dass etwas zu hören ist: So
            ! bleibt der Ton beim Schritt des Spiels, und Klänge aus einzeln gegangenen Schritten stauen sich nicht
            ! bis zum Ende der Pause.
            if (present(advance)) then
                if (advance) then
                    call limit_miss("Klangblock-Abtastwerte", int(dt * MIX_RATE) - MAX_BLOCK, MAX_BLOCK)
                    frames = min(int(dt * MIX_RATE), MAX_BLOCK)
                    if (frames > 0) then
                        call voices%mix(sounds(:sound_count), listener, block(:, :frames))
                        call mix_music(block(:, :frames))
                        ! Auch stumm läuft die Summe mit: Ihr Filter kennt danach, was zuletzt gespielt hätte.
                        if (.not. output_stage%idle()) call output_stage%process(block(:, :frames))
                    end if
                end if
            end if
            return
        end if
        if (fixed_step .or. .not. c_associated(stream)) then
            carried_frames = carried_frames + dt * MIX_RATE
            frames = int(carried_frames)
            carried_frames = carried_frames - real(frames)
        else
            queued = sdl_get_audio_stream_queued(stream) / BYTES_PER_FRAME
            frames = nint(QUEUE_SECONDS * MIX_RATE) - queued
        end if
        call limit_miss("Klangblock-Abtastwerte", frames - MAX_BLOCK, MAX_BLOCK)
        frames = min(frames, MAX_BLOCK)
        if (frames <= 0) return

        call voices%mix(sounds(:sound_count), listener, block(:, :frames))
        call mix_music(block(:, :frames))
        ! Tiefpass und Dämpfung der Summe; solange niemand sie verlangt, bleibt der Block unberührt.
        if (.not. output_stage%idle()) call output_stage%process(block(:, :frames))
        ! Die Pause der Entwicklung beginnt oder endet: Dieser eine Block blendet aus oder ein, damit nichts knackt.
        if (want_hold .neqv. held) then
            held = want_hold
            do i = 1, frames
                block(:, i) = block(:, i) * real(merge(frames - i, i, held), c_float) / real(frames, c_float)
            end do
        end if

        if (c_associated(stream)) then
            ! In festen Schritten entsteht je Bild ein Schritt Ton, gleich wie schnell die Bilder entstehen. Laufen
            ! sie schneller als die Zeit (Prüfläufe, Messungen), holt das Gerät den Ton nicht ab: Was über eine halbe
            ! Sekunde Vorrat hinausginge, entfällt für das Gerät (der Mitschnitt bekommt es trotzdem). Sonst wüchse
            ! der Vorrat ohne Grenze, um 6 KB je Bild.
            queued = 0
            if (fixed_step) queued = sdl_get_audio_stream_queued(stream) / BYTES_PER_FRAME
            if (queued < MIX_RATE / 2) then
                if (.not. sdl_put_audio_stream_data(stream, c_loc(block), int(frames * BYTES_PER_FRAME, c_int))) then
                    print '(2a)', "SDL_PutAudioStreamData: ", sdl_get_error()
                end if
            end if
        end if
        if (allocated(record_path)) then
            if (recorded_frames + frames > size(recorded, 2)) then
                allocate (larger(2, 2 * size(recorded, 2) + frames))
                larger(:, :recorded_frames) = recorded(:, :recorded_frames)
                call move_alloc(larger, recorded)
            end if
            recorded(:, recorded_frames + 1:recorded_frames + frames) = block(:, :frames)
            recorded_frames = recorded_frames + frames
        end if
    end subroutine audio_update

    ! Ob ein Gerät den Ton abholt (sonst rechnet audio_update ihn nur mit der Zeit des Bildes). Das Hauptprogramm füllt
    ! damit den Vorrat auch zwischen zwei Bildern, wenn es die Bildrate begrenzt.
    function audio_streaming() result(yes)
        logical :: yes

        yes = allocated(block) .and. c_associated(stream)
    end function audio_streaming

    ! Pegel der Stimme mit dieser Kennung über die letzten seconds Sekunden (mixer%level).
    function audio_voice_level(handle, seconds) result(effective)
        integer, intent(in) :: handle
        real(c_float), intent(in) :: seconds
        real(c_float) :: effective

        effective = 0.0_c_float
        if (allocated(sounds)) effective = voices%level(sounds(:sound_count), handle, seconds)
    end function audio_voice_level

    ! Stelle der Stimme mit dieser Kennung in ihrem Klang (mixer%offset); -1, wenn die Kennung nicht gilt.
    function audio_voice_offset(handle) result(frames)
        integer, intent(in) :: handle
        integer :: frames

        frames = -1
        if (allocated(sounds)) frames = voices%offset(sounds(:sound_count), handle)
    end function audio_voice_offset

    ! Der Spielstand braucht die genaue Stelle, auch bei Interpolation für eine andere Tonhöhe.
    function audio_voice_sample_position(handle) result(sample)
        integer, intent(in) :: handle
        real(real64) :: sample
        integer :: slot

        sample = real(audio_voice_offset(handle), real64)
        if (sample < 0.0_real64) return
        slot = voices%slot_of(handle)
        associate (this => voices%voices(slot))
            if (this%pitched) sample = sample + (this%read_position - real(this%cursor, real64))
        end associate
    end function audio_voice_sample_position

    ! Der Spielstand setzt die Position vor dem ersten Block. Bestehende Stimmen behalten ihre Ausblendrampe.
    function audio_voice_seek_start(handle, sample) result(ok)
        integer, intent(in) :: handle
        real(real64), intent(in) :: sample
        logical :: ok
        integer :: slot

        ok = .false.
        if (.not. ieee_is_finite(sample)) return
        slot = voices%slot_of(handle)
        if (slot == 0 .or. .not. allocated(sounds)) return
        associate (this => voices%voices(slot))
            if (.not. this%fresh) return
            if (sample < 0.0_real64 .or. sample >= real(size(sounds(this%sound)%samples, 2), real64)) return
            this%cursor = int(sample)
            this%read_position = sample
            if (sample /= real(this%cursor, real64)) this%pitched = .true.
        end associate
        ok = .true.
    end function audio_voice_seek_start

    ! Nimmt Tiefpass und Dämpfung der Summe zurück (beim Leeren der Welt): in der kürzesten Zeit, die nicht knackt.
    subroutine audio_restore_output()
        ! Alte Pegel gehören zur geleerten Welt; die Geräteverzögerung als Einstellung bleibt.
        voices%level_handles = -1
        call output_stage%set_lowpass(0.0_c_float, SHORTEST_SECONDS)
        call output_stage%set_volume(1.0_c_float, SHORTEST_SECONDS)
    end subroutine audio_restore_output

    subroutine audio_report()
        integer :: i, loaded
        integer(int64) :: bytes

        loaded = 0
        bytes = 0_int64
        do i = 1, sound_count
            if (.not. allocated(sounds(i)%samples)) cycle
            loaded = loaded + 1
            bytes = bytes + size(sounds(i)%samples, kind=int64) * 4_int64
        end do
        if (requests == 0 .and. loaded == 0) return
        print '(a, i0, a, i0, a, i0, a, i0, a)', "Klänge: ", requests, " Anfragen, ", loaded, " geladen, ", cache_hits, &
            " aus dem Cache, ", failures, " nicht ladbar"
        print '(a, i0, a, f0.6, a)', "Klangspeicher: ", bytes, " Bytes (", real(bytes, real64) / 1.0e9_real64, " GB)"
    end subroutine audio_report

    ! Maße eines geladenen Klangs: Rahmen, Kanäle und die feste Mischrate. false, wenn es die Nummer nicht (mehr)
    ! gibt. Nur der Hauptthread.
    function audio_sound_info(number, frames, channels, rate) result(ok)
        integer, intent(in) :: number
        integer, intent(out) :: frames, channels, rate
        logical :: ok

        ok = .false.
        frames = 0
        channels = 0
        rate = MIX_RATE
        if (number < 1 .or. number > sound_count) return
        if (.not. allocated(sounds(number)%samples)) return
        frames = size(sounds(number)%samples, 2)
        channels = size(sounds(number)%samples, 1)
        if (frames <= 0) return
        ok = .true.
    end function audio_sound_info

    ! Schreibt Stereo-Abtastwerte als WAV-Datei mit 32 Bit Gleitkomma. Über eine eigene Nebendatei
    ! (scratch_files.f90): gfortran meldet eine volle Platte oder die Grenze der Dateigröße nicht, und ein
    ! abgeschnittener Mitschnitt stünde sonst als Erfolg da; eine alte Datei bleibt dann.
    function write_wav(path, samples) result(ok)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: samples(:, :)
        logical :: ok

        integer, parameter :: FORMAT_FLOAT = 3
        integer(int32) :: data_bytes
        character(len=:), allocatable :: temporary
        integer :: unit, status

        data_bytes = int(size(samples) * 4, int32)
        call scratch_claim(path, temporary, ok)
        if (.not. ok) return
        open (newunit=unit, file=temporary, access="stream", form="unformatted", status="old", action="write", &
            iostat=status)
        ok = status == 0
        if (.not. ok) then
            call scratch_discard(temporary)
            return
        end if
        write (unit, iostat=status) "RIFF", 36_int32 + data_bytes, "WAVE", "fmt ", 16_int32, int(FORMAT_FLOAT, int16), &
            2_int16, int(MIX_RATE, int32), int(MIX_RATE * BYTES_PER_FRAME, int32), int(BYTES_PER_FRAME, int16), 32_int16, &
            "data", data_bytes, samples
        ok = scratch_finish(unit, temporary, path, status == 0)
    end function write_wav

end module audio_output
