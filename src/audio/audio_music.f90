! Musik im Strom: Ogg-Vorbis-Dateien, die stückweise entpackt werden, während sie laufen. Anders als die Klänge des
! Mischers (audio_mixer) liegt ein Stück nie ganz im Speicher; je Bild wird so viel entpackt, wie gleich gebraucht
! wird. Die Stücke klingen überall gleich laut (nicht räumlich), jedes mit eigener Lautstärke, die weich wechselt.
! audio_output ruft mix_music je Bild nach dem Mischen der Stimmen.
!
! Die Abtastrate und Kanalzahl der Datei bringt ein Tonstrom von SDL auf die des Mischers; er dient hier nur als
! Umrechner und hängt an keinem Gerät.
module audio_music
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: audio_levels, only: level_history, level_delay
    use :: audio_mixer, only: LEVEL_FRAMES, MIX_RATE, square_sum
    use :: sdl3_audio, only: SDL_AUDIO_F32LE, sdl_audio_spec, sdl_clear_audio_stream, sdl_create_audio_stream, &
        sdl_destroy_audio_stream, sdl_flush_audio_stream, sdl_get_audio_stream_available, sdl_get_audio_stream_data, &
        sdl_put_audio_stream_data
    use :: vorbis, only: vorbis_stream
    implicit none
    private

    public :: music_open, music_close, music_play, music_pause, music_set_volume, music_seek, music_time, &
        music_duration, music_playing, music_level, mix_music, close_all_music

    integer, parameter, public :: MAX_MUSIC = 4
    integer, parameter :: BYTES_PER_FRAME = 8        ! zwei Kanäle, je vier Bytes
    ! Höchste Generation, deren Kennung noch in 32 Bit passt; danach ist ein Platz ausgemustert.
    integer, parameter :: MUSIC_LAST_GENERATION = (huge(0) - (MAX_MUSIC - 1)) / MAX_MUSIC

    type :: track
        logical :: used = .false.
        ! Kennung aus Platz und Generation: Eine alte Nummer trifft nach dem Schließen nie ein neues Stück.
        integer :: generation = 0
        type(vorbis_stream) :: source
        type(c_ptr) :: converter = c_null_ptr
        logical :: playing = .false.
        logical :: loop = .false.
        logical :: drained = .false.          ! Die Datei ist zu Ende entpackt; im Umrechner liegt noch ein Rest
        ! Lautstärke jetzt, ihr Ziel und wie schnell sie sich ihm je Sekunde nähert.
        real(c_float) :: volume = 1.0_c_float, target = 1.0_c_float, pace = 0.0_c_float
        ! Lautstärke am Ende des zuletzt gemischten Blocks (0, solange das Stück steht): Von dort gleitet der nächste
        ! Block los, damit Anfang, Pause und Ende nicht knacken.
        real(c_float) :: gain = 0.0_c_float
        integer(int64) :: frames = 0          ! so viele Abtastwerte (im Takt des Mischers) sind seit Beginn gespielt
        real(c_float), allocatable :: decoded(:, :), mixed(:, :)
        ! Die zuletzt gespielten Abtastwerte vor der Lautstärke, die jüngsten am Ende (für music_level), und wie
        ! viele davon gelten.
        real(c_float) :: recent(2, LEVEL_FRAMES) = 0.0_c_float
        integer :: recent_count = 0
        type(level_history) :: level_meter
    end type track

    type(track), target :: tracks(MAX_MUSIC)

contains

    ! Öffnet die Datei path und liefert die Kennung des Stücks (Platz und Generation, ab 1); 0, wenn es nicht
    ! geht (error nennt die Ursache) oder kein Platz mehr ist.
    function music_open(path, error) result(id)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error
        integer :: id

        type(sdl_audio_spec) :: source_spec, mix_spec
        integer :: place

        error = ""
        id = 0
        do place = 1, MAX_MUSIC
            if (tracks(place)%used) cycle
            ! Ein Platz, dessen Generation erschöpft ist, kann keine gültige Kennung mehr tragen.
            if (tracks(place)%generation >= MUSIC_LAST_GENERATION) cycle
            id = place
            exit
        end do
        if (id == 0) then
            error = "kein Platz mehr (höchstens vier Stücke zugleich)"
            return
        end if
        associate (this => tracks(id))
            call this%source%open_file(path, error)
            if (.not. this%source%ready) then
                ! Auch ein halb geöffneter Strom gibt seine Bytes wieder her.
                call this%source%close()
                id = 0
                return
            end if
            source_spec%format = int(SDL_AUDIO_F32LE, c_int)
            source_spec%channels = int(this%source%channels, c_int)
            source_spec%freq = int(this%source%rate, c_int)
            mix_spec%format = int(SDL_AUDIO_F32LE, c_int)
            mix_spec%channels = 2
            mix_spec%freq = MIX_RATE
            this%converter = sdl_create_audio_stream(source_spec, mix_spec)
            if (.not. c_associated(this%converter)) then
                error = "Umrechner für den Ton nicht anlegbar"
                call this%source%close()
                id = 0
                return
            end if
            if (allocated(this%decoded)) deallocate (this%decoded)
            allocate (this%decoded(this%source%channels, this%source%largest_block()))
            this%used = .true.
            this%playing = .false.
            this%loop = .false.
            this%drained = .false.
            this%volume = 1.0_c_float
            this%target = 1.0_c_float
            this%pace = 0.0_c_float
            this%gain = 0.0_c_float
            this%frames = 0
            this%recent_count = 0
            this%generation = this%generation + 1
            call this%level_meter%reset()
        end associate
        id = (tracks(id)%generation - 1) * MAX_MUSIC + id
    end function music_open

    ! Platz (1-basiert) zu einer Kennung; 0, wenn es das Stück nicht (mehr) gibt.
    pure integer function music_slot(id) result(slot)
        integer, intent(in) :: id
        integer :: generation

        slot = 0
        if (id < 1) return
        slot = modulo(id - 1, MAX_MUSIC) + 1
        generation = (id - 1) / MAX_MUSIC + 1
        if (.not. tracks(slot)%used) then
            slot = 0
            return
        end if
        if (tracks(slot)%generation /= generation) slot = 0
    end function music_slot

    ! Das Stück mit dieser Kennung, wenn es eines gibt.
    function track_of(id) result(this)
        integer, intent(in) :: id
        type(track), pointer :: this

        integer :: slot

        this => null()
        slot = music_slot(id)
        if (slot >= 1) this => tracks(slot)
    end function track_of

    subroutine music_close(id)
        integer, intent(in) :: id

        integer :: slot

        slot = music_slot(id)
        if (slot < 1) return
        call close_slot(slot)
    end subroutine music_close

    ! Schließt einen Platz und gibt Datei, Decoder und Puffer frei (auch am Ende der Engine, ohne Kennung).
    subroutine close_slot(slot)
        integer, intent(in) :: slot

        associate (this => tracks(slot))
            if (c_associated(this%converter)) call sdl_destroy_audio_stream(this%converter)
            this%converter = c_null_ptr
            call this%source%close()
            if (allocated(this%decoded)) deallocate (this%decoded)
            if (allocated(this%mixed)) deallocate (this%mixed)
            this%used = .false.
            this%playing = .false.
            call this%level_meter%reset()
        end associate
    end subroutine close_slot

    subroutine close_all_music()
        integer :: slot

        do slot = 1, MAX_MUSIC
            if (tracks(slot)%used) call close_slot(slot)
        end do
    end subroutine close_all_music

    ! Lässt das Stück ab seiner jetzigen Stelle laufen; am Ende beginnt es mit loop von vorn, sonst hält es an und
    ! steht wieder am Anfang.
    subroutine music_play(id, loop)
        integer, intent(in) :: id
        logical, intent(in) :: loop

        type(track), pointer :: this

        this => track_of(id)
        if (.not. associated(this)) return
        this%loop = loop
        this%playing = .true.
    end subroutine music_play

    ! Hält das Stück an; es blendet dabei über den nächsten Block aus.
    subroutine music_pause(id)
        integer, intent(in) :: id

        type(track), pointer :: this

        this => track_of(id)
        if (associated(this)) this%playing = .false.
    end subroutine music_pause

    ! Lautstärke (1: Pegel der Datei); mit seconds größer als 0 gleitet sie in dieser Zeit dorthin.
    subroutine music_set_volume(id, volume, seconds)
        integer, intent(in) :: id
        real(c_float), intent(in) :: volume, seconds

        type(track), pointer :: this

        ! Nicht endlich (Lautstärke oder Dauer): nichts ändert sich; +Inf brächte NaN in die Mischung.
        if (.not. ieee_is_finite(volume)) return
        if (.not. ieee_is_finite(seconds)) return
        this => track_of(id)
        if (.not. associated(this)) return
        this%target = max(volume, 0.0_c_float)
        if (seconds > 0.0_c_float) then
            this%pace = abs(this%target - this%volume) / seconds
        else
            this%volume = this%target
            this%pace = 0.0_c_float
        end if
    end subroutine music_set_volume

    ! Springt an die Stelle seconds: von vorn entpackt und verworfen bis dorthin (bei langen Stücken spürbar).
    subroutine music_seek(id, seconds)
        integer, intent(in) :: id
        real(c_float), intent(in) :: seconds

        type(track), pointer :: this
        integer(int64) :: wanted
        integer :: count
        logical :: finished, done

        this => track_of(id)
        if (.not. associated(this)) return
        wanted = int(max(seconds, 0.0_c_float) * real(this%source%rate, c_float), int64)
        if (this%source%total >= 0) wanted = min(wanted, this%source%total)
        call this%source%rewind()
        done = sdl_clear_audio_stream(this%converter)
        this%drained = .false.
        this%recent_count = 0
        call this%level_meter%reset()
        do while (this%source%position < wanted)
            call this%source%read(this%decoded, count, finished)
            if (finished) exit
        end do
        this%frames = int(real(this%source%position, kind(1.0d0)) / real(this%source%rate, kind(1.0d0)) * MIX_RATE, int64)
    end subroutine music_seek

    function music_time(id) result(seconds)
        integer, intent(in) :: id
        real(c_float) :: seconds

        type(track), pointer :: this

        seconds = 0.0_c_float
        this => track_of(id)
        if (associated(this)) seconds = real(real(this%frames, kind(1.0d0)) / MIX_RATE, c_float)
    end function music_time

    ! Länge des Stücks in Sekunden; 0, wenn die Datei sie nicht nennt.
    function music_duration(id) result(seconds)
        integer, intent(in) :: id
        real(c_float) :: seconds

        type(track), pointer :: this

        seconds = 0.0_c_float
        this => track_of(id)
        if (.not. associated(this)) return
        if (this%source%total > 0) seconds = real(real(this%source%total, kind(1.0d0)) / this%source%rate, c_float)
    end function music_duration

    function music_playing(id) result(playing)
        integer, intent(in) :: id
        logical :: playing

        type(track), pointer :: this

        playing = .false.
        this => track_of(id)
        if (associated(this)) playing = this%playing
    end function music_playing

    ! Pegel des Stücks: der Effektivwert der letzten seconds Sekunden (höchstens LEVEL_FRAMES Abtastwerte, über beide
    ! Kanäle), vor seiner Lautstärke; ohne Ausgleich 0, wenn es steht. Was vor dem Anfang oder vor einem Sprung lag, zählt als Stille.
    function music_level(id, seconds) result(effective)
        integer, intent(in) :: id
        real(c_float), intent(in) :: seconds
        real(c_float) :: effective

        type(track), pointer :: this
        integer :: window, held

        effective = 0.0_c_float
        this => track_of(id)
        if (.not. associated(this)) return
        if (level_delay() > 0.0_c_float) then
            effective = this%level_meter%read(seconds)
            return
        end if
        if (.not. this%playing) return
        window = LEVEL_FRAMES
        if (seconds < real(LEVEL_FRAMES, c_float) / real(MIX_RATE, c_float)) then
            window = max(nint(seconds * real(MIX_RATE, c_float)), 1)
        end if
        held = min(window, this%recent_count)
        if (held == 0) return
        effective = sqrt(square_sum(this%recent(:, LEVEL_FRAMES - held + 1:)) / real(2 * window, c_float))
    end function music_level

    ! Hängt fresh an die zuletzt gespielten Abtastwerte recent an; die ältesten fallen vorn heraus.
    pure subroutine remember(recent, count, fresh)
        real(c_float), intent(inout) :: recent(:, :)
        integer, intent(inout) :: count
        real(c_float), contiguous, intent(in) :: fresh(:, :)

        integer :: room, added, i

        room = size(recent, 2)
        added = size(fresh, 2)
        if (added >= room) then
            recent = fresh(:, added - room + 1:)
        else if (added > 0) then
            do i = 1, room - added
                recent(:, i) = recent(:, i + added)
            end do
            recent(:, room - added + 1:) = fresh
        end if
        count = min(count + added, room)
    end subroutine remember

    ! Mischt die laufenden Stücke zu output (zwei Kanäle, Abtastwerte im Takt des Mischers) dazu.
    subroutine mix_music(output)
        real(c_float), intent(inout) :: output(:, :)

        integer :: id, frames, got, i
        real(c_float) :: seconds, wanted, step, level, first
        logical :: done, failed

        frames = size(output, 2)
        if (frames == 0) return
        seconds = real(frames, c_float) / MIX_RATE
        do id = 1, MAX_MUSIC
            associate (this => tracks(id))
                if (.not. this%used) cycle
                ! Die Lautstärke gleitet auf ihr Ziel zu.
                if (this%volume /= this%target) then
                    step = this%pace * seconds
                    if (this%pace <= 0.0_c_float .or. abs(this%target - this%volume) <= step) then
                        this%volume = this%target
                    else
                        this%volume = this%volume + sign(step, this%target - this%volume)
                    end if
                end if
                wanted = merge(this%volume, 0.0_c_float, this%playing)
                if (.not. this%playing .and. this%gain <= 0.0_c_float) then
                    if (level_delay() > 0.0_c_float) call this%level_meter%silence(frames)
                    cycle
                end if

                if (.not. allocated(this%mixed)) allocate (this%mixed(2, frames))
                if (size(this%mixed, 2) < frames) then
                    deallocate (this%mixed)
                    allocate (this%mixed(2, frames))
                end if
                call fill(this, frames, got, failed)
                if (failed) then
                    ! SDL nimmt nichts an: Das Stück hält an und steht wieder am Anfang, statt dass eine Schleife je
                    ! Bild endlos zurückspult. Ein neues play-music versucht es erneut.
                    print '(a)', "Hinweis: Musik angehalten, der Umrechner nimmt nichts an"
                    this%playing = .false.
                    this%gain = 0.0_c_float
                    call this%source%rewind()
                    done = sdl_clear_audio_stream(this%converter)
                    this%drained = .false.
                    this%frames = 0
                    this%recent_count = 0
                    if (level_delay() > 0.0_c_float) call this%level_meter%silence(frames)
                    cycle
                end if
                if (level_delay() > 0.0_c_float) then
                    call this%level_meter%push(this%mixed(:, :got), frames, 0, .false.)
                end if
                ! Über den Block von der bisherigen Lautstärke zur neuen: Sprünge knacken.
                first = this%gain
                do i = 1, got
                    level = first + (wanted - first) * real(i, c_float) / real(frames, c_float)
                    output(:, i) = output(:, i) + level * this%mixed(:, i)
                end do
                this%gain = wanted
                this%frames = this%frames + got
                call remember(this%recent, this%recent_count, this%mixed(:, :got))
                if (got < frames .and. this%drained) then
                    ! Zu Ende und nicht in Schleife: Das Stück steht wieder am Anfang.
                    this%playing = .false.
                    this%gain = 0.0_c_float
                    call this%source%rewind()
                    done = sdl_clear_audio_stream(this%converter)
                    this%drained = .false.
                    this%frames = 0
                    this%recent_count = 0
                end if
            end associate
        end do
    end subroutine mix_music

    ! Holt frames Abtastwerte des Stücks nach this%mixed; got sind weniger, wenn es zu Ende ist. Entpackt dafür so
    ! viele Blöcke, wie der Umrechner braucht. failed: SDL hat Daten nicht angenommen oder meldet keinen Vorrat; dann
    ! endet der Aufruf sofort (sonst spulte ein Stück in Schleife hier ohne Ende zurück).
    subroutine fill(this, frames, got, failed)
        type(track), intent(inout), target :: this
        integer, intent(in) :: frames
        integer, intent(out) :: got
        logical, intent(out) :: failed

        integer :: count, bytes, available
        logical :: finished, done

        got = 0
        failed = .false.
        do
            available = int(sdl_get_audio_stream_available(this%converter))
            if (available < 0) then
                failed = .true.
                return
            end if
            if (available >= frames * BYTES_PER_FRAME .or. this%drained) exit
            call this%source%read(this%decoded, count, finished)
            if (finished) then
                if (this%loop) then
                    call this%source%rewind()
                    this%frames = -int(available / BYTES_PER_FRAME, int64)
                    ! Eine Datei ohne Ton liefe hier sonst ewig im Kreis.
                    call this%source%read(this%decoded, count, finished)
                    if (finished) this%drained = .true.
                else
                    this%drained = .true.
                end if
                if (this%drained) done = sdl_flush_audio_stream(this%converter)
            end if
            if (count > 0) then
                done = sdl_put_audio_stream_data(this%converter, c_loc(this%decoded), &
                                                 int(4 * this%source%channels * count, c_int))
                if (.not. done) then
                    failed = .true.
                    return
                end if
            end if
        end do
        bytes = sdl_get_audio_stream_data(this%converter, c_loc(this%mixed), int(frames * BYTES_PER_FRAME, c_int))
        ! SDL meldet einen Fehler: Ein Stück in Schleife bliebe sonst mit null Abtastwerten je Block als spielend stehen.
        if (bytes < 0) then
            failed = .true.
            return
        end if
        got = int(bytes) / BYTES_PER_FRAME
    end subroutine fill

end module audio_music
