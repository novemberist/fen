! Skript-API: Videos. Ein Video ist eine AVI-Datei mit Motion-JPEG und PCM-Ton (avi_file), deren Bilder in eine
! Textur laufen, die eine Fläche der Anzeigen zeigt; der Ton spielt als gewöhnliche Stimme des Mischers.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
!
! Videos laufen mit der Zeit des Bildes, auch während das Spiel pausiert (Zwischenfilme, Menüs). Entpackt wird im
! Hauptthread, ein Bild je Wechsel (was das bei großen Bildern kostet, ist nicht gemessen).
module api_videos
    use, intrinsic :: iso_fortran_env, only: int64
    use :: load_messages, only: note_file_load, load_stamp, LOAD_NOTE_VIDEO
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_int8_t, c_null_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: audio_mixer, only: MIX_RATE
    use :: audio_output, only: audio_adopt, audio_sound_seconds, audio_unretain, voices
    use :: avi_file, only: avi_movie
    use :: engine_world, only: gpu_device, hud
    use :: images, only: decoded_image, decode_bytes
    use :: project, only: asset_path
    use :: video_surface, only: moving_picture
    use :: ui_shapes, only: ui_pen
    implicit none
    private

    public :: api_video, api_remove_video, api_videos_clear, api_box_set_video, api_video_play, &
        api_video_pause, api_video_set_time, api_video_time, api_video_duration, api_video_playing, api_video_width, &
        api_video_height, api_video_set_volume, advance_videos, release_videos

    integer, parameter :: MAX_VIDEOS = 8

    type :: film
        logical :: used = .false.
        type(avi_movie) :: movie
        type(moving_picture) :: picture
        integer :: sound = 0                  ! Nummer des Klangs mit dem Ton (ab 1); 0 ohne Ton
        integer :: voice = -1                 ! Kennung der Stimme, solange der Ton läuft
        real(c_float) :: time = 0.0_c_float
        real(c_float) :: volume = 1.0_c_float
        logical :: playing = .false.
        logical :: loop = .false.
        integer :: shown = 0                  ! Nummer des Bilds, das in der Textur steht
    end type film

    type(film), target :: films(MAX_VIDEOS)

contains

    ! Öffnet das Video path und zeigt sein erstes Bild; liefert seine Nummer ab 0 oder -1.
    function api_video(path) result(id)
        character(len=*), intent(in) :: path
        integer(c_int) :: id

        character(len=:), allocatable :: error
        integer :: place

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        id = -1
        do place = 1, MAX_VIDEOS
            if (.not. films(place)%used) exit
        end do
        if (place > MAX_VIDEOS) then
            print '(a, i0, 2a)', "video: kein Platz mehr (höchstens ", MAX_VIDEOS, " zugleich): ", path
            return
        end if
        associate (this => films(place))
            call this%movie%open(asset_path(path), error)
            if (.not. this%movie%ready) then
                print '(4a)', "video: ", path, ": ", error
                return
            end if
            ! Ohne Grafik (--headless) gibt es kein Bild; das Video läuft dann nur mit Zeit und Ton.
            if (c_associated(gpu_device)) then
                if (.not. this%picture%create(gpu_device, this%movie%width, this%movie%height)) then
                    call this%movie%close()
                    return
                end if
            end if
            this%sound = 0
            if (this%movie%audio_rate > 0) then
                this%sound = audio_adopt(this%movie%audio, this%movie%audio_rate, this%movie%audio_channels, &
                                         this%movie%audio_bits, retain=.true.)
                ! Der Ton liegt jetzt beim Mischer.
                deallocate (this%movie%audio)
            end if
            this%used = .true.
            this%voice = -1
            this%time = 0.0_c_float
            this%volume = 1.0_c_float
            this%playing = .false.
            this%loop = .false.
            this%shown = 0
            call show_frame(this, 1)
            allocate (character(len=len(path) + 256) :: load_line)
            write (load_line, '(3a, i0, a, i0, a, f0.1, a, f0.1, 2a)') "Video geladen: ", path, " (", this%movie%width, " x ", &
                this%movie%height, ", ", this%movie%seconds(), " s, ", 1.0 / this%movie%frame_seconds, " Bilder je Sekunde", &
                trim(merge(", mit Ton)", ", stumm)  ", this%sound > 0))
            call note_file_load(LOAD_NOTE_VIDEO, load_line, asset_path(path), load_started)
        end associate
        id = int(place - 1, c_int)
    end function api_video

    ! Das Video mit dieser Nummer, wenn es eines gibt.
    function film_of(video) result(this)
        integer(c_int), intent(in) :: video
        type(film), pointer :: this

        this => null()
        if (video < 0 .or. video >= MAX_VIDEOS) return
        if (films(video + 1)%used) this => films(video + 1)
    end function film_of

    ! Schließt alle Videos (für das Leeren der Welt).
    subroutine api_videos_clear()
        integer :: id

        do id = 0, MAX_VIDEOS - 1
            call api_remove_video(int(id, c_int))
        end do
    end subroutine api_videos_clear

    ! Schließt das Video. Flächen, die es zeigen, werden vorher einfarbig: Seine Textur gibt es danach nicht mehr.
    subroutine api_remove_video(video)
        integer(c_int), intent(in) :: video

        type(film), pointer :: this

        this => film_of(video)
        if (.not. associated(this)) return
        call hush(this)
        call audio_unretain(this%sound)
        call hud%release_image(this%picture%texture)
        call this%picture%release()
        call this%movie%close()
        this%used = .false.
    end subroutine api_remove_video

    ! ui2a: Ein Kasten zeigt das Bild des Videos (ui :video). Er trägt die Textur des Videos; neue Bilder derselben Textur kosten
    ! keine neue Geometrie. Eine Nummer, die es nicht gibt, macht ihn wieder einfarbig.
    subroutine api_box_set_video(box, video)
        integer(c_int), intent(in) :: box, video

        type(film), pointer :: this
        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        this => film_of(video)
        pen = hud%boxes%box_pen(slot)
        pen%file_image = 0
        if (associated(this)) then
            pen%image = this%picture%texture
        else
            pen%image = c_null_ptr
        end if
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_video

    ! Lässt das Video ab seiner jetzigen Stelle laufen; am Ende beginnt es mit loop von vorn, sonst bleibt das
    ! letzte Bild stehen.
    subroutine api_video_play(video, loop)
        integer(c_int), intent(in) :: video
        logical(c_bool), intent(in) :: loop

        type(film), pointer :: this

        this => film_of(video)
        if (.not. associated(this)) return
        this%loop = logical(loop)
        if (this%time >= this%movie%seconds()) this%time = 0.0_c_float
        this%playing = .true.
        call sound_from(this)
    end subroutine api_video_play

    subroutine api_video_pause(video)
        integer(c_int), intent(in) :: video

        type(film), pointer :: this

        this => film_of(video)
        if (.not. associated(this)) return
        this%playing = .false.
        call hush(this)
    end subroutine api_video_pause

    subroutine api_video_set_time(video, seconds)
        integer(c_int), intent(in) :: video
        real(c_float), intent(in) :: seconds

        type(film), pointer :: this

        this => film_of(video)
        if (.not. associated(this)) return
        this%time = min(max(seconds, 0.0_c_float), this%movie%seconds())
        call show_frame(this, frame_at(this))
        if (this%playing) call sound_from(this)
    end subroutine api_video_set_time

    function api_video_time(video) result(seconds)
        integer(c_int), intent(in) :: video
        real(c_float) :: seconds

        type(film), pointer :: this

        seconds = 0.0_c_float
        this => film_of(video)
        if (associated(this)) seconds = this%time
    end function api_video_time

    function api_video_duration(video) result(seconds)
        integer(c_int), intent(in) :: video
        real(c_float) :: seconds

        type(film), pointer :: this

        seconds = 0.0_c_float
        this => film_of(video)
        if (associated(this)) seconds = this%movie%seconds()
    end function api_video_duration

    function api_video_playing(video) result(playing)
        integer(c_int), intent(in) :: video
        logical(c_bool) :: playing

        type(film), pointer :: this

        playing = .false._c_bool
        this => film_of(video)
        if (associated(this)) playing = logical(this%playing, c_bool)
    end function api_video_playing

    function api_video_width(video) result(width)
        integer(c_int), intent(in) :: video
        integer(c_int) :: width

        type(film), pointer :: this

        width = 0
        this => film_of(video)
        if (associated(this)) width = int(this%movie%width, c_int)
    end function api_video_width

    function api_video_height(video) result(height)
        integer(c_int), intent(in) :: video
        integer(c_int) :: height

        type(film), pointer :: this

        height = 0
        this => film_of(video)
        if (associated(this)) height = int(this%movie%height, c_int)
    end function api_video_height

    ! Lautstärke des Tons (1: Pegel der Datei).
    subroutine api_video_set_volume(video, volume)
        integer(c_int), intent(in) :: video
        real(c_float), intent(in) :: volume

        type(film), pointer :: this
        integer :: slot

        ! Nicht endlich: die bisherige Lautstärke bleibt (wie bei den Stimmen, api_voice_set_volume).
        if (.not. ieee_is_finite(volume)) return
        this => film_of(video)
        if (.not. associated(this)) return
        this%volume = max(volume, 0.0_c_float)
        slot = voices%slot_of(this%voice)
        if (slot > 0) voices%voices(slot)%volume = this%volume
    end subroutine api_video_set_volume

    ! Einmal je Bild: Laufende Videos rücken um dt Sekunden vor und zeigen, wenn es so weit ist, ihr nächstes Bild.
    subroutine advance_videos(dt)
        real(c_float), intent(in) :: dt

        integer :: place

        do place = 1, MAX_VIDEOS
            associate (this => films(place))
                if (.not. this%used .or. .not. this%playing) cycle
                this%time = this%time + dt
                if (this%time >= this%movie%seconds()) then
                    if (this%loop) then
                        this%time = modulo(this%time, max(this%movie%seconds(), 1.0e-3_c_float))
                        call sound_from(this)
                    else
                        this%time = this%movie%seconds()
                        this%playing = .false.
                        ! Der Ton klingt von selbst aus; er ist so lang wie das Video.
                    end if
                end if
                call show_frame(this, frame_at(this))
            end associate
        end do
    end subroutine advance_videos

    ! Schließt alle Videos; vor dem Ende der Engine.
    subroutine release_videos()
        integer :: place

        do place = 1, MAX_VIDEOS
            if (films(place)%used) call api_remove_video(int(place - 1, c_int))
        end do
    end subroutine release_videos

    ! Nummer des Bilds, das zur Zeit des Videos gehört.
    pure function frame_at(this) result(number)
        type(film), intent(in) :: this
        integer :: number

        number = min(int(this%time / this%movie%frame_seconds) + 1, this%movie%frame_count)
    end function frame_at

    ! Bringt das Bild number in die Textur, wenn dort ein anderes steht. Ein leeres oder kaputtes Bild lässt das
    ! vorige stehen.
    subroutine show_frame(this, number)
        type(film), intent(inout) :: this
        integer, intent(in) :: number

        integer(c_int8_t), allocatable :: bytes(:)
        type(decoded_image) :: image

        if (number == this%shown) return
        this%shown = number
        if (.not. c_associated(this%picture%texture)) return
        call this%movie%read_frame(number, bytes)
        if (size(bytes) == 0) return
        image = decode_bytes("Videobild", bytes)
        if (image%valid()) then
            if (image%width == this%picture%width .and. image%height == this%picture%height) call this%picture%show(image%rows)
        end if
        call image%release()
    end subroutine show_frame

    ! Lässt den Ton ab der jetzigen Stelle des Videos laufen.
    subroutine sound_from(this)
        type(film), intent(inout) :: this

        integer :: slot

        call hush(this)
        if (this%sound == 0) return
        if (this%time >= audio_sound_seconds(this%sound)) return
        this%voice = voices%play(this%sound, this%volume, .false.)
        slot = voices%slot_of(this%voice)
        if (slot > 0) voices%voices(slot)%cursor = int(this%time * real(MIX_RATE, c_float))
    end subroutine sound_from

    subroutine hush(this)
        type(film), intent(inout) :: this

        if (this%voice >= 0) call voices%stop(this%voice)
        this%voice = -1
    end subroutine hush

end module api_videos
