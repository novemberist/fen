! Videos im Behälter AVI lesen, ohne Grafik und ohne fremde Bibliothek: Bilder als Motion-JPEG (jedes Bild eine
! vollständige JPEG-Datei), Ton als unkomprimiertes PCM. Die Datei bleibt geöffnet; beim Öffnen entsteht nur ein
! Verzeichnis der Bilder (Ort und Länge), jedes Bild wird erst gelesen, wenn es gebraucht wird. Der Ton wird ganz
! gelesen. Entpackt werden die Bilder woanders (images.f90).
!
! So entsteht eine passende Datei aus jedem Video:
!   ffmpeg -i quelle -c:v mjpeg -q:v 4 -c:a pcm_s16le ziel.avi
!
! Was nicht gelesen wird: andere Kompressionen für Bild oder Ton, Dateien über 2 GB (OpenDML, „AVIX"), mehrere
! Bild- oder Tonspuren (es gilt je die erste), JPEG-Bilder ohne eigene Huffman-Tabellen (ffmpeg schreibt sie mit).
module avi_file
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: avi_movie

    ! Mehr Bilder führt das Verzeichnis nicht (gut neun Stunden bei 30 Bildern je Sekunde).
    integer, parameter :: MAX_FRAMES = 1000000
    ! Ein einzelnes Bild und der ganze Ton dürfen höchstens so groß sein; darüber gilt die Datei als kaputt.
    integer, parameter :: MAX_FRAME_BYTES = 64 * 1024 * 1024
    integer(int64), parameter :: MAX_AUDIO_BYTES = 1024_int64 * 1024_int64 * 1024_int64
    integer, parameter :: MAX_DEPTH = 6

    type :: avi_movie
        private
        integer :: unit = -1
        integer(int64) :: file_size = 0
        integer(int64), allocatable :: frame_place(:)      ! Ort des ersten Bytes jedes Bilds in der Datei (ab 1)
        integer, allocatable :: frame_bytes(:)             ! seine Länge; 0: Das vorige Bild bleibt stehen
        logical, public :: ready = .false.
        integer, public :: width = 0, height = 0
        integer, public :: frame_count = 0
        real(c_float), public :: frame_seconds = 0.0_c_float   ! Dauer eines Bilds
        ! Ton: Abtastrate, Kanäle, Bits je Abtastwert (8 ohne, 16 mit Vorzeichen) und die Abtastwerte, wie sie in der
        ! Datei stehen (niederwertiges Byte zuerst). Ohne Ton ist audio_rate 0.
        integer, public :: audio_rate = 0, audio_channels = 0, audio_bits = 0
        integer(c_int8_t), allocatable, public :: audio(:)
    contains
        procedure :: open => open_movie
        procedure :: read_frame
        procedure :: seconds
        procedure :: close => close_movie
    end type avi_movie

contains

    ! Öffnet die Datei path und liest ihr Verzeichnis und den Ton. error nennt die Ursache, wenn es nicht geht
    ! (leer bei Erfolg); dann ist die Datei wieder zu.
    subroutine open_movie(self, path, error)
        class(avi_movie), intent(inout) :: self
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error

        integer(int64), allocatable :: audio_place(:)
        integer, allocatable :: audio_bytes(:)
        integer(int64) :: total_audio, at, raw_height, raw_width
        integer :: status, streams, video_stream, audio_stream, audio_chunks, i, rate, scale, micro
        character(len=4) :: kind, compression
        logical :: any_movie

        call self%close()
        error = ""
        open (newunit=self%unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) then
            self%unit = -1
            error = "Datei nicht lesbar"
            return
        end if
        inquire (unit=self%unit, size=self%file_size)
        if (self%file_size < 12 .or. tag(1_int64) /= "RIFF" .or. tag(9_int64) /= "AVI ") then
            call give_up("keine AVI-Datei")
            return
        end if

        allocate (self%frame_place(1024), self%frame_bytes(1024), audio_place(256), audio_bytes(256))
        streams = 0
        video_stream = -1
        audio_stream = -1
        audio_chunks = 0
        total_audio = 0
        rate = 0
        scale = 0
        micro = 0
        kind = ""
        compression = ""
        any_movie = .false.
        call walk(13_int64, min(self%file_size, 8_int64 + number(5_int64)) + 1, 0)
        if (len(error) > 0) then
            call give_up(error)
            return
        end if

        if (video_stream < 0 .or. .not. any_movie) then
            call give_up("keine Bildspur in der Datei")
            return
        end if
        if (uppercase(compression) /= "MJPG" .and. uppercase(compression) /= "JPEG") then
            call give_up("Bilder sind nicht Motion-JPEG, sondern „" // printable(compression) // "“ (umwandeln mit ffmpeg -c:v mjpeg)")
            return
        end if
        if (self%frame_count == 0 .or. self%width < 1 .or. self%height < 1 .or. self%width > 16384 .or. self%height > 16384) then
            call give_up("keine Bilder oder unsinnige Bildgröße")
            return
        end if
        ! Die Dauer eines Bilds: aus der Bildspur (Takt durch Schrittweite), sonst aus dem Kopf der Datei.
        if (rate > 0 .and. scale > 0) then
            self%frame_seconds = real(scale, c_float) / real(rate, c_float)
        else if (micro > 0) then
            self%frame_seconds = real(micro, c_float) * 1.0e-6_c_float
        else
            self%frame_seconds = 1.0_c_float / 25.0_c_float
        end if
        self%frame_seconds = min(max(self%frame_seconds, 1.0e-3_c_float), 10.0_c_float)

        ! Der Ton in einem Stück.
        if (audio_stream >= 0 .and. total_audio > 0 .and. self%audio_rate > 0) then
            if (total_audio > MAX_AUDIO_BYTES) then
                call give_up("Tonspur zu groß")
                return
            end if
            allocate (self%audio(total_audio))
            at = 0
            do i = 1, audio_chunks
                read (self%unit, pos=audio_place(i), iostat=status) self%audio(at + 1:at + audio_bytes(i))
                if (status /= 0) then
                    call give_up("Tonspur nicht lesbar")
                    return
                end if
                at = at + audio_bytes(i)
            end do
        else
            self%audio_rate = 0
        end if
        self%ready = .true.

    contains

        ! Geht die Abschnitte von first bis vor finish durch (Orte in der Datei ab 1) und steigt in Listen ab.
        recursive subroutine walk(first, finish, depth)
            integer(int64), intent(in) :: first, finish
            integer, intent(in) :: depth

            integer(int64) :: place, length
            character(len=4) :: name, list_kind
            integer :: stream

            place = first
            do while (place + 8 <= finish .and. len(error) == 0)
                name = tag(place)
                length = number(place + 4)
                if (length < 0) then
                    error = "Datei ist beschädigt"
                    return
                end if
                if (place + 8 + length > self%file_size + 1) then
                    ! Ein abgeschnittenes Ende: Eine Liste gilt, so weit sie reicht; ein angefangenes Bild nicht mehr.
                    if (name /= "LIST" .and. name /= "RIFF") return
                    length = self%file_size + 1 - (place + 8)
                end if
                if (name == "LIST" .or. name == "RIFF") then
                    list_kind = tag(place + 8)
                    if (list_kind == "AVIX") then
                        error = "Dateien über 2 GB (OpenDML) werden nicht gelesen"
                        return
                    end if
                    if (list_kind == "strl") then
                        streams = streams + 1
                        kind = ""
                    end if
                    if (list_kind == "movi") any_movie = .true.
                    if (depth >= MAX_DEPTH .and. length >= 4 .and. &
                        (list_kind == "hdrl" .or. list_kind == "strl" .or. list_kind == "movi" .or. list_kind == "rec ")) &
                        call limit_miss("Videolisten-Tiefe", 1, MAX_DEPTH)
                    if (depth < MAX_DEPTH .and. length >= 4 .and. (list_kind == "hdrl" .or. list_kind == "strl" &
                                                                   .or. list_kind == "movi" .or. list_kind == "rec ")) then
                        call walk(place + 12, place + 8 + length, depth + 1)
                    end if
                else if (name == "avih" .and. length >= 40) then
                    micro = int(number(place + 8))
                else if (name == "strh" .and. length >= 28) then
                    kind = tag(place + 8)
                    if (kind == "vids" .and. video_stream < 0) then
                        scale = int(number(place + 8 + 20))
                        rate = int(number(place + 8 + 24))
                    end if
                else if (name == "strf") then
                    if (kind == "vids" .and. video_stream < 0 .and. length >= 20) then
                        video_stream = streams - 1
                        ! Breite und Höhe als vorzeichenbehaftete 32 Bit (von oben geschrieben ist die Höhe negativ);
                        ! weder int noch abs dürfen dabei überlaufen (-2 hoch 31 ist keine gültige Größe).
                        raw_width = number(place + 8 + 4)
                        if (raw_width >= 2147483648_int64) raw_width = raw_width - 4294967296_int64
                        self%width = 0
                        if (raw_width >= 0_int64 .and. raw_width <= 16384_int64) self%width = int(raw_width)
                        raw_height = number(place + 8 + 8)
                        if (raw_height >= 2147483648_int64) raw_height = raw_height - 4294967296_int64
                        self%height = 0
                        if (raw_height >= -16384_int64 .and. raw_height <= 16384_int64) &
                            self%height = int(abs(raw_height))
                        compression = tag(place + 8 + 16)
                    else if (kind == "auds" .and. audio_stream < 0 .and. length >= 16) then
                        ! Nur unkomprimiertes PCM (Kennzahl 1) mit 8 oder 16 Bit; alles andere bleibt stumm.
                        if (short(place + 8) == 1 .and. (short(place + 8 + 14) == 8 .or. short(place + 8 + 14) == 16) &
                            .and. short(place + 8 + 2) >= 1 .and. short(place + 8 + 2) <= 8) then
                            audio_stream = streams - 1
                            self%audio_channels = short(place + 8 + 2)
                            self%audio_rate = int(number(place + 8 + 4))
                            self%audio_bits = short(place + 8 + 14)
                            if (self%audio_rate < 1000 .or. self%audio_rate > 384000) audio_stream = -2
                        end if
                    end if
                else if (any_movie .and. is_digit(name(1:1)) .and. is_digit(name(2:2))) then
                    ! Daten einer Spur: zwei Ziffern für die Spur, dann „dc" oder „db" (Bild) oder „wb" (Ton).
                    stream = 10 * (iachar(name(1:1)) - iachar("0")) + iachar(name(2:2)) - iachar("0")
                    if (stream == video_stream .and. (name(3:4) == "dc" .or. name(3:4) == "db")) then
                        call add_frame(place + 8, length)
                    else if (stream == audio_stream .and. name(3:4) == "wb" .and. length > 0) then
                        call add_audio(place + 8, length)
                    end if
                end if
                ! Abschnitte beginnen an geraden Stellen.
                place = place + 8 + length + mod(length, 2_int64)
            end do
        end subroutine walk

        subroutine add_frame(place, length)
            integer(int64), intent(in) :: place, length

            integer(int64), allocatable :: more_places(:)
            integer, allocatable :: more_bytes(:)

            if (self%frame_count >= MAX_FRAMES) then
                call limit_miss("Videobilder", 1, MAX_FRAMES)
                return
            end if
            if (length > MAX_FRAME_BYTES) then
                call limit_miss("Videobild-Bytes", 1, MAX_FRAME_BYTES)
                return
            end if
            if (self%frame_count == size(self%frame_bytes)) then
                allocate (more_places(2 * self%frame_count), more_bytes(2 * self%frame_count))
                more_places(:self%frame_count) = self%frame_place
                more_bytes(:self%frame_count) = self%frame_bytes
                call move_alloc(more_places, self%frame_place)
                call move_alloc(more_bytes, self%frame_bytes)
            end if
            self%frame_count = self%frame_count + 1
            self%frame_place(self%frame_count) = place
            self%frame_bytes(self%frame_count) = int(length)
        end subroutine add_frame

        subroutine add_audio(place, length)
            integer(int64), intent(in) :: place, length

            integer(int64), allocatable :: more_places(:)
            integer, allocatable :: more_bytes(:)

            if (length > MAX_FRAME_BYTES) then
                call limit_miss("Videotonblock-Bytes", 1, MAX_FRAME_BYTES)
                return
            end if
            if (audio_chunks == size(audio_bytes)) then
                allocate (more_places(2 * audio_chunks), more_bytes(2 * audio_chunks))
                more_places(:audio_chunks) = audio_place
                more_bytes(:audio_chunks) = audio_bytes
                call move_alloc(more_places, audio_place)
                call move_alloc(more_bytes, audio_bytes)
            end if
            audio_chunks = audio_chunks + 1
            audio_place(audio_chunks) = place
            audio_bytes(audio_chunks) = int(length)
            total_audio = total_audio + length
        end subroutine add_audio

        subroutine give_up(reason)
            character(len=*), intent(in) :: reason

            character(len=:), allocatable :: kept

            kept = reason
            call self%close()
            error = kept
        end subroutine give_up

        ! Vier Zeichen an der Stelle place der Datei (ab 1); leer, wenn dort nichts mehr steht.
        function tag(place) result(text)
            integer(int64), intent(in) :: place
            character(len=4) :: text

            integer :: io

            text = ""
            if (place < 1 .or. place + 3 > self%file_size) return
            read (self%unit, pos=place, iostat=io) text
            if (io /= 0) text = ""
        end function tag

        ! Zahl aus vier Bytes ohne Vorzeichen, niederwertiges zuerst; -1 außerhalb der Datei.
        function number(place) result(value)
            integer(int64), intent(in) :: place
            integer(int64) :: value

            integer(c_int8_t) :: raw(4)
            integer :: io

            value = -1
            if (place < 1 .or. place + 3 > self%file_size) return
            read (self%unit, pos=place, iostat=io) raw
            if (io /= 0) return
            value = iand(int(raw(1), int64), 255_int64) + shiftl(iand(int(raw(2), int64), 255_int64), 8) &
                    + shiftl(iand(int(raw(3), int64), 255_int64), 16) + shiftl(iand(int(raw(4), int64), 255_int64), 24)
        end function number

        function short(place) result(value)
            integer(int64), intent(in) :: place
            integer :: value

            integer(c_int8_t) :: raw(2)
            integer :: io

            value = -1
            if (place < 1 .or. place + 1 > self%file_size) return
            read (self%unit, pos=place, iostat=io) raw
            if (io /= 0) return
            value = iand(int(raw(1)), 255) + 256 * iand(int(raw(2)), 255)
        end function short

    end subroutine open_movie

    ! Die Bytes des Bilds number (ab 1): eine vollständige JPEG-Datei. Leer, wenn es das Bild nicht gibt, es nicht
    ! lesbar ist oder das vorige stehen bleiben soll.
    subroutine read_frame(self, number, bytes)
        class(avi_movie), intent(in) :: self
        integer, intent(in) :: number
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)

        integer :: status

        if (.not. self%ready .or. number < 1 .or. number > self%frame_count) then
            allocate (bytes(0))
            return
        end if
        allocate (bytes(self%frame_bytes(number)))
        if (size(bytes) == 0) return
        read (self%unit, pos=self%frame_place(number), iostat=status) bytes
        if (status /= 0) then
            deallocate (bytes)
            allocate (bytes(0))
        end if
    end subroutine read_frame

    ! Dauer des Videos in Sekunden.
    pure function seconds(self) result(duration)
        class(avi_movie), intent(in) :: self
        real(c_float) :: duration

        duration = real(self%frame_count, c_float) * self%frame_seconds
    end function seconds

    subroutine close_movie(self)
        class(avi_movie), intent(inout) :: self

        if (self%unit /= -1) close (self%unit)
        self%unit = -1
        self%ready = .false.
        self%frame_count = 0
        self%width = 0
        self%height = 0
        self%audio_rate = 0
        self%audio_channels = 0
        self%audio_bits = 0
        if (allocated(self%frame_place)) deallocate (self%frame_place, self%frame_bytes)
        if (allocated(self%audio)) deallocate (self%audio)
    end subroutine close_movie

    pure function is_digit(letter) result(yes)
        character(len=1), intent(in) :: letter
        logical :: yes

        yes = letter >= "0" .and. letter <= "9"
    end function is_digit

    pure function uppercase(text) result(upper)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: upper

        integer :: i

        upper = text
        do i = 1, len(text)
            if (text(i:i) >= "a" .and. text(i:i) <= "z") upper(i:i) = achar(iachar(text(i:i)) - 32)
        end do
    end function uppercase

    ! Dieselben Zeichen, wobei alles, was sich nicht drucken lässt, ein Punkt ist.
    pure function printable(text) result(clean)
        character(len=*), intent(in) :: text
        character(len=len(text)) :: clean

        integer :: i

        clean = text
        do i = 1, len(text)
            if (iachar(text(i:i)) < 32 .or. iachar(text(i:i)) > 126) clean(i:i) = "."
        end do
    end function printable

end module avi_file
