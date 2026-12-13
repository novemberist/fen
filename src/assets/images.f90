! Bilder aus Dateien oder aus Bytes im Speicher (PNG und JPEG; sonst nur die eigenen Mipketten .fmip), entpackt zu
! Bildpunkten mit rot, grün, blau und Deckkraft. Hier geschieht nur die Rechenarbeit; sie darf in einem Thread neben
! dem Hauptprogramm laufen. Texturen daraus macht textures.f90. Graustufen-PNG und PNG mit 16 Bit je Kanal liefert
! SDL falsch; was hier dagegen geschieht, steht bei exact_gray_palette und decode_png16. Nur `save_png_atomic`
! schreibt Dateien und gehört deshalb in den Hauptthread (die übrige Rechenarbeit darf daneben laufen).
module images
    use :: image_sources
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_f_pointer, c_float, c_int, c_int8_t, c_int16_t, c_loc, c_null_ptr, &
                                           c_ptr, c_size_t, c_intptr_t
    use, intrinsic :: iso_fortran_env, only: int32, int64, real64
    use :: byte_crc32, only: crc32
    use :: convert_inflate, only: inflate
    use :: scratch_files, only: scratch_claim, scratch_discard, scratch_publish
    use :: sdl3_error, only: sdl_get_error
    use :: threads, only: text_lock
    use :: sdl3_image, only: img_load_jpg_io, img_load_png_io
    use :: sdl3_pixels, only: SDL_PIXELFORMAT_ABGR8888, sdl_color, sdl_palette, sdl_set_palette_colors
    use :: sdl3_stdinc, only: f_c_str
    use :: sdl3_surface, only: sdl_convert_surface, sdl_create_surface, sdl_create_surface_from, sdl_destroy_surface, &
                               sdl_get_surface_palette, sdl_save_png, sdl_surface
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_DECODE
    use :: mip_format, only: mip_layout,mip_signature,mip_prefix,mip_header,mip_payload,half_value, &
        MIP_HEADER_SIZE,MIP_MAX_HEADER,MIP_MAX_PAYLOAD,MIP_FORMAT_RGBA8,MIP_FORMAT_RGBA16F
    use :: procedural_recipe, only: texture_recipe, recipe_from_floats, generate_fields, RECIPE_FLOATS, &
        MAX_TEXTURE_NODES, MAX_TEXTURE_STOPS, MAX_TEXTURE_SIDE
    use :: procedural_wood, only: WOOD_DEFAULTS, WOOD_VALUES
    use :: derived_maps, only: derive_height_maps, map_byte, srgb_byte
    use :: image_names, only: brief_image_name, RECIPE_PREFIX
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private

    public :: save_png_claimed, encode_png_claimed
    public :: decoded_image, decode_file, decode_bytes, image_key, embedded_name, image_key_into, embedded_name_into, write_png, save_png_atomic, png_complete_file, &
        png_next_position, read_recipe_name, recipe_name_number

    integer, parameter, public :: CHANNELS = 4
    ! Name einer gepackten Oberflächenkarte aus drei Graubildern, pack:<Verdeckung>|<Rauheit>|<Metall>.
    character(len=*), parameter, public :: PACK_PREFIX = "pack:"
    ! Name eines Schichtbilds aus mehreren Bildern, layers:<Bild 1>|<Bild 2>|… (Programmkarten 1 und 2,
    ! Schichten in dieser Folge). decode_layers legt sie untereinander (layers Schichten zu height / layers Zeilen).
    character(len=*), parameter, public :: LAYERS_PREFIX = "layers:"
    ! Anfang eines PNG (137 80 78 71 13 10 26 10) und die Typen seiner Pflichtblöcke: IHDR zuerst, Bilddaten in
    ! IDAT, Schluss IEND.
    integer(c_int8_t), parameter :: PNG_SIGNATURE(8) = int([-119, 80, 78, 71, 13, 10, 26, 10], c_int8_t)
    integer(c_int8_t), parameter :: PNG_IHDR(4) = int([73, 72, 68, 82], c_int8_t)
    integer(c_int8_t), parameter :: PNG_IDAT(4) = int([73, 68, 65, 84], c_int8_t)
    integer(c_int8_t), parameter :: PNG_IEND(4) = int([73, 69, 78, 68], c_int8_t)
    ! Prüfsumme des Schlussblocks IEND: ein fester Wert der PNG-Spezifikation (keine Nutzdaten).
    integer(int64), parameter :: PNG_IEND_CRC = int(z'AE426082', int64)
    ! Größte Nutzdatenlänge eines Blocks (2^31 - 1, PNG-Spezifikation). Eine größere Zahl in den vier Längenbytes ist
    ! keine gültige Blocklänge und wird verworfen, statt in die Rechnung zu gehen.
    integer(int64), parameter :: PNG_MAX_CHUNK = 2147483647_int64
    ! Bytefolge rot, grün, blau, alpha auf Little-Endian-Rechnern. SDL_PIXELFORMAT_RGBA32 des Bindings ist
    ! dafür nicht brauchbar: Dessen Präprozessor-Abfrage der Byte-Reihenfolge wählt immer den Big-Endian-Zweig.
    integer(c_int), parameter :: PIXELFORMAT_RGBA_BYTES = int(SDL_PIXELFORMAT_ABGR8888, c_int)
    ! So viele Bildpunkte gehen höchstens in die mittlere Farbe eines Bildes ein (mean_color).
    integer, parameter :: MEAN_SAMPLES = 65536
    ! PNG-Farbtypen im Kopf (IHDR): Graustufen und RGB.
    integer, parameter :: PNG_GRAY = 0, PNG_RGB = 2
    ! Größte entpackte Zeilendaten eines selbst gelesenen PNG mit 16 Bit (so viel nimmt inflate höchstens).
    integer(int64), parameter :: PNG16_MAX_RAW = 268435456_int64
    ! Maße im Kopf gegen die Dateigröße: SDL3_image legt die Surface aus den Maßen des Kopfs an, bevor es Bilddaten
    ! liest; eine winzige Datei mit riesigen Maßen im Kopf belegte sonst Gigabytes. Abgelehnt wird vorher, was mehr
    ! Bildpunkte nennt als 16384² oder als die Datei bei bester Packung tragen kann (Bildpunkte je Byte): PNG 16384
    ! (deflate höchstens 1:1032 bei 1 Bit je Bildpunkt), JPEG 4096 (gleichförmige 8×8-Blöcke brauchen progressiv rund
    ! 1 Bit; arithmetisch kodierte könnten darüber liegen).
    integer(int64), parameter :: MAX_DECODE_PIXELS = 268435456_int64
    integer(int64), parameter :: PNG_INPUT_LIMIT = 512_int64 * 1024 * 1024
    ! So viele Bytes vom Anfang liest decode_file für diese Prüfung (JPEG: Segmente vor dem Bildkopf, etwa EXIF).
    integer, parameter :: HEAD_BYTES = 65536
    ! Bildformate, die die Engine liest (image_format): PNG und JPEG. Alles andere (GIF, QOI, PNM, TIFF, WebP, SVG …,
    ! was SDL3_image sonst läse) wird abgelehnt, bevor SDL es sieht; SDL bekommt jedes Bild über den Leser genau
    ! seines Formats, nie über die Erkennung von SDL3_image. FORMAT_NONE: abgelehnt, die Meldung ist gedruckt.
    integer, parameter :: FORMAT_NONE = 0, FORMAT_PNG = 1, FORMAT_JPEG = 2
    character(len=*), parameter :: READ_FORMATS = "lesbar sind PNG und JPEG"
    ! Lage der sieben Durchgänge von Adam7 (Interlace): erste Spalte, erste Zeile, Schritt je Spalte und Zeile.
    ! Durchgang 0 ist das Bild ohne Interlace.
    integer, parameter :: PASS_X(0:7) = [0, 0, 4, 0, 2, 0, 1, 0], PASS_Y(0:7) = [0, 0, 0, 4, 0, 2, 0, 1], &
                          PASS_DX(0:7) = [1, 8, 8, 4, 4, 2, 2, 1], PASS_DY(0:7) = [1, 8, 8, 8, 4, 4, 2, 2]

    ! Was vor SDL3_image aus dem Anfang einer PNG-Datei gelesen wird (png_head_of): Kopf und ob vor den Bilddaten
    ! ein tRNS-Block steht. color -1: keine PNG-Datei.
    type :: png_head
        integer :: width = 0, height = 0, depth = 0, color = -1, interlace = 0
        logical :: valid_coding = .false., keyed = .false.
    end type png_head

    interface
        ! Das Binding hat kein Modul für SDL_IOStream; diese eine Funktion genügt, um Bilder aus dem Speicher zu lesen.
        function sdl_io_from_const_mem(memory, size) bind(C, name="SDL_IOFromConstMem") result(stream)
            import :: c_ptr, c_size_t
            implicit none
            type(c_ptr), value, intent(in) :: memory
            integer(c_size_t), value, intent(in) :: size
            type(c_ptr) :: stream
        end function sdl_io_from_const_mem
        ! Ebenso für Dateien: Die Leser je Format (IMG_LoadPNG_IO …) nehmen nur Ströme.
        function sdl_io_from_file(file, mode) bind(C, name="SDL_IOFromFile") result(stream)
            import :: c_char, c_ptr
            implicit none
            character(kind=c_char), intent(in) :: file(*), mode(*)
            type(c_ptr) :: stream
        end function sdl_io_from_file
        function sdl_close_io(stream) bind(C, name="SDL_CloseIO") result(closed)
            import :: c_bool, c_ptr
            implicit none
            type(c_ptr), value, intent(in) :: stream
            logical(c_bool) :: closed
        end function sdl_close_io
    end interface

    ! Ein entpacktes Bild. rows zeigt in den Speicher der Surface: (Byte der Zeile, Zeile), oberste Zeile zuerst;
    ! eine Zeile kann länger sein, als das Bild breit ist. translucent: Es gibt Bildpunkte, die nicht voll decken.
    ! mean: mittlere Farbe, linear. Wer das Bild nicht mehr braucht, ruft release.
    type :: decoded_image
        type(source_list) :: origin
        type(c_ptr) :: surface = c_null_ptr
        integer(c_int8_t), pointer :: rows(:, :) => null()
        integer :: width = 0
        integer :: height = 0
        logical :: translucent = .false.
        real(c_float) :: mean(3) = 0.5_c_float
        ! Wie Surface ein expliziter Besitzer: flache Übergabe, danach alten Datensatz leeren.
        type(mip_layout) :: mips
        integer(c_int8_t), pointer, contiguous :: mip_pixels(:) => null()
        ! Texelformat und Würfelform gelieferter Mipketten (MIP_FORMAT_*); sonst RGBA8, zweidimensional.
        integer :: mip_format = MIP_FORMAT_RGBA8
        logical :: mip_cube = .false.
        ! Zahl der Schichten eines Schichtbilds (layers:…, untereinander, je height / layers Zeilen) und die
        ! Bildpunkte seiner Einzelbilder vor dem Angleichen (für die Speicherregel und die Ladezeile); sonst 1 und 0.
        integer :: layers = 1
        integer(int64) :: layer_source_pixels = 0
    contains
        procedure :: valid
        procedure :: bytes
        procedure :: release
    end type decoded_image

    abstract interface
        function image_reader(path) result(image)
            import decoded_image
            character(len=*), intent(in) :: path
            type(decoded_image) :: image
        end function
    end interface
    public :: snapshot_image, worker_image
    public :: checked_png, png_dimensions, decode_plain_file

contains

    ! Liest und entpackt die Bilddatei path; bei Fehlern gibt es eine Meldung und ein ungültiges Bild. Ein Name
    ! pack:<r>|<g>|<b> (Kartenregel set-model-maps) packt drei Graubilder zu einer Oberflächenkarte (decode_packed).
    function decode_file(path, reader) result(image)
        procedure(image_reader), optional :: reader
        character(len=*), intent(in) :: path
        type(decoded_image) :: image

        if (len(path) > len(PACK_PREFIX)) then
            if (path(:len(PACK_PREFIX)) == PACK_PREFIX) then
                image = decode_packed(path, reader)
                return
            end if
        end if
        if (len(path) > len(LAYERS_PREFIX)) then
            if (path(:len(LAYERS_PREFIX)) == LAYERS_PREFIX) then
                image = decode_layers(path, reader)
                return
            end if
        end if
        image = read_part(path, reader)
    end function decode_file

    function snapshot_image(path) result(image)
        character(*), intent(in) :: path
        type(decoded_image) :: image
        type(image_bytes), pointer :: bytes
        bytes=>snapshot(path,need_bytes=.true.)
        call decode_snapshot(bytes, image)
    end function

    ! Der Vorlader hat einen eigenen Deskriptor und berührt keine Rundenbytes.
    function worker_image(path) result(image)
        character(*), intent(in) :: path
        type(decoded_image) :: image
        type(image_bytes) :: bytes
        call read_snapshot(path,bytes)
        call decode_snapshot(bytes, image)
    end function

    subroutine decode_snapshot(bytes, image)
        type(image_bytes), intent(in) :: bytes
        type(decoded_image), intent(out) :: image

        if (allocated(bytes%data)) then
            image = decode_bytes(bytes%source%path, bytes%data)
        else
            call report_unreadable(bytes%source%path)
        end if
        ! Auch beim Ersatzbild braucht F6 die Quelle, um eine später lesbare Datei zu erkennen.
        allocate(image%origin%files(1))
        image%origin%files(1) = bytes%source
    end subroutine

    subroutine report_unreadable(path)
        character(*), intent(in) :: path
        call text_lock%lock()
        print '(3a)', "Textur nicht ladbar (", brief_image_name(path), "): Datei fehlt, ist leer oder nicht lesbar"
        call text_lock%unlock()
    end subroutine

    function read_part(path, reader) result(image)
        character(len=*), intent(in) :: path
        procedure(image_reader), optional :: reader
        type(decoded_image) :: image
        if (present(reader).and.index(path,'recipe:')/=1) then
            image = reader(path)
        else
            image = decode_plain_file(path)
        end if
    end function read_part

    ! Schichtbild aus bis zu acht Bildern (layers:<a>|<b>|…), untereinander in der Folge der Liste, alle Kanäle.
    ! Ungleiche Größen werden je Achse auf das größte Maß gebracht (bilinear wie decode_packed, je Kanal); gleiche Größen
    ! bleiben unverändert. Speicherregel: Belegt das angeglichene Schichtbild mehr als das Doppelte der Bildpunkte seiner
    ! Einzelbilder, gibt es eine Meldung mit den Zahlen und ein ungültiges Bild (dann das Ersatzbild des Caches); ebenso
    ! bei einem unlesbaren Bild, einer gelieferten Mipkette (FMIP) oder einem Würfel: Die gibt es nur mit einer Schicht.
    function decode_layers(name, reader) result(image)
        procedure(image_reader), optional :: reader
        character(len=*), intent(in) :: name
        type(decoded_image) :: image

        integer, parameter :: MOST = 8
        type(decoded_image) :: parts(MOST)
        type(sdl_surface), pointer :: surface
        integer(c_int8_t), pointer :: rows(:, :)
        character(len=:), allocatable :: rest
        integer :: count, bar, k, width, height
        integer(int64) :: sources, total
        logical :: failed

        failed = .false.
        count = 0
        rest = name(len(LAYERS_PREFIX) + 1:)
        do
            bar = index(rest, "|")
            if (count == MOST) then
                call text_lock%lock()
                print '(3a, i0, a)', "Textur nicht ladbar (", brief_image_name(name), "): höchstens ", MOST, " Schichten"
                call text_lock%unlock()
                failed = .true.
                exit
            end if
            count = count + 1
            if (bar == 0) then
                parts(count) = read_part(rest, reader)
            else
                parts(count) = read_part(rest(:bar - 1), reader)
                rest = rest(bar + 1:)
            end if
            if (.not. parts(count)%valid()) then
                failed = .true.
            else if (parts(count)%mips%valid .or. parts(count)%mip_cube) then
                call text_lock%lock()
                print '(3a)', "Textur nicht ladbar (", brief_image_name(name), "): Schichtbilder aus mehreren Bildern nehmen keine " // &
                    "gelieferten Mipketten (FMIP) und keine Würfel"
                call text_lock%unlock()
                failed = .true.
            end if
            if (bar == 0) exit
        end do
        width = 1; height = 1; sources = 0
        do k = 1, count
            if (.not. parts(k)%valid()) cycle
            width = max(width, parts(k)%width)
            height = max(height, parts(k)%height)
            sources = sources + int(parts(k)%width, int64) * parts(k)%height
        end do
        total = int(width, int64) * height * count
        if (.not. failed .and. (total > 2_int64 * sources .or. total > MAX_DECODE_PIXELS)) then
            call text_lock%lock()
            print '(3a, 4(i0, a))', "Schichtbild nicht ladbar (", brief_image_name(name), "): ", count, " Schichten zu ", width, " × ", &
                height, " belegen ", total, " Bildpunkte"
            call text_lock%unlock()
            print '(a, i0, a)', "  mehr als das Doppelte der Einzelbilder (", sources, &
                " Bildpunkte); gleich große Bilder wählen. Ersatzbild."
            failed = .true.
        end if
        if (.not. failed) then
            image%surface = sdl_create_surface(int(width, c_int), int(height * count, c_int), PIXELFORMAT_RGBA_BYTES)
            if (.not. c_associated(image%surface)) then
                call text_lock%lock()
                print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): ", sdl_get_error()
                call text_lock%unlock()
                failed = .true.
            end if
        end if
        if (.not. failed) then
            call c_f_pointer(image%surface, surface)
            call c_f_pointer(surface%pixels, rows, [int(surface%pitch), height * count])
            do k = 1, count
                call fit_layer(parts(k)%rows, parts(k)%width, parts(k)%height, rows, (k - 1) * height, width, height)
            end do
            call adopt_surface(image, name)
            if (image%valid()) then
                image%layers = count
                image%layer_source_pixels = sources
            end if
        end if
        do k = 1, count
            if(allocated(parts(k)%origin%files)) then
                if(.not.allocated(image%origin%files)) allocate(image%origin%files(0))
                image%origin%files=[image%origin%files,parts(k)%origin%files]
            end if
            call parts(k)%release()
        end do
    end function decode_layers

    ! Alle vier Kanäle eines Bilds in die Schicht ab Zeile offset + 1 des Ziels (width x height je Schicht, je
    ! Achse mindestens so groß wie die Quelle); gleiche Größe unverändert, sonst bilinear wie pack_channel.
    pure subroutine fit_layer(source, source_width, source_height, rows, offset, width, height)
        integer(c_int8_t), intent(in) :: source(:, :)
        integer, intent(in) :: source_width, source_height, offset, width, height
        integer(c_int8_t), intent(inout) :: rows(:, :)

        integer :: x, y, x0, x1, y0, y1, level, channel
        real(real64) :: wx, wy, value

        if (source_width == width .and. source_height == height) then
            do y = 1, height
                rows(:CHANNELS * width, offset + y) = source(:CHANNELS * width, y)
            end do
            return
        end if
        do y = 1, height
            call layer_axis(y, source_height, height, y0, y1, wy)
            do x = 1, width
                call layer_axis(x, source_width, width, x0, x1, wx)
                do channel = 1, CHANNELS
                    value = (1.0_real64 - wy) * ((1.0_real64 - wx) * texel(x0, y0, channel) &
                                                 + wx * texel(x1, y0, channel)) &
                            + wy * ((1.0_real64 - wx) * texel(x0, y1, channel) + wx * texel(x1, y1, channel))
                    level = nint(min(max(value, 0.0_real64), 255.0_real64))
                    rows(CHANNELS * (x - 1) + channel, offset + y) = int(level - merge(256, 0, level >= 128), c_int8_t)
                end do
            end do
        end do

    contains

        pure subroutine layer_axis(at, source_size, target, low, high, frac)
            integer, intent(in) :: at, source_size, target
            integer, intent(out) :: low, high
            real(real64), intent(out) :: frac

            real(real64) :: f

            f = (real(at - 1, real64) + 0.5_real64) * real(source_size, real64) / real(target, real64) - 0.5_real64
            f = min(max(f, 0.0_real64), real(source_size - 1, real64))
            low = int(floor(f)) + 1
            high = min(low + 1, source_size)
            frac = f - real(low - 1, real64)
        end subroutine layer_axis

        pure real(real64) function texel(px, py, channel)
            integer, intent(in) :: px, py, channel

            texel = real(iand(int(source(CHANNELS * (px - 1) + channel, py)), 255), real64)
        end function texel
    end subroutine fit_layer

    ! Gepackte Oberflächenkarte aus bis zu drei Bildern (Verdeckung, Rauheit, Metall; je Bild zählt R, bei Graubildern
    ! also der Grauwert). Ein leerer Platz ist 255 (der Wert der Oberfläche wirkt dann allein), A ist 255. Ungleiche
    ! Größen werden je Achse auf das größte Maß gebracht, bilinear an der Mitte des Zielbildpunkts mit geklemmten Rändern
    ! (dieselbe Formel wie ao_maps, wachsende Achse); gleiche Größen werden unverändert übernommen. Ein Thread, kein
    ! Stück parallel: Gepackt wird je Bild einmal je Cache (Schlüssel ist der ganze Name). Ein Bild, das sich nicht lesen
    ! lässt, macht die ganze Karte ungültig (Meldung des Bilds, danach das Ersatzbild des Caches), wie eine fehlende Karte.
    function decode_packed(name, reader) result(image)
        procedure(image_reader), optional :: reader
        character(len=*), intent(in) :: name
        type(decoded_image) :: image

        type(decoded_image) :: parts(3)
        type(sdl_surface), pointer :: surface
        integer(c_int8_t), pointer :: rows(:, :)
        integer :: first, bar, k, width, height, x, y, sizes(2, 3)
        integer(int64) :: largest
        character(len=:), allocatable :: sources(:)
        logical :: present_part(3), failed

        allocate (character(len=len(name)) :: sources(3))
        sources = ""
        first = len(PACK_PREFIX) + 1
        do k = 1, 3
            bar = index(name(first:), "|")
            if (k < 3) then
                if (bar == 0) then
                    call text_lock%lock()
                    print '(3a)', "Textur nicht ladbar (", brief_image_name(name), "): pack: braucht drei Plätze <r>|<g>|<b>"
                    call text_lock%unlock()
                    return
                end if
                sources(k) = name(first:first + bar - 2)
                first = first + bar
            else
                if (bar /= 0) then
                    call text_lock%lock()
                    print '(3a)', "Textur nicht ladbar (", brief_image_name(name), "): pack: braucht drei Plätze <r>|<g>|<b>"
                    call text_lock%unlock()
                    return
                end if
                sources(k) = name(first:)
            end if
        end do
        failed = .false.
        sizes = 0
        largest = 0
        do k = 1, 3
            present_part(k) = len_trim(sources(k)) > 0
            if (.not. present_part(k)) cycle
            parts(k) = read_part(trim(sources(k)), reader)
            if (.not. parts(k)%valid()) then
                failed = .true.
                cycle
            end if
            if (parts(k)%mip_format /= MIP_FORMAT_RGBA8 .or. parts(k)%mip_cube) then
                call text_lock%lock()
                print '(3a)', "Textur nicht ladbar (", brief_image_name(trim(sources(k))), "): pack: nur Bilder mit 8 Bit je Kanal, keine Würfel"
                call text_lock%unlock()
                failed = .true.
                cycle
            end if
            sizes(:, k) = [parts(k)%width, parts(k)%height]
            largest = max(largest, int(parts(k)%width, int64) * parts(k)%height)
        end do
        width = max(1, maxval(sizes(1, :)))
        height = max(1, maxval(sizes(2, :)))
        if (.not. failed .and. int(width, int64) * height > min(MAX_DECODE_PIXELS, 4_int64 * max(largest, 1_int64))) then
            call text_lock%lock()
            print '(3a, 2(i0, a))', "Textur nicht ladbar (", brief_image_name(name), "): gepackt ", width, " x ", height, &
                " Bildpunkte, über dem Vierfachen des größten Bilds"
            call text_lock%unlock()
            failed = .true.
        end if
        if (.not. failed) then
            image%surface = sdl_create_surface(int(width, c_int), int(height, c_int), PIXELFORMAT_RGBA_BYTES)
            if (.not. c_associated(image%surface)) then
                call text_lock%lock()
                print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): ", sdl_get_error()
                call text_lock%unlock()
                failed = .true.
            end if
        end if
        if (.not. failed) then
            call c_f_pointer(image%surface, surface)
            call c_f_pointer(surface%pixels, rows, [int(surface%pitch), height])
            do y = 1, height
                do x = 1, width
                    rows(CHANNELS * (x - 1) + 4, y) = -1_c_int8_t
                end do
            end do
            do k = 1, 3
                if (present_part(k)) then
                    call pack_channel(parts(k)%rows, parts(k)%width, parts(k)%height, rows, k, width, height)
                else
                    do y = 1, height
                        do x = 1, width
                            rows(CHANNELS * (x - 1) + k, y) = -1_c_int8_t
                        end do
                    end do
                end if
            end do
            call adopt_surface(image, name)
        end if
        do k = 1, 3
            if(allocated(parts(k)%origin%files)) then
                if(.not.allocated(image%origin%files)) allocate(image%origin%files(0))
                image%origin%files=[image%origin%files,parts(k)%origin%files]
            end if
            call parts(k)%release()
        end do
    end function decode_packed

    ! R des Quellbilds als Kanal channel des Ziels (width x height, je Achse mindestens so groß wie die Quelle).
    pure subroutine pack_channel(source, source_width, source_height, rows, channel, width, height)
        integer(c_int8_t), intent(in) :: source(:, :)
        integer, intent(in) :: source_width, source_height, channel, width, height
        integer(c_int8_t), intent(inout) :: rows(:, :)

        integer :: x, y, x0, x1, y0, y1, level
        real(real64) :: fx, fy, wx, wy, value

        if (source_width == width .and. source_height == height) then
            do y = 1, height
                do x = 1, width
                    rows(CHANNELS * (x - 1) + channel, y) = source(CHANNELS * (x - 1) + 1, y)
                end do
            end do
            return
        end if
        do y = 1, height
            call axis(y, source_height, height, y0, y1, wy)
            do x = 1, width
                call axis(x, source_width, width, x0, x1, wx)
                value = (1.0_real64 - wy) * ((1.0_real64 - wx) * texel(x0, y0) + wx * texel(x1, y0)) &
                        + wy * ((1.0_real64 - wx) * texel(x0, y1) + wx * texel(x1, y1))
                level = nint(min(max(value, 0.0_real64), 255.0_real64))
                rows(CHANNELS * (x - 1) + channel, y) = int(level - merge(256, 0, level >= 128), c_int8_t)
            end do
        end do

    contains

        pure subroutine axis(at, source_size, target, low, high, frac)
            integer, intent(in) :: at, source_size, target
            integer, intent(out) :: low, high
            real(real64), intent(out) :: frac

            real(real64) :: f

            f = (real(at - 1, real64) + 0.5_real64) * real(source_size, real64) / real(target, real64) - 0.5_real64
            f = min(max(f, 0.0_real64), real(source_size - 1, real64))
            low = int(floor(f)) + 1
            high = min(low + 1, source_size)
            frac = f - real(low - 1, real64)
        end subroutine axis

        pure real(real64) function texel(px, py)
            integer, intent(in) :: px, py

            texel = real(iand(int(source(CHANNELS * (px - 1) + 1, py)), 255), real64)
        end function texel
    end subroutine pack_channel

    ! Eine einzelne Bilddatei (decode_file ohne pack:).
    function decode_plain_file(path) result(image)
        character(len=*), intent(in) :: path
        type(decoded_image) :: image

        type(load_scope) :: load_watch
        logical :: recognized
        integer(c_int8_t), allocatable :: start(:)
        integer(int64) :: file_bytes
        integer :: format
        type(c_ptr) :: stream

        call load_enter(load_watch, LOAD_TIME_DECODE)
        ! Bildname aus einem Rezept (recipe:1;…): das Bild aus dem Namen gerechnet statt aus einer Datei.
        ! Die einzige Stelle, die diese Namen deutet; decode_file, layers: und pack: lesen alle hierüber.
        if (len(path) > len(RECIPE_PREFIX)) then
            if (path(:len(RECIPE_PREFIX)) == RECIPE_PREFIX) then
                image = decode_recipe_name(path)
                return
            end if
        end if
        if(len(path)>=5) then
            if(path(len(path)-4:)=='.fmip') then
                image=decode_mip_file(path,recognized)
                if(recognized) return
            end if
        end if
        ! Der Anfang der Datei einmal gelesen: für das Format, die Maße im Kopf (too_large) und den Weg der PNG mit 16 Bit.
        call read_head(path, start, file_bytes)
        if (.not. allocated(start)) then
            call report_unreadable(path)
            return
        end if
        format = image_format(start, path)
        if (format == FORMAT_NONE) return
        if (too_large(start, file_bytes, format, path)) return
        if (format == FORMAT_PNG .and. file_bytes > PNG_INPUT_LIMIT) then
            call text_lock%lock()
            print '(3a)', "Textur nicht ladbar (", brief_image_name(path), "): PNG-Datei über Speichergrenze"
            call text_lock%unlock()
            return
        end if
        ! Graustufen und RGB mit 16 Bit gehen über decode_bytes, das dafür die ganze Datei sehen muss.
        if (format == FORMAT_PNG) then
            if (png_corrected(path, start, file_bytes, image)) return
        end if
        stream = sdl_io_from_file(f_c_str(path), f_c_str("rb"))
        if (.not. c_associated(stream)) then
            image = decode_surface(c_null_ptr, path, 0)
            return
        end if
        ! Schließen erst nach decode_surface: Dessen Meldung liest den Fehler von SDL.
        image = decode_surface(load_format(stream, format), path, 0)
        if (sdl_close_io(stream)) continue
    end function decode_plain_file

    ! Bild aus einem Bildnamen recipe:1;<B>x<H>;<Kanal>;<seed>;<n>;<s>;<Werte>. Eine Kachel auf dem Torus B × H
    ! (generate_fields tastet bei i/B, j/H ab; keine doppelte Randzeile, gelesen wird mit :repeat). Kanal value: Wert
    ! des Höhenausgangs (fields(4)) als Grau, linear; color: Farbe der Rampe aus den Float-Werten nach sRGB; normal:
    ! Normalenkarte aus derive_height_maps (AO aus). Alpha immer 255. Ein ungültiger Name gibt eine Meldung und ein ungültiges Bild (Ersatzbild), wie eine fehlende Datei.
    function decode_recipe_name(name) result(image)
        character(len=*), intent(in) :: name
        type(decoded_image) :: image

        type(texture_recipe) :: recipe
        type(sdl_surface), pointer :: surface
        integer(c_int8_t), pointer :: rows(:, :)
        integer(c_int8_t), allocatable :: normals(:, :, :), packed(:, :, :)
        real(c_float), allocatable :: fields(:, :), ao(:)
        character(len=:), allocatable :: channel, error, short
        integer :: width, height, x, y, i, kind
        logical :: ok

        call read_recipe_name(name, recipe, width, height, channel, error)
        if (len(error) > 0) then
            call text_lock%lock()
            print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): ", error
            call text_lock%unlock()
            return
        end if
        call generate_fields(recipe, width, height, fields)
        ok = size(fields, 2) == width * height
        if (ok .and. channel == "normal") then
            allocate (ao(width * height))
            ao = 0
            call derive_height_maps(fields, ao, width, height, recipe%normal_strength, normals, packed)
            ok = size(normals, 2) == width .and. size(normals, 3) == height
        end if
        if (.not. ok) then
            call text_lock%lock()
            print '(3a)', "Textur nicht ladbar (", brief_image_name(name), "): Rezept nicht rechenbar"
            call text_lock%unlock()
            return
        end if
        image%surface = sdl_create_surface(int(width, c_int), int(height, c_int), PIXELFORMAT_RGBA_BYTES)
        if (.not. c_associated(image%surface)) then
            call text_lock%lock()
            print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): ", sdl_get_error()
            call text_lock%unlock()
            return
        end if
        call c_f_pointer(image%surface, surface)
        call c_f_pointer(surface%pixels, rows, [int(surface%pitch), height])
        ! Der Kanal einmal als Zahl, nicht je Bildpunkt als Text verglichen.
        kind = 3
        if (channel == "value") kind = 1
        if (channel == "color") kind = 2
        do y = 1, height
            do x = 1, width
                i = (y - 1) * width + x
                select case (kind)
                case (1)
                    rows(CHANNELS * (x - 1) + 1:CHANNELS * (x - 1) + 3, y) = map_byte(fields(4, i))
                case (2)
                    rows(CHANNELS * (x - 1) + 1, y) = srgb_byte(fields(1, i))
                    rows(CHANNELS * (x - 1) + 2, y) = srgb_byte(fields(2, i))
                    rows(CHANNELS * (x - 1) + 3, y) = srgb_byte(fields(3, i))
                case default
                    rows(CHANNELS * (x - 1) + 1:CHANNELS * (x - 1) + 3, y) = normals(1:3, x, y)
                end select
                rows(CHANNELS * x, y) = -1_c_int8_t
            end do
        end do
        ! Länge des Funktionsergebnisses liegt in gfortran statisch an der Aufrufstelle: unter text_lock berechnen.
        call text_lock%lock()
        short = brief_image_name(name)
        call text_lock%unlock()
        call adopt_surface(image, short)
    end function decode_recipe_name

    ! Liest einen Bildnamen recipe:1;… streng (ganze Zahlen ohne Vorzeichen außer seed, Werte nur in der Form
    ! -?Ziffern(.Ziffern)?(e[+-]Ziffern)?, endlich, Zahl der Werte genau wie die Grammatik verlangt). error ist leer, wenn
    ! recipe, width, height und channel gelten; sonst nennt es den Grund.
    subroutine read_recipe_name(name, recipe, width, height, channel, error)
        character(len=*), intent(in) :: name
        type(texture_recipe), intent(out) :: recipe
        integer, intent(out) :: width, height
        character(len=:), allocatable, intent(out) :: channel, error

        real(c_float), allocatable :: values(:)
        real(c_float) :: floats(RECIPE_FLOATS)
        character(len=:), allocatable :: fields(:)
        character(len=80) :: line
        integer :: count, seed, nodes, stops, expected, at, comma, i, cross
        integer(int64) :: number
        logical :: ok, wood

        width = 0; height = 0; channel = ""
        error = "kein Bildname recipe:1"
        if (len(name) <= len(RECIPE_PREFIX)) return
        if (name(:len(RECIPE_PREFIX)) /= RECIPE_PREFIX) return
        ! Zeichenvorrat der Form: kein Leerzeichen, kein | (Trenner von layers:/pack:), kein # (asset_path), kein /.
        error = "Bildname: Zeichen außerhalb von 0-9 a-z . , ; : + -"
        if (verify(name, "0123456789abcdefghijklmnopqrstuvwxyz.,;:+-") > 0) return
        error = "Bildname braucht sieben Felder 1;<B>x<H>;<Kanal>;<seed>;<n>;<s>;<Werte>"
        if (count_of(name, ";") /= 6) return
        call split_fields(name(len(RECIPE_PREFIX) + 1:), fields, count)
        call text_lock%lock()
        error = "Bildname: Fassung " // clipped(fields(1)) // " unbekannt (1)"
        call text_lock%unlock()
        if (trim(fields(1)) /= "1") return
        error = "Bildname: Größe <B>x<H> mit 1.." // "2048 je Achse"
        cross = index(fields(2), "x")
        if (cross < 2) return
        call whole_number(fields(2)(:cross - 1), .false., number, ok)
        if (.not. ok .or. number < 1 .or. number > MAX_TEXTURE_SIDE) return
        width = int(number)
        call whole_number(trim(fields(2)(cross + 1:)), .false., number, ok)
        if (.not. ok .or. number < 1 .or. number > MAX_TEXTURE_SIDE) return
        height = int(number)
        channel = trim(fields(3))
        call text_lock%lock()
        error = "Bildname: Kanal " // clipped(channel) // " (value, color, normal)"
        call text_lock%unlock()
        if (channel /= "value" .and. channel /= "color" .and. channel /= "normal") then
            channel = ""
            return
        end if
        error = "Bildname: seed ist eine ganze Zahl in int32"
        call whole_number(trim(fields(4)), .true., number, ok)
        if (.not. ok .or. number < -2147483648_int64 .or. number > 2147483647_int64) return
        seed = int(number)
        error = "Bildname: Zahl der Knoten 1..32"
        call whole_number(trim(fields(5)), .false., number, ok)
        if (.not. ok .or. number < 1 .or. number > MAX_TEXTURE_NODES) return
        nodes = int(number)
        error = "Bildname: Zahl der Rampenpunkte 2..8"
        call whole_number(trim(fields(6)), .false., number, ok)
        if (.not. ok .or. number < 2 .or. number > MAX_TEXTURE_STOPS) return
        stops = int(number)
        ! Werte: 20 je Knoten, 4 je Rampenpunkt, 16 Globalwerte, [19 Holz], Übergang und Farbraum, n Startwerte.
        associate (list => fields(7))
            count = 1
            do i = 1, len_trim(list)
                if (list(i:i) == ",") count = count + 1
            end do
            allocate (values(count))
            at = 1
            do i = 1, count
                comma = index(list(at:), ",")
                if (comma == 0) then
                    comma = len_trim(list) + 1
                else
                    comma = at + comma - 1
                end if
                call recipe_name_number(list(at:comma - 1), values(i), ok)
                if (.not. ok) then
                    error = "Bildname: Wert " // list(at:min(comma - 1, at + 23)) // " nicht in der Form " // &
                        "-?Ziffern(.Ziffern)?(e[+-]Ziffern)? oder nicht endlich"
                    return
                end if
                at = comma + 1
            end do
        end associate
        wood = .false.
        expected = 20 * nodes + 4 * stops + 16 + 2 + nodes
        if (count >= 20 * nodes) then
            do i = 1, nodes
                if (values(20 * (i - 1) + 1) == 22.0_c_float .or. values(20 * (i - 1) + 1) == 23.0_c_float) wood = .true.
            end do
        end if
        if (wood) expected = expected + WOOD_VALUES
        if (count /= expected) then
            write (line, '(a, i0, a, i0)') "Bildname: ", count, " Werte, verlangt sind ", expected
            error = trim(line)
            return
        end if
        floats = 0
        at = 0
        floats(1:20 * nodes) = values(at + 1:at + 20 * nodes); at = at + 20 * nodes
        floats(641:640 + 4 * stops) = values(at + 1:at + 4 * stops); at = at + 4 * stops
        floats(673:688) = values(at + 1:at + 16); at = at + 16
        if (wood) then
            floats(689:707) = values(at + 1:at + WOOD_VALUES); at = at + WOOD_VALUES
        else
            floats(689:707) = WOOD_DEFAULTS
        end if
        floats(708:709) = values(at + 1:at + 2); at = at + 2
        floats(710:709 + nodes) = values(at + 1:at + nodes)
        call recipe_from_floats(seed, nodes, stops, floats, recipe, ok)
        error = "Bildname: kein gültiges Rezept (Bereiche wie make-texture)"
        if (.not. ok) return
        error = ""
    end subroutine read_recipe_name

    ! Eine Zahl eines Bildnamens, streng: -?Ziffern(.Ziffern)?(e[+-]Ziffern)? (kein d, kein Leerzeichen, kein
    ! Komma, kein exponentloses 1-2), gelesen mit decimal='point' direkt in real(c_float) und endlich.
    subroutine recipe_name_number(text, value, ok)
        character(len=*), intent(in) :: text
        real(c_float), intent(out) :: value
        logical, intent(out) :: ok

        integer :: i, digits, status

        ok = .false.
        value = 0
        i = 1
        if (len(text) == 0 .or. len(text) > 40) return
        if (text(1:1) == "-") i = 2
        call skip_digits(digits)
        if (digits == 0) return
        if (i <= len(text)) then
            if (text(i:i) == ".") then
                i = i + 1
                call skip_digits(digits)
                if (digits == 0) return
            end if
        end if
        if (i <= len(text)) then
            if (text(i:i) /= "e") return
            i = i + 1
            if (i > len(text)) return
            if (text(i:i) /= "+" .and. text(i:i) /= "-") return
            i = i + 1
            call skip_digits(digits)
            if (digits == 0) return
        end if
        if (i <= len(text)) return
        read (text, *, decimal="point", iostat=status) value
        if (status /= 0) return
        ok = ieee_is_finite(value)
    contains
        subroutine skip_digits(found)
            integer, intent(out) :: found
            found = 0
            do while (i <= len(text))
                if (text(i:i) < "0" .or. text(i:i) > "9") exit
                i = i + 1
                found = found + 1
            end do
        end subroutine skip_digits
    end subroutine recipe_name_number

    ! Ganze Zahl eines Bildnamens: Ziffern, mit signed ein führendes -; höchstens 11 Zeichen.
    subroutine whole_number(text, signed, number, ok)
        character(len=*), intent(in) :: text
        logical, intent(in) :: signed
        integer(int64), intent(out) :: number
        logical, intent(out) :: ok

        integer :: i, first, status

        ok = .false.
        number = 0
        if (len(text) == 0 .or. len(text) > 11) return
        first = 1
        if (signed .and. text(1:1) == "-") first = 2
        if (first > len(text)) return
        do i = first, len(text)
            if (text(i:i) < "0" .or. text(i:i) > "9") return
        end do
        read (text, *, iostat=status) number
        ok = status == 0
    end subroutine whole_number

    ! Höchstens 24 Zeichen eines Felds in einer Meldung (der Name kann 16.384 Zeichen lang sein).
    pure function clipped(text) result(short)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: short
        short = trim(text)
        if (len(short) > 24) short = short(:24) // "…"
    end function clipped

    pure integer function count_of(text, mark)
        character(len=*), intent(in) :: text
        character(len=1), intent(in) :: mark
        integer :: i
        count_of = 0
        do i = 1, len(text)
            if (text(i:i) == mark) count_of = count_of + 1
        end do
    end function count_of

    ! Teilt text an ";" in Felder (je so lang wie text); count ist die Zahl der Felder.
    subroutine split_fields(text, fields, count)
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: fields(:)
        integer, intent(out) :: count

        integer :: i, at, bar

        count = 1
        do i = 1, len(text)
            if (text(i:i) == ";") count = count + 1
        end do
        allocate (character(len=max(1, len(text))) :: fields(count))
        fields = ""
        at = 1
        do i = 1, count
            bar = index(text(at:), ";")
            if (bar == 0) then
                fields(i) = text(at:)
            else
                fields(i) = text(at:at + bar - 2)
                at = at + bar
            end if
        end do
    end subroutine split_fields

    ! Wie decode_file für ein Bild, dessen Dateiinhalt schon im Speicher liegt; name steht in Meldungen.
    function decode_bytes(name, content) result(image)
        character(len=*), intent(in) :: name
        integer(c_int8_t), intent(in), target :: content(:)
        type(decoded_image) :: image

        type(load_scope) :: load_watch

        type(png_head) :: head
        integer :: gray_depth, format
        type(c_ptr) :: stream

        call load_enter(load_watch, LOAD_TIME_DECODE)
        if(mip_signature(content)) then
            image=decode_mip_bytes(content,name)
            return
        end if
        if (size(content) == 0) then
            call text_lock%lock()
            print '(3a)', "Textur nicht ladbar (", brief_image_name(name), "): keine Bytes"
            call text_lock%unlock()
            return
        end if
        format = image_format(content(:min(size(content), HEAD_BYTES)), name)
        if (format == FORMAT_NONE) return
        if (too_large(content(:min(size(content), HEAD_BYTES)), size(content, kind=int64), format, name)) return
        gray_depth = 0
        if (format == FORMAT_PNG) then
            head = png_head_of(content)
            if (head%depth == 16 .and. .not. head%keyed) then
                if (head%color == PNG_GRAY .or. head%color == PNG_RGB) then
                    image = decode_png16(name, content, head)
                    return
                end if
            end if
            if (head%color == PNG_GRAY .and. head%depth <= 8) gray_depth = head%depth
        end if
        stream = sdl_io_from_const_mem(c_loc(content), size(content, kind=c_size_t))
        if (.not. c_associated(stream)) then
            image = decode_surface(c_null_ptr, name, 0)
            return
        end if
        image = decode_surface(load_format(stream, format), name, gray_depth)
        if (sdl_close_io(stream)) continue
    end function decode_bytes

    ! Format eines Bildes aus den Kennbytes an seinem Anfang (start); name steht in der Meldung. Jedes andere Format
    ! als PNG und JPEG wird mit Meldung abgelehnt (FORMAT_NONE), mit seinem Namen, wenn es an den Kennbytes erkennbar
    ! ist (foreign_format).
    function image_format(start, name) result(format)
        integer(c_int8_t), intent(in) :: start(:)
        character(len=*), intent(in) :: name
        integer :: format

        character(len=:), allocatable :: other

        format = magic_format(start)
        if (format /= FORMAT_NONE) return
        call text_lock%lock()
        other = foreign_format(start)
        call text_lock%unlock()
        if (len(other) > 0) then
            call text_lock%lock()
            print '(6a)', "Textur nicht ladbar (", brief_image_name(name), "): Format ", other, " wird nicht gelesen; ", READ_FORMATS
            call text_lock%unlock()
        else
            call text_lock%lock()
            print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): Format nicht erkannt; ", READ_FORMATS
            call text_lock%unlock()
        end if
    end function image_format

    ! PNG oder JPEG nach den Kennbytes am Anfang (wie IMG_isPNG, IMG_isJPG); sonst FORMAT_NONE.
    pure function magic_format(start) result(format)
        integer(c_int8_t), intent(in) :: start(:)
        integer :: format

        format = FORMAT_NONE
        if (starts_with(start, [137, 80, 78, 71])) then
            format = FORMAT_PNG
        else if (starts_with(start, [255, 216, 255])) then
            format = FORMAT_JPEG
        end if
    end function magic_format

    ! Name eines Formats, das SDL3_image (oder ein anderes Programm) an den Kennbytes erkennt, die Engine aber nicht
    ! liest; leer, wenn die Kennbytes zu keinem passen. Nur für die Meldung: abgelehnt wird jedes Format außer PNG
    ! und JPEG.
    pure function foreign_format(start) result(label)
        integer(c_int8_t), intent(in) :: start(:)
        character(len=:), allocatable :: label

        integer :: i

        label = ""
        if (starts_with(start, codes("GIF8"))) then
            label = "GIF"
        else if (starts_with(start, codes("qoif"))) then
            label = "QOI"
        else if (starts_with(start, codes("P7"))) then
            label = "PAM"
        else if (starts_with(start, codes("BM"))) then
            label = "BMP"
        else if (size(start) >= 2) then
            if (starts_with(start, codes("P")) .and. byte_of(start, 2) >= 49 .and. byte_of(start, 2) <= 54) label = "PNM"
        end if
        if (len(label) > 0) return
        if (size(start) >= 12) then
            if (starts_with(start, codes("RIFF")) .and. starts_with(start(9:), codes("WEBP"))) label = "WebP"
            if (starts_with(start, codes("RIFF")) .and. starts_with(start(9:), codes("ACON"))) label = "ANI"
            if (starts_with(start(5:), codes("ftyp"))) label = "AVIF/HEIF"
            if (len(label) > 0) return
        end if
        if (starts_with(start, [73, 73, 42, 0]) .or. starts_with(start, [77, 77, 0, 42])) then
            label = "TIFF"
        else if (starts_with(start, [255, 10]) .or. starts_with(start, [0, 0, 0, 12, 74, 88, 76, 32])) then
            label = "JPEG XL"
        else if (starts_with(start, codes("gimp xcf"))) then
            label = "XCF"
        else if (starts_with(start, codes("/* XPM */"))) then
            label = "XPM"
        else if (starts_with(start, codes("FORM"))) then
            label = "LBM"
        else if (icon_head(start, 1)) then
            label = "ICO"
        else if (icon_head(start, 2)) then
            label = "CUR"
        else if (pcx_head(start)) then
            label = "PCX"
        else if (starts_with(start, codes("#?RADIANCE")) .or. starts_with(start, codes("#?RGBE"))) then
            label = "HDR"
        else if (starts_with(start, [118, 47, 49, 1])) then
            label = "EXR"
        else if (starts_with(start, codes("DDS "))) then
            label = "DDS"
        else if (starts_with(start, codes("8BPS"))) then
            label = "PSD"
        else if (starts_with(start, [171, 75, 84, 88])) then
            label = "KTX"
        else
            ! SVG wie IMG_isSVG: „<svg“ in den ersten 4096 Bytes.
            do i = 1, min(size(start), 4096) - 3
                if (starts_with(start(i:), codes("<svg"))) then
                    label = "SVG"
                    exit
                end if
            end do
        end if
    end function foreign_format

    ! Kopf einer ICO- (kind 1) oder CUR-Datei (kind 2) wie IMG_isICO/IMG_isCUR: 0, kind, Zahl der Bilder nicht 0. Ein
    ! TGA ohne Farbtabelle beginnt ebenso mit 0 0 2 0, hat dort aber 0 0 (es wird hier nicht CUR genannt).
    pure function icon_head(start, kind) result(found)
        integer(c_int8_t), intent(in) :: start(:)
        integer, intent(in) :: kind
        logical :: found

        found = .false.
        if (size(start) < 6) return
        found = starts_with(start, [0, 0, kind, 0]) .and. (byte_of(start, 5) /= 0 .or. byte_of(start, 6) /= 0)
    end function icon_head

    ! Kopf einer PCX-Datei wie IMG_isPCX: Hersteller 10, Version 0 bis 5, Kodierung 1.
    pure function pcx_head(start) result(found)
        integer(c_int8_t), intent(in) :: start(:)
        logical :: found

        found = .false.
        if (size(start) < 3) return
        found = byte_of(start, 1) == 10 .and. byte_of(start, 2) <= 5 .and. byte_of(start, 3) == 1
    end function pcx_head

    ! Ob bytes mit den Bytewerten prefix (0 bis 255) beginnt.
    pure function starts_with(bytes, prefix) result(same)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: prefix(:)
        logical :: same

        same = .false.
        if (size(bytes) < size(prefix)) return
        same = all(iand(int(bytes(:size(prefix))), 255) == prefix)
    end function starts_with

    pure function codes(text) result(values)
        character(len=*), intent(in) :: text
        integer :: values(len(text))

        integer :: i

        values = [(iachar(text(i:i)), i = 1, len(text))]
    end function codes

    pure integer function byte_of(bytes, position)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: position

        byte_of = iand(int(bytes(position)), 255)
    end function byte_of

    ! Entpackt mit dem Leser von SDL3_image für format (aus image_format) aus stream; der Strom bleibt offen.
    function load_format(stream, format) result(surface)
        type(c_ptr), intent(in) :: stream
        integer, intent(in) :: format
        type(c_ptr) :: surface

        select case (format)
        case (FORMAT_PNG)
            surface = img_load_png_io(stream)
        case default
            surface = img_load_jpg_io(stream)
        end select
    end function load_format

    ! Für decode_file: Ist path eine PNG-Datei mit Graustufen oder mit RGB in 16 Bit, wird sie ganz gelesen und über
    ! decode_bytes entpackt (corrected wahr, Ergebnis in image). Sonst und wenn die Datei nicht lesbar ist, bleibt es
    ! beim Weg über den Dateistrom, der auch die Meldung gibt.
    function png_corrected(path, start, file_bytes, image) result(corrected)
        character(len=*), intent(in) :: path
        integer(c_int8_t), intent(in) :: start(:)
        integer(int64), intent(in) :: file_bytes
        type(decoded_image), intent(inout) :: image
        logical :: corrected

        integer(c_int8_t), allocatable, target :: content(:)
        type(png_head) :: head
        integer :: unit, status

        corrected = .false.
        if (size(start) < 33) return
        head = png_head_of(start)
        if (head%color == PNG_GRAY .or. (head%color == PNG_RGB .and. head%depth == 16)) then
            open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", &
                  iostat=status)
            if (status /= 0) return
            allocate (content(file_bytes), stat=status)
            if (status == 0) read (unit, pos=1, iostat=status) content
            corrected = status == 0
            close (unit)
        end if
        if (corrected) image = decode_bytes(path, content)
    end function png_corrected

    ! Für decode_file: die ersten HEAD_BYTES Bytes der Datei und ihre Größe; start bleibt ungesetzt, wenn die Datei
    ! leer oder nicht lesbar ist (dann meldet decode_file das).
    subroutine read_head(path, start, file_bytes)
        character(len=*), intent(in) :: path
        integer(c_int8_t), allocatable, intent(out) :: start(:)
        integer(int64), intent(out) :: file_bytes

        integer :: unit, status

        file_bytes = 0
        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) return
        inquire (unit=unit, size=file_bytes, iostat=status)
        if (status == 0 .and. file_bytes > 0) then
            allocate (start(min(file_bytes, int(HEAD_BYTES, int64))))
            read (unit, pos=1, iostat=status) start
            if (status /= 0) deallocate (start)
        end if
        close (unit)
    end subroutine read_head

    ! Ob die Maße im Kopf (start: Anfang der Datei, file_bytes: ihre ganze Größe, format: aus image_format) mehr
    ! Bildpunkte nennen, als MAX_DECODE_PIXELS und die Packung des Formats erlauben (oben bei MAX_DECODE_PIXELS);
    ! dann eine Meldung.
    function too_large(start, file_bytes, format, name) result(refused)
        integer(c_int8_t), intent(in) :: start(:)
        integer(int64), intent(in) :: file_bytes
        integer, intent(in) :: format
        character(len=*), intent(in) :: name
        logical :: refused

        integer(int64) :: width, height, per_byte
        character(len=24) :: text_width, text_height

        call declared_size(start, format, width, height, per_byte)
        refused = .false.
        if (per_byte == 0) return
        if (width < 0 .or. height < 0) return
        if (width == 0 .or. height == 0) return
        if (width > MAX_DECODE_PIXELS / height) then
            refused = .true.
        else
            refused = width * height > MAX_DECODE_PIXELS .or. width * height > per_byte * max(file_bytes, 1_int64)
        end if
        if (.not. refused) return
        write (text_width, '(i0)') width
        write (text_height, '(i0)') height
        call text_lock%lock()
        print '(7a)', "Textur nicht ladbar (", brief_image_name(name), "): Kopf nennt ", trim(text_width), " x ", trim(text_height), &
            " Bildpunkte, mehr als die Datei tragen kann"
        call text_lock%unlock()
    end function too_large

    ! Breite und Höhe aus dem Kopf eines Bildes im Format format (PNG, JPEG) und die Bildpunkte, die ein
    ! Byte des Formats höchstens trägt (bei MAX_DECODE_PIXELS); per_byte 0, wenn der Anfang die Maße nicht enthält.
    pure subroutine declared_size(start, format, width, height, per_byte)
        integer(c_int8_t), intent(in) :: start(:)
        integer, intent(in) :: format
        integer(int64), intent(out) :: width, height, per_byte

        integer(int64) :: marker, length
        integer :: at, n

        width = 0
        height = 0
        per_byte = 0
        n = size(start)
        select case (format)
        case (FORMAT_PNG)
            if (n < 24) return
            width = big_endian(start(17:20))
            height = big_endian(start(21:24))
            per_byte = 16384
        case (FORMAT_JPEG)
            ! Segmente: FF, Markierung, Länge (zwei Bytes, mit sich selbst); SOF0 bis SOF15 ohne DHT, JPG, DAC.
            at = 3
            do while (at + 8 <= n)
                if (byte_at(at) /= 255) return
                marker = byte_at(at + 1)
                if (marker == 255) then
                    at = at + 1
                    cycle
                end if
                if (marker == 1 .or. (marker >= 208 .and. marker <= 217)) then
                    at = at + 2
                    cycle
                end if
                length = 256 * byte_at(at + 2) + byte_at(at + 3)
                if (marker >= 192 .and. marker <= 207 .and. marker /= 196 .and. marker /= 200 &
                    .and. marker /= 204) then
                    height = 256 * byte_at(at + 5) + byte_at(at + 6)
                    width = 256 * byte_at(at + 7) + byte_at(at + 8)
                    per_byte = 4096
                    return
                end if
                if (length < 2) return
                at = at + 2 + int(length)
            end do
        end select

    contains

        pure integer(int64) function byte_at(position)
            integer, intent(in) :: position
            byte_at = iand(int(start(position), int64), 255_int64)
        end function byte_at
    end subroutine declared_size

    ! Kopf einer PNG-Datei (Signatur, IHDR) und die Blöcke bis zu den ersten Bilddaten, ob einer davon tRNS ist.
    ! Reicht content nicht so weit, gilt kein tRNS.
    pure function png_head_of(content) result(head)
        integer(c_int8_t), intent(in) :: content(:)
        type(png_head) :: head

        integer, parameter :: SIGNATURE(16) = [137, 80, 78, 71, 13, 10, 26, 10, 0, 0, 0, 13, 73, 72, 68, 82]
        integer(int64) :: at, length

        if (size(content) < 33) return
        if (any(iand(int(content(:16)), 255) /= SIGNATURE)) return
        ! Maße bis 2^31 - 1 (PNG); größere ergeben hier 0 und damit ein ungültiges Bild.
        head%width = int(min(big_endian(content(17:20)), int(huge(head%width), int64)))
        head%height = int(min(big_endian(content(21:24)), int(huge(head%height), int64)))
        head%depth = iand(int(content(25)), 255)
        head%color = iand(int(content(26)), 255)
        head%valid_coding = all(content(27:28) == 0_c_int8_t) .and. iand(int(content(29)), 255) <= 1
        head%interlace = iand(int(content(29)), 255)
        ! Blöcke: Länge (4 Bytes), Art (4), Daten, Prüfsumme (4).
        at = 34
        do while (at + 7 <= size(content, kind=int64))
            if (chunk_is(content(at + 4:at + 7), "IDAT")) exit
            if (chunk_is(content(at + 4:at + 7), "tRNS")) then
                head%keyed = .true.
                exit
            end if
            length = big_endian(content(at:at + 3))
            at = at + 12 + length
        end do
    end function png_head_of

    ! Kleine Kopfprobe vor jeder größeren Allokation. Alle vom PNG-Standard erlaubten
    ! Farbtyp-/Tiefenpaare dürfen nach dem Entpacken als RGBA8 bearbeitet werden.
    function png_dimensions(bytes, extent) result(reason)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(out) :: extent(2)
        character(len=:), allocatable :: reason
        type(png_head) :: head
        logical :: coding
        extent = 0
        reason = 'ungültiger PNG-Kopf'
        if (size(bytes)<33) return
        head = png_head_of(bytes(:33))
        extent = [head%width, head%height]
        if (any(extent < 1)) return
        if (crc32(bytes(13:29)) /= png_u32(bytes(30:33))) return
        select case (head%color)
        case (0)
            coding = any(head%depth == [1, 2, 4, 8, 16])
        case (3)
            coding = any(head%depth == [1, 2, 4, 8])
        case (2, 4, 6)
            coding = any(head%depth == [8, 16])
        case default
            coding = .false.
        end select
        reason = 'unzulässige PNG-Kodierung'
        if (.not.(coding .and. head%valid_coding)) return
        reason = 'PNG größer als 2048 je Achse'
        if (any(extent > 2048)) return
        reason = ''
    end function

    function checked_png(path, bytes) result(reason)
        character(len=*), intent(in) :: path
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=:), allocatable :: reason
        type(decoded_image) :: image
        integer :: at, last, extent(2)
        integer(int64) :: length
        logical :: data, ended, after_data, palette
        reason = png_dimensions(bytes, extent)
        if (reason /= '') return
        reason = 'unvollständige PNG-Chunkfolge'
        at = 9
        data = .false.
        ended = .false.
        after_data = .false.
        palette = .false.
        do while (at <= size(bytes)-11)
            length = png_u32(bytes(at:at+3))
            if (length > size(bytes)-at-11) return
            last = at + 7 + int(length)
            if (crc32(bytes(at+4:last)) /= png_u32(bytes(last+1:last+4))) then
                reason = 'falsche PNG-Prüfsumme'
                return
            end if
            if (all(bytes(at+4:at+7) == PNG_IHDR) .and. at /= 9) return
            if (chunk_is(bytes(at+4:at+7),'PLTE')) then
                if (bytes(26)==0 .or. bytes(26)==4) return
                if (palette .or. data .or. length==0 .or. length>768 .or. modulo(length,3_int64)/=0) return
                palette = .true.
            else if (all(bytes(at+4:at+7) == PNG_IDAT)) then
                if (after_data .or. (bytes(26)==3 .and. .not.palette)) return
                data = .true.
            else if (at/=9 .and. .not.all(bytes(at+4:at+7)==PNG_IEND)) then
                if (.not.btest(bytes(at+4),5)) return
                after_data = data
            end if
            if (all(bytes(at+4:at+7) == PNG_IEND)) then
                ended = data .and. length == 0 .and. last+4 == size(bytes)
                exit
            end if
            at = last + 5
        end do
        if (.not. ended) return
        reason = 'PNG-Bilddaten lassen sich nicht entpacken'
        image = decode_bytes(path, bytes)
        if (image%valid()) then
            reason = ''
            if (image%translucent) reason = 'Alpha muss deckend sein; Deckkraft als Grauwert in _alpha.png bearbeiten'
        end if
        call image%release()
    end function

    pure function big_endian(bytes) result(value)
        integer(c_int8_t), intent(in) :: bytes(4)
        integer(int64) :: value

        value = sum(iand(int(bytes, int64), 255_int64) * [16777216_int64, 65536_int64, 256_int64, 1_int64])
    end function big_endian

    pure function chunk_is(bytes, kind) result(same)
        integer(c_int8_t), intent(in) :: bytes(4)
        character(len=4), intent(in) :: kind
        logical :: same

        integer :: i

        same = all([(iand(int(bytes(i)), 255) == iachar(kind(i:i)), i = 1, 4)])
    end function chunk_is

    ! Graustufen- und RGB-PNG mit 16 Bit je Kanal ohne tRNS entpackt die Engine selbst: SDL3 3.4.18
    ! (SDL_LoadPNG_IO, das SDL3_image ruft) liest bei Graustufen jede Zeile, als hätte sie 8 Bit (das Bild ist
    ! Unsinn), und gibt RGB als RGB48 mit vertauschten Bytes (0x80FF wird 255). Mit tRNS und mit Deckkraft nimmt SDL
    ! einen richtigen Weg über RGBA64; dessen Rundung round(v / 257) gilt auch hier (an allen 65.536 Werten
    ! gemessen). Zeilenfilter und Adam7 nach der PNG-Norm; Grenzen wie inflate (höchstens 256 MiB Zeilendaten).
    function decode_png16(name, content, head) result(image)
        character(len=*), intent(in) :: name
        integer(c_int8_t), intent(in) :: content(:)
        type(png_head), intent(in) :: head
        type(decoded_image) :: image

        integer(c_int8_t), allocatable :: packed(:), raw(:)
        integer(c_int8_t), pointer :: rows(:, :)
        type(sdl_surface), pointer :: surface
        integer(int64) :: at, length, packed_bytes, raw_bytes, line_start, above_start
        integer :: samples, pixel_bytes, pass, first_pass, last_pass, columns, lines, line, row, column, x, y, &
                   channel, level, status
        integer :: levels(3)
        logical :: ok

        samples = merge(1, 3, head%color == PNG_GRAY)
        pixel_bytes = 2 * samples
        if (head%width < 1 .or. head%height < 1 .or. .not. head%valid_coding) then
            call refuse("Kopf ungültig")
            return
        end if
        ! Riesenmaße vorab: Sonst laufen die Zählungen unten über (Adam7: Breite + 7; Zeilen mal Spalten in 64 Bit).
        if (int(head%width, int64) * int(head%height, int64) > PNG16_MAX_RAW / pixel_bytes) then
            call refuse("zu groß")
            return
        end if
        first_pass = merge(1, 0, head%interlace == 1)
        last_pass = merge(7, 0, head%interlace == 1)
        raw_bytes = 0
        do pass = first_pass, last_pass
            columns = (head%width - PASS_X(pass) + PASS_DX(pass) - 1) / PASS_DX(pass)
            lines = (head%height - PASS_Y(pass) + PASS_DY(pass) - 1) / PASS_DY(pass)
            if (columns > 0 .and. lines > 0) raw_bytes = raw_bytes + lines * (1 + int(columns, int64) * pixel_bytes)
        end do
        if (raw_bytes > PNG16_MAX_RAW) then
            call refuse("zu groß")
            return
        end if
        ! Bilddaten aller IDAT-Blöcke aneinander: erst zählen, dann kopieren.
        packed_bytes = 0
        do pass = 1, 2
            at = 34
            do while (at + 7 <= size(content, kind=int64))
                length = big_endian(content(at:at + 3))
                if (length > size(content, kind=int64) - at - 11) exit
                if (chunk_is(content(at + 4:at + 7), "IDAT")) then
                    if (pass == 2) packed(packed_bytes + 1:packed_bytes + length) = content(at + 8:at + 7 + length)
                    packed_bytes = packed_bytes + length
                end if
                at = at + 12 + length
            end do
            if (pass == 1) then
                allocate (packed(packed_bytes), stat=status)
                if (status /= 0) then
                    call refuse("kein Speicher")
                    return
                end if
                packed_bytes = 0
            end if
        end do
        allocate (raw(raw_bytes), stat=status)
        if (status /= 0) then
            call refuse("kein Speicher")
            return
        end if
        call inflate(packed, raw, .true., status)
        if (status /= 0) then
            call refuse("Bilddaten nicht entpackbar")
            return
        end if
        image%surface = sdl_create_surface(int(head%width, c_int), int(head%height, c_int), PIXELFORMAT_RGBA_BYTES)
        if (.not. c_associated(image%surface)) then
            call text_lock%lock()
            print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): ", sdl_get_error()
            call text_lock%unlock()
            return
        end if
        call c_f_pointer(image%surface, surface)
        call c_f_pointer(surface%pixels, rows, [int(surface%pitch), head%height])
        line_start = 2
        do pass = first_pass, last_pass
            columns = (head%width - PASS_X(pass) + PASS_DX(pass) - 1) / PASS_DX(pass)
            lines = (head%height - PASS_Y(pass) + PASS_DY(pass) - 1) / PASS_DY(pass)
            if (columns <= 0 .or. lines <= 0) cycle
            line = columns * pixel_bytes
            above_start = 0
            do row = 0, lines - 1
                call unfilter(raw, line_start, above_start, line, pixel_bytes, iand(int(raw(line_start - 1)), 255), ok)
                if (.not. ok) then
                    call image%release()
                    call refuse("unbekannter Zeilenfilter")
                    return
                end if
                y = PASS_Y(pass) + row * PASS_DY(pass) + 1
                do column = 0, columns - 1
                    x = PASS_X(pass) + column * PASS_DX(pass)
                    do channel = 1, samples
                        at = line_start + column * pixel_bytes + 2 * (channel - 1)
                        level = 256 * iand(int(raw(at)), 255) + iand(int(raw(at + 1)), 255)
                        levels(channel) = (level * 255 + 32767) / 65535
                    end do
                    if (samples == 1) levels(2:3) = levels(1)
                    rows(CHANNELS * x + 1:CHANNELS * x + 3, y) = int(levels - merge(256, 0, levels > 127), c_int8_t)
                    rows(CHANNELS * x + 4, y) = -1_c_int8_t
                end do
                above_start = line_start
                line_start = line_start + line + 1
            end do
        end do
        call adopt_surface(image, name)

    contains

        subroutine refuse(reason)
            character(len=*), intent(in) :: reason

            call text_lock%lock()
            print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): PNG mit 16 Bit, ", reason
            call text_lock%unlock()
        end subroutine refuse
    end function decode_png16

    ! Hebt den Zeilenfilter einer PNG-Zeile auf (raw ab line_start, line Bytes; above_start: Anfang der Zeile darüber
    ! im selben Durchgang, 0 für die erste). step: Bytes je Bildpunkt. ok falsch bei unbekanntem Filter.
    pure subroutine unfilter(raw, line_start, above_start, line, step, kind, ok)
        integer(c_int8_t), intent(inout) :: raw(:)
        integer(int64), intent(in) :: line_start, above_start
        integer, intent(in) :: line, step, kind
        logical, intent(out) :: ok

        integer :: i, left, up, corner, guess, p, distance_left, distance_up, distance_corner, value

        ok = kind >= 0 .and. kind <= 4
        if (.not. ok .or. kind == 0) return
        do i = 0, line - 1
            left = 0
            up = 0
            corner = 0
            if (i >= step) left = iand(int(raw(line_start + i - step)), 255)
            if (above_start > 0) then
                up = iand(int(raw(above_start + i)), 255)
                if (i >= step) corner = iand(int(raw(above_start + i - step)), 255)
            end if
            select case (kind)
            case (1)
                guess = left
            case (2)
                guess = up
            case (3)
                guess = (left + up) / 2
            case default
                ! Paeth
                p = left + up - corner
                distance_left = abs(p - left)
                distance_up = abs(p - up)
                distance_corner = abs(p - corner)
                if (distance_left <= distance_up .and. distance_left <= distance_corner) then
                    guess = left
                else if (distance_up <= distance_corner) then
                    guess = up
                else
                    guess = corner
                end if
            end select
            value = iand(iand(int(raw(line_start + i)), 255) + guess, 255)
            raw(line_start + i) = int(value - merge(256, 0, value > 127), c_int8_t)
        end do
    end subroutine unfilter

    ! SDL3 3.4.18 (SDL_LoadPNG_IO, das SDL3_image ruft) liefert Graustufen-PNG mit 1, 2, 4 und 8 Bit als Indexbild
    ! mit dem Grauwert als Index, aber mit einer Palette, deren Eintrag i ⌊i · 255 / 2^Bittiefe⌋ ist statt
    ! i · 255 / (2^Bittiefe - 1): mit 8 Bit jeder Wert außer 0 eine Stufe zu dunkel (255 wird 254), mit 1 Bit Weiß
    ! als 127. Die Indizes stimmen (auch mit Interlace), ersetzt wird nur die Palette. Mit tRNS liefert SDL
    ! RGBA ohne Palette, dann geschieht nichts; echte Palettenbilder (Farbtyp 3) kommen nicht hierher.
    subroutine exact_gray_palette(file_surface, depth)
        type(c_ptr), intent(in) :: file_surface
        integer, intent(in) :: depth

        type(c_ptr) :: palette_pointer
        type(sdl_palette), pointer :: palette
        type(sdl_color) :: colors(256)
        integer :: entries, entry, level

        palette_pointer = sdl_get_surface_palette(file_surface)
        if (.not. c_associated(palette_pointer)) return
        call c_f_pointer(palette_pointer, palette)
        entries = 2**depth
        if (palette%ncolors /= entries) return
        do entry = 1, entries
            level = (entry - 1) * 255 / (entries - 1)
            ! sdl_color hat je nach Übersetzung Bytes mit oder ohne Vorzeichen; transfer passt in beide.
            colors(entry)%r = transfer(int(level - merge(256, 0, level > 127), c_int8_t), colors(entry)%r)
            colors(entry)%g = colors(entry)%r
            colors(entry)%b = colors(entry)%r
            colors(entry)%a = transfer(-1_c_int8_t, colors(entry)%a)
        end do
        if (.not. sdl_set_palette_colors(palette_pointer, colors, 0_c_int, int(entries, c_int))) then
            call text_lock%lock()
            print '(2a)', "Graue Palette nicht setzbar: ", sdl_get_error()
            call text_lock%unlock()
        end if
    end subroutine exact_gray_palette

    function decode_mip_file(path,recognized) result(image)
        character(len=*), intent(in) :: path
        logical, intent(out) :: recognized
        type(decoded_image) :: image
        integer(c_int8_t) :: header(MIP_MAX_HEADER)
        integer(int64) :: file_bytes
        integer :: unit,io,head_bytes,status,ignored
        recognized=.false.; header=0; status=1
        open(newunit=unit,file=path,access='stream',form='unformatted',status='old',action='read',iostat=io)
        if(io/=0) return
        inquire(unit=unit,size=file_bytes,iostat=io)
        if(io/=0) goto 900
        if(file_bytes<8) goto 900
        read(unit,pos=1,iostat=io) header(:8)
        if(io/=0) goto 900
        if(.not.mip_signature(header(:8))) goto 900
        recognized=.true.
        if(file_bytes<MIP_HEADER_SIZE.or.file_bytes>MIP_MAX_PAYLOAD+MIP_MAX_HEADER) then
            status=2
            goto 900
        end if
        read(unit,pos=1,iostat=io) header(:MIP_HEADER_SIZE)
        if(io/=0) goto 900
        call mip_prefix(header(:MIP_HEADER_SIZE),head_bytes,status)
        if(status/=0) goto 900
        read(unit,pos=MIP_HEADER_SIZE+1,iostat=io) header(MIP_HEADER_SIZE+1:head_bytes)
        if(io/=0) then
            status=1
            goto 900
        end if
        call mip_header(header(:head_bytes),file_bytes,image%mips,status)
        if(status/=0) goto 900
        allocate(image%mip_pixels(image%mips%payload_bytes),stat=io)
        if(io/=0) then
            status=2
            goto 900
        end if
        read(unit,pos=head_bytes+1,iostat=io) image%mip_pixels
        if(io/=0) then
            status=1
            goto 900
        end if
        call mip_payload(image%mip_pixels,image%mips,status)
900     close(unit,iostat=ignored)
        if(.not.recognized) return
        if(status/=0) then
            call image%release()
            image%mips=mip_layout()
            print '(a,a,a,i0,a)', 'Mip-Bild nicht ladbar (',path,', Status ',status,')'
            return
        end if
        call activate_mip(image)
    end function decode_mip_file

    function decode_mip_bytes(content,name) result(image)
        integer(c_int8_t), intent(in) :: content(:)
        character(len=*), intent(in) :: name
        type(decoded_image) :: image
        integer :: status,io
        call mip_header(content,size(content,kind=int64),image%mips,status)
        if(status==0) then
            allocate(image%mip_pixels(image%mips%payload_bytes),stat=io)
            if(io/=0) then
                status=2
            else
                image%mip_pixels=content(image%mips%header_bytes+1:)
                call mip_payload(image%mip_pixels,image%mips,status)
            end if
        end if
        if(status/=0) then
            call image%release()
            image%mips=mip_layout()
            print '(a,a,a,i0,a)', 'Mip-Bild nicht ladbar (',name,', Status ',status,')'
            return
        end if
        call activate_mip(image)
    end function decode_mip_bytes

    subroutine activate_mip(image)
        type(decoded_image), intent(inout) :: image
        integer :: bytes_per_texel,faces
        image%width=image%mips%width; image%height=image%mips%height
        image%mip_format=image%mips%format; image%mip_cube=image%mips%cube
        ! rows zeigt für die Prüfung der Gültigkeit auf die erste Ebene; das Hochladen liest mip_pixels und den Kopf.
        bytes_per_texel=CHANNELS
        if(image%mip_format==MIP_FORMAT_RGBA16F) bytes_per_texel=8
        faces=1
        if(image%mip_cube) faces=6
        image%rows(1:bytes_per_texel*image%width,1:image%height*faces)=> &
            image%mip_pixels(:bytes_per_texel*image%width*image%height*faces)
        image%translucent=.false.
        if(image%mip_format==MIP_FORMAT_RGBA8) then
            image%translucent=any(image%rows(bytes_per_texel::bytes_per_texel,:)/=-1_c_int8_t)
            if(image%mip_cube) then
                image%mean=mip_mean(image%rows,image%width,image%height*faces,image%mips%color_space)
            else
                image%mean=mip_mean(image%rows,image%width,image%height,image%mips%color_space)
            end if
        else
            image%mean=mip_mean_half(image%mip_pixels,image%width,image%height,faces)
        end if
    end subroutine

    ! Mittlere Farbe einer RGBA16F-Ebene (linear, ohne Kurve): nur endliche Halbwerte, Alpha unberücksichtigt.
    pure function mip_mean_half(pixels,width,height,faces) result(mean)
        integer(c_int8_t), intent(in) :: pixels(:)
        integer, intent(in) :: width,height,faces
        real(c_float) :: mean(3)
        integer(int64) :: pixels_count,samples,step,at,face,row,column,base
        real(real64) :: total(3)
        integer(c_int16_t) :: word
        mean=0.5_c_float
        pixels_count=int(width,int64)*height*faces
        if(pixels_count<1) return
        step=max(1_int64,pixels_count/MEAN_SAMPLES)
        total=0; samples=0
        do at=0,pixels_count-1,step
            face=at/int(width,int64)/height
            row=at/int(width,int64)-face*height
            column=modulo(at,int(width,int64))
            base=(face*height+row)*width+column
            do column=1,3
                word=transfer([pixels(8*base+2*(column-1)+1),pixels(8*base+2*(column-1)+2)],0_c_int16_t)
                ! Unendlich und NaN (Exponent 31) zählen nicht, sonst würde die mittlere Farbe nicht endlich.
                if(ibits(int(word),10,5)/=31) total(column)=total(column)+half_value(word)
            end do
            samples=samples+1
        end do
        if(samples==0) return
        do column=1,3
            mean(column)=real(total(column)/real(samples,real64),c_float)
        end do
    end function

    pure function mip_mean(rows,width,height,color_space) result(mean)
        integer(c_int8_t), intent(in) :: rows(:,:)
        integer, intent(in) :: width,height,color_space
        real(c_float) :: mean(3)
        integer(int64) :: counts(0:255,3),pixels,step,at,weight
        integer :: row,column,channel,level,alpha
        real(real64) :: value,total
        pixels=int(width,int64)*height; step=max(1_int64,pixels/MEAN_SAMPLES)
        do while(common_divisor(step,int(width,int64))/=1)
            step=step+1
        end do
        counts=0; weight=0; mean=0
        do at=0,pixels-1,step
            row=int(at/width)+1; column=int(modulo(at,int(width,int64)))
            alpha=iand(int(rows(CHANNELS*column+4,row)),255)
            do channel=1,3
                level=iand(int(rows(CHANNELS*column+channel,row)),255)
                counts(level,channel)=counts(level,channel)+alpha
            end do
            weight=weight+alpha
        end do
        if(weight==0) return
        do channel=1,3
            total=0
            do level=0,255
                value=real(level,real64)/255
                if(color_space==1) then
                    if(value<=0.04045_real64) then
                        value=value/12.92_real64
                    else
                        value=((value+0.055_real64)/1.055_real64)**2.4_real64
                    end if
                end if
                total=total+real(counts(level,channel),real64)*value
            end do
            mean(channel)=real(total/real(weight,real64),c_float)
        end do
    end function mip_mean

    ! Schreibt eine SDL-Oberfläche als PNG nach path, ohne eine vorhandene Datei zu zerstören: erst in eine eigene
    ! Nebendatei (scratch_files.f90, `<ziel>.<prozess>.<zähler>.neu`, ausschließlich angelegt), dann das ganze PNG bis
    ! IEND prüfen (png_complete_file; SDL meldet einen Schreibfehler beim Schließen nicht immer) und erst dann
    ! umbenennen. Eine volle Platte (ENOSPC) oder die Grenze der Dateigröße (EFBIG) hinterlässt so keine abgeschnittene
    ! Datei. Liefert falsch und einen Grund in message, auch den Fehlertext von SDL. Nur vom Hauptthread rufen:
    ! scratch_claim zählt die Nebendateien in einer gespeicherten Zahl.
    function save_png_atomic(surface, path, message) result(ok)
        type(c_ptr), intent(in) :: surface
        character(len=*), intent(in) :: path
        character(len=*), intent(out) :: message
        logical :: ok

        character(len=:), allocatable :: temporary
        logical :: handled

        message = ""
        call scratch_claim(path, temporary, ok)
        if (.not. ok) then
            message = "lässt sich nicht anlegen"
            return
        end if
        ok = save_png_claimed(surface, temporary, message)
        handled = .false.
        if (ok) then
            ! scratch_publish benennt um oder entfernt die Nebendatei selbst; ein zweites Löschen meldete nur ENOENT.
            handled = .true.
            if (.not. scratch_publish(temporary, path)) then
                ok = .false.
                message = "lässt sich nicht umbenennen"
            end if
        end if
        ! Die Nebendatei wegräumen; eine halbe Datei neben dem Ziel wäre nur Verwirrung. Nur einmal.
        if (.not. ok .and. .not. handled) call scratch_discard(temporary)
    end function save_png_atomic

    ! Gemeinsamer Kern von save_png_atomic und dem Bildexport: SDL schreibt in die schon beanspruchte, eigene
    ! Nebendatei temporary (es öffnet sie zum Schreiben und kürzt sie), danach wird das ganze PNG bis IEND geprüft.
    ! Liefert falsch und den Grund, auch den Fehlertext von SDL; die Nebendatei bleibt dem Aufrufer. Ohne Ausgabe und
    ! ohne gespeicherte Zähler, daher auch abseits des Hauptthreads rufbar.
    function save_png_claimed(surface, temporary, message) result(ok)
        type(c_ptr), intent(in) :: surface
        character(len=*), intent(in) :: temporary
        character(len=*), intent(out) :: message
        logical :: ok

        integer :: status
        logical :: complete

        message = ""
        ok = sdl_save_png(surface, f_c_str(temporary))
        if (.not. ok) then
            call text_lock%lock()
            message = sdl_get_error()
            call text_lock%unlock()
            if (len_trim(message) == 0) message = "unbekannter Fehler von SDL"
        else
            complete = png_complete_file(temporary, status)
            if (status /= 0) then
                ok = .false.
                message = "lässt sich nicht prüfen"
            else if (.not. complete) then
                ok = .false.
                message = "unvollständig geschrieben (Platte voll?)"
            end if
        end if
    end function save_png_claimed

    ! RGBA8-Bildpunkte (Kanal, Spalte, Zeile) als PNG in die beanspruchte Nebendatei temporary, ohne Kopie der
    ! Bildpunkte (die Oberfläche zeigt auf das Feld). Für den Arbeitsthread des Bildexports.
    function encode_png_claimed(pixels, temporary, message) result(ok)
        integer(c_int8_t), intent(in), target, contiguous :: pixels(:, :, :)
        character(len=*), intent(in) :: temporary
        character(len=*), intent(out) :: message
        logical :: ok

        type(c_ptr) :: surface

        surface = sdl_create_surface_from(int(size(pixels, 2), c_int), int(size(pixels, 3), c_int), PIXELFORMAT_RGBA_BYTES, &
                                          c_loc(pixels), int(CHANNELS * size(pixels, 2), c_int))
        ok = c_associated(surface)
        if (.not. ok) then
            call text_lock%lock()
            message = sdl_get_error()
            call text_lock%unlock()
            return
        end if
        ok = save_png_claimed(surface, temporary, message)
        call sdl_destroy_surface(surface)
    end function encode_png_claimed

    ! Ob path ein vollständiges PNG ist: Kopf, IHDR zuerst, dann jeder Block der Länge nach bis IEND, das als letzter
    ! Block mit Länge 0, fester Prüfsumme und genau am Dateiende steht; ein IDAT muss davor liegen, die Nutzdaten
    ! liest niemand. Nur die letzten zwölf Bytes zu prüfen genügt nicht: Ein abgeschnittenes PNG kann zufällig mit
    ! denselben Bytes enden. status ist der Lesefehler (0: gelesen); öffentlich nur für einen Modultest.
    function png_complete_file(path, status) result(complete)
        character(len=*), intent(in) :: path
        integer, intent(out) :: status
        logical :: complete

        integer :: unit, close_status
        integer(int64) :: file_size

        complete = .false.
        status = 0
        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) return
        inquire (unit=unit, size=file_size, iostat=status)
        if (status == 0) complete = png_complete(unit, file_size, status)
        close (unit, iostat=close_status)
        if (close_status /= 0) then
            complete = .false.
            if (status == 0) status = close_status
        end if
    end function png_complete_file

    ! PNG-Kopf und Blockköpfe einer geöffneten Datei; je Block Länge, Typ, Nutzdaten (übersprungen) und Prüfsumme.
    ! Pflicht: IHDR mit 13 Bytes zuerst, mindestens ein IDAT, zuletzt IEND mit Länge 0, fester Prüfsumme und keinem
    ! Byte dahinter. Die Blocklängen rechnen mit den verbleibenden Bytes, damit keine Summe überläuft.
    function png_complete(unit, file_size, status) result(complete)
        integer, intent(in) :: unit
        integer(int64), intent(in) :: file_size
        integer, intent(out) :: status
        logical :: complete

        integer(c_int8_t) :: signature(8), header(8), crc(4)
        integer(int64) :: position, chunk_length, remaining
        logical :: first, have_idat

        complete = .false.
        status = 0
        ! Kopf, IHDR (Blockkopf, 13 Bytes Nutzdaten, Prüfsumme) und IEND müssen mindestens Platz haben.
        if (file_size < 8_int64 + 12_int64 + 13_int64 + 12_int64) return
        read (unit, pos=1_int64, iostat=status) signature
        if (status /= 0) return
        if (.not. all(signature == PNG_SIGNATURE)) return
        position = 9_int64
        first = .true.
        have_idat = .false.
        do
            ! Blockkopf und die vier Bytes Prüfsumme müssen noch in die Datei passen.
            remaining = file_size - position + 1_int64
            if (remaining < 12_int64) return
            read (unit, pos=position, iostat=status) header
            if (status /= 0) return
            chunk_length = png_u32(header(1:4))
            ! Längen über 2^31 - 1 gibt es im PNG nicht, und die Nutzdaten samt Prüfsumme müssen in die
            ! verbleibenden Bytes passen; sonst endet die Datei mitten im Block.
            if (chunk_length > PNG_MAX_CHUNK) return
            if (chunk_length > remaining - 12_int64) return
            if (first) then
                ! IHDR steht immer zuerst und trägt genau 13 Bytes (Maße, Bittiefe, Farbtyp, …).
                if (.not. all(header(5:8) == PNG_IHDR)) return
                if (chunk_length /= 13_int64) return
                first = .false.
            end if
            if (all(header(5:8) == PNG_IEND)) then
                ! IEND: Länge 0, die feste Prüfsumme der Spezifikation, und genau am Dateiende. Ohne ein IDAT
                ! davor trüge die Datei keine Bilddaten und wäre nur ein leerer Rahmen.
                read (unit, pos=position + 8_int64, iostat=status) crc
                if (status /= 0) return
                complete = chunk_length == 0 .and. have_idat .and. png_u32(crc) == PNG_IEND_CRC &
                    .and. chunk_length + 12_int64 == remaining
                return
            end if
            if (all(header(5:8) == PNG_IDAT)) have_idat = .true.
            ! Ein Block, der genau am Dateiende endet, lässt keinen IEND mehr übrig: unvollständig. Der Vorschub liefe
            ! bei file_size == huge(0_int64) über.
            position = png_next_position(position, file_size, chunk_length)
            if (position == 0_int64) return
        end do
    end function png_complete

    ! Position des nächsten Blocks hinter einem gelesenen Blockkopf samt Nutzdaten und Prüfsumme; 0, wenn dieser Block
    ! genau am Dateiende endet (dann fehlt der IEND) oder der Vorschub die Grenze von int64 überliefe. Die Rechnung
    ! vergleicht vorher mit den verbleibenden Bytes, statt zu addieren. Öffentlich nur für einen Modultest, der den
    ! Grenzfall bei file_size == huge(0_int64) prüft, ohne eine große Datei anzulegen.
    pure function png_next_position(position, file_size, chunk_length) result(next_position)
        integer(int64), intent(in) :: position, file_size, chunk_length
        integer(int64) :: next_position

        if (chunk_length >= file_size - position + 1_int64 - 12_int64) then
            next_position = 0_int64
        else
            next_position = position + 12_int64 + chunk_length
        end if
    end function png_next_position

    ! Vier Bytes als Zahl (großes Ende, vorzeichenlos): Länge eines Blocks oder seine Prüfsumme.
    pure function png_u32(bytes) result(value)
        integer(c_int8_t), intent(in) :: bytes(4)
        integer(int64) :: value

        integer :: i

        value = 0_int64
        do i = 1, 4
            value = value * 256_int64 + int(iand(int(bytes(i), c_int), 255), int64)
        end do
    end function png_u32

    ! Schreibt Bildpunkte (rot, grün, blau, Deckkraft; Spalte; Zeile, die oberste zuerst) als PNG-Datei. Über
    ! save_png_atomic: Scheitert das Schreiben, bleibt eine vorhandene Datei an path stehen, statt abgeschnitten zu
    ! werden (volle Platte, Grenze der Dateigröße; gfortran und SDL melden beides nicht zuverlässig).
    function write_png(path, pixels) result(ok)
        character(len=*), intent(in) :: path
        integer(c_int8_t), intent(in), target :: pixels(:, :, :)
        logical :: ok

        character(len=256) :: message
        type(c_ptr) :: surface

        surface = sdl_create_surface_from(int(size(pixels, 2), c_int), int(size(pixels, 3), c_int), PIXELFORMAT_RGBA_BYTES, &
                                          c_loc(pixels), int(CHANNELS * size(pixels, 2), c_int))
        ok = c_associated(surface)
        if (ok) then
            ok = save_png_atomic(surface, path, message)
            call sdl_destroy_surface(surface)
        else
            call text_lock%lock()
            message = sdl_get_error()
            call text_lock%unlock()
        end if
        if (.not. ok) print '(4a)', "Bild nicht schreibbar (", path, "): ", trim(message)
    end function write_png

    ! Name eines eingebetteten Bilds nach Inhalt: Name, Kennzahl der Bytes (64 Bit) und Länge, getrennt durch
    ! NUL, das in keinem Pfad vorkommt. Eine neu exportierte Datei mit anderem Bild unter demselben Namen ist so ein
    ! anderer Platz; gleiche Bytes teilen ihn. FNV-1a in acht Bahnen über Worte zu vier Bytes (wie file_signature, dort
    ! vier): als eine Feldoperation je acht Worte rechnet der Prozessor sie nebeneinander (Bistro: 720 MB je Laden).
    ! Nach jeder Multiplikation mischt ein Xorshift das oberste Bit nach unten: Ohne ihn wirkte Bit 31 eines Worts nur
    ! auf Bit 31 der Bahn, und zwei solche Änderungen höben sich auf. Jeder Schritt bleibt umkehrbar, also ändert ein
    ! einzelnes anderes Wort oder Byte die Kennzahl sicher. Liegen die Bytes nicht auf vier Bytes ausgerichtet (ein
    ! Ausschnitt), rechnet es über eine ausgerichtete Kopie.
    function embedded_name(name, bytes) result(key)
        character(len=*), intent(in) :: name
        integer(c_int8_t), intent(in), target, contiguous :: bytes(:)
        character(len=:), allocatable :: key
        call embedded_name_into(name, bytes, key)
    end function embedded_name

    ! Dasselbe als Unterprogramm: Die Länge des Ergebnisses liegt beim Aufrufer, nicht statisch an der Aufrufstelle
    ! (threads.f90, text_lock). Für Stellen, die Hauptprogramm und Vorladethread beide durchlaufen (picture_key).
    subroutine embedded_name_into(name, bytes, key)
        character(len=*), intent(in) :: name
        integer(c_int8_t), intent(in), target, contiguous :: bytes(:)
        character(len=:), allocatable, intent(out) :: key
        character(40) :: text
        write(text,'(z16.16,a,i0)') image_hash(bytes),achar(0),size(bytes)
        key = name // achar(0) // trim(text)
    end subroutine embedded_name_into

    ! Schlüssel, unter dem ein Bild geführt wird: der Name, bei als Zahlen gelesenen Bildern (Normalen, Rauheit) mit
    ! einem Zusatz. Dasselbe Bild kann als Farbe und als Zahlen gebraucht werden; das sind zwei Texturen.
    pure function image_key(name, linear) result(key)
        character(len=*), intent(in) :: name
        logical, intent(in) :: linear
        character(len=:), allocatable :: key

        call image_key_into(name, linear, key)
    end function image_key

    ! Dasselbe als Unterprogramm (wie embedded_name_into).
    pure subroutine image_key_into(name, linear, key)
        character(len=*), intent(in) :: name
        logical, intent(in) :: linear
        character(len=:), allocatable, intent(out) :: key

        if (linear) then
            key = name // "#linear"
        else
            key = name
        end if
    end subroutine image_key_into

    ! Macht aus einer von SDL3_image geladenen Surface ein entpacktes Bild und gibt die Surface frei. gray_depth:
    ! Bittiefe einer Graustufen-PNG (bis 8), deren Palette exact_gray_palette richtigstellt; sonst 0.
    function decode_surface(file_surface, name, gray_depth) result(image)
        type(c_ptr), intent(in) :: file_surface
        character(len=*), intent(in) :: name
        integer, intent(in) :: gray_depth
        type(decoded_image) :: image

        if (.not. c_associated(file_surface)) then
            call text_lock%lock()
            print '(4a)', "Textur nicht ladbar (", brief_image_name(name), "): ", sdl_get_error()
            call text_lock%unlock()
            return
        end if
        if (gray_depth > 0) call exact_gray_palette(file_surface, gray_depth)
        image%surface = sdl_convert_surface(file_surface, PIXELFORMAT_RGBA_BYTES)
        call sdl_destroy_surface(file_surface)
        if (.not. c_associated(image%surface)) then
            call text_lock%lock()
            print '(4a)', "Textur nicht umwandelbar (", brief_image_name(name), "): ", sdl_get_error()
            call text_lock%unlock()
            return
        end if
        call adopt_surface(image, name)
    end function decode_surface

    ! Übernimmt die Surface in image%surface (Bildpunkte rot, grün, blau, Deckkraft): Maße, Zeilen, Deckung, Mittel.
    subroutine adopt_surface(image, name)
        type(decoded_image), intent(inout) :: image
        character(len=*), intent(in) :: name

        type(sdl_surface), pointer :: surface

        call c_f_pointer(image%surface, surface)
        image%width = int(surface%w)
        image%height = int(surface%h)
        if (image%width <= 0 .or. image%height <= 0 .or. surface%pitch < CHANNELS * image%width &
            .or. .not. c_associated(surface%pixels)) then
            call text_lock%lock()
            print '(3a)', "Textur hat unerwartete Maße (", brief_image_name(name), ")"
            call text_lock%unlock()
            call image%release()
            return
        end if
        call c_f_pointer(surface%pixels, image%rows, [int(surface%pitch), image%height])
        associate (rows => image%rows, width => image%width)
            ! Vorzeichenbehaftete Bytes: -1 entspricht 255, also voll deckend.
            image%translucent = any(rows(CHANNELS:CHANNELS * width:CHANNELS, :) /= -1_c_int8_t)
            image%mean = mean_color(rows, width, image%height)
        end associate
    end subroutine adopt_surface

    ! Mittlere Farbe eines Bildes, von sRGB nach linear (genähert mit dem Exponenten 2,2). Bis MEAN_SAMPLES Bildpunkte
    ! zählen alle; bei größeren Bildern jeder step-te in der Reihenfolge des Lesens (Zeile für Zeile), mit einer
    ! Schrittweite, die mit der Breite keinen Teiler gemeinsam hat: Dann wandern die Stichproben von Zeile zu Zeile
    ! durch alle Spalten, jede Zeile kommt vor, und ein Muster, dessen Periode die Breite teilt (kachelbare
    ! Texturen), wird in jeder Lage gleich oft getroffen; ein festes Raster (jede 16. Zeile und Spalte) träfe solche
    ! Muster immer an derselben Stelle. Gezählt wird je Kanal, wie oft jeder der 256 Werte vorkommt; umgerechnet wird
    ! erst die Summe. Gemessen an einer JPG-Datei mit 4096 x 4096 Bildpunkten (Entpacken rund 120 ms): Alle Bildpunkte
    ! zu zählen kostete im Profil release 14 ms, im Profil debug aber 280 ms; mit MEAN_SAMPLES sind es 0,3 und 1 ms,
    ! gleich wie groß das Bild ist.
    pure function mean_color(rows, width, height) result(mean)
        integer(c_int8_t), intent(in) :: rows(:, :)
        integer, intent(in) :: width, height
        real(c_float) :: mean(3)

        integer(int64) :: counts(0:255, 3), pixels, step, at, samples
        real(real64) :: total
        integer :: row, column, channel, level

        pixels = int(width, int64) * height
        step = pixels / MEAN_SAMPLES
        if (step <= 1) then
            step = 1
        else
            do while (common_divisor(step, int(width, int64)) /= 1)
                step = step + 1
            end do
        end if
        counts = 0
        samples = 0
        do at = 0, pixels - 1, step
            row = int(at / width) + 1
            column = int(mod(at, int(width, int64)))
            do channel = 1, 3
                ! Vorzeichenbehaftete Bytes: iand macht daraus 0 bis 255.
                level = iand(int(rows(CHANNELS * column + channel, row)), 255)
                counts(level, channel) = counts(level, channel) + 1
            end do
            samples = samples + 1
        end do
        do channel = 1, 3
            total = 0.0_real64
            do level = 0, 255
                total = total + real(counts(level, channel), real64) * (real(level, real64) / 255.0_real64)**2.2_real64
            end do
            mean(channel) = real(total / real(max(1_int64, samples), real64), c_float)
        end do
    end function mean_color

    ! Größter gemeinsamer Teiler zweier positiver Zahlen.
    pure function common_divisor(a, b) result(divisor)
        integer(int64), intent(in) :: a, b
        integer(int64) :: divisor

        integer(int64) :: rest, other

        divisor = a
        other = b
        do while (other /= 0)
            rest = mod(divisor, other)
            divisor = other
            other = rest
        end do
    end function common_divisor

    pure function valid(self) result(is_valid)
        class(decoded_image), intent(in) :: self
        logical :: is_valid

        is_valid = associated(self%rows)
    end function valid

    ! Speicher, den das entpackte Bild belegt.
    pure function bytes(self) result(count)
        class(decoded_image), intent(in) :: self
        integer(int64) :: count

        count = int(CHANNELS, int64) * self%width * self%height
        if(self%mips%valid) count=self%mips%payload_bytes
    end function bytes

    subroutine release(self)
        class(decoded_image), intent(inout) :: self

        if (c_associated(self%surface)) call sdl_destroy_surface(self%surface)
        if(associated(self%mip_pixels)) deallocate(self%mip_pixels)
        self%surface = c_null_ptr
        self%rows => null()
    end subroutine release

end module images
