! Linsendreck: eine feste, kameraorientierte Graustufenmaske D, die das Leuchten heller Stellen B
! moduliert. Die Nachbearbeitung rechnet aus der fertigen ersten Leuchtstufe B·(1 + k·D) in ein eigenes Ziel halber
! Szenengröße (shaders/lens_dirt.frag); das Grundbild wird nie mit D multipliziert, ohne Leuchten bleibt der Dreck
! unsichtbar. Maske: eigene PNG8 in Graustufen oder RGB/RGBA8 mit R = G = B und voller Deckkraft, höchstens
! 2048 × 2048, gelesen als lineare UNORM-Werte (Weiß streut am stärksten, Schwarz nicht). Sie wird bildfüllend auf
! das Seitenverhältnis des Ziels gestreckt, (0, 0) links oben.
module lens_dirt
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_int8_t, c_loc, c_null_ptr, &
        c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: images, only: decoded_image, decode_bytes
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    implicit none
    private

    public :: dirt_mask, dirt_pixels, lens_dirt_mask, read_dirt_mask, dirt_strength_valid, dirt_glow

    integer, parameter, public :: DIRT_MAX_SIZE = 2048
    real(c_float), parameter, public :: DIRT_MAX_STRENGTH = 2.0_c_float
    ! Größte PNG-Datei; eine Maske von 2048² in Graustufen ist entpackt 4 MiB.
    integer(int64), parameter :: DIRT_MAX_FILE = 32_int64 * 1024 * 1024

    ! Die Maske samt Mipmap-Stufen auf der CPU: Stufe 1 zuerst, je Stufe Zeile für Zeile von oben, ein Byte je Punkt.
    ! Jede Stufe beginnt an einem Vielfachen von 16 Bytes (Versatz im Transferpuffer).
    type :: dirt_pixels
        integer :: levels = 0
        integer, allocatable :: widths(:), heights(:), offsets(:)
        integer(c_int8_t), allocatable :: bytes(:)
    end type dirt_pixels

    ! Besitzer der einen Maske der Engine. Er liegt hier statt in engine_world, weil der Renderer Textur und Sampler
    ! beim Zeichnen nachsieht: Der Bildauftrag trägt nur die Stärke (light_setup%lens_dirt), keinen Zeiger, der nach
    ! einem Wechsel der Maske auf eine freigegebene Textur zeigen könnte. Nur im Hauptthread benutzen.
    type :: dirt_mask
        type(c_ptr) :: texture = c_null_ptr, sampler = c_null_ptr
        ! Aufgelöster Pfad der geladenen Maske, leer ohne Maske. Ohne Gerät (headless) wird geprüft und nur er gehalten.
        character(len=:), allocatable :: path
        integer :: width = 0, height = 0, levels = 0
    contains
        procedure :: load
        procedure :: clear
        procedure :: current_path
    end type dirt_mask

    type(dirt_mask), save :: lens_dirt_mask

contains

    ! Stärke k des Drecks: endlich, 0 bis DIRT_MAX_STRENGTH.
    elemental logical function dirt_strength_valid(strength)
        real(c_float), intent(in) :: strength

        dirt_strength_valid = ieee_is_finite(strength)
        if (dirt_strength_valid) dirt_strength_valid = strength >= 0.0_c_float .and. strength <= DIRT_MAX_STRENGTH
    end function dirt_strength_valid

    ! Rechenvorschrift des Shaders für einen Kanal (Orakel der Prüfungen): Leuchten B, Maske D in 0..1, Stärke k.
    elemental real(c_float) function dirt_glow(glow, mask, strength)
        real(c_float), intent(in) :: glow, mask, strength

        dirt_glow = glow * (1.0_c_float + strength * mask)
    end function dirt_glow

    function current_path(self) result(path)
        class(dirt_mask), intent(in) :: self
        character(len=:), allocatable :: path

        path = ""
        if (allocated(self%path)) path = self%path
    end function current_path

    ! Liest und prüft die Maske path; mit Gerät kommt sie samt Mipmaps auf die Karte und ersetzt die bisherige. Bei
    ! einem Fehler steht der Grund in error, und die bisherige Maske bleibt unverändert.
    subroutine load(self, device, path, error)
        class(dirt_mask), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error

        type(dirt_pixels) :: pixels
        type(c_ptr) :: texture, sampler

        call read_dirt_mask(path, pixels, error)
        if (len(error) > 0) return
        texture = c_null_ptr
        sampler = c_null_ptr
        if (c_associated(device)) then
            call upload(device, pixels, texture, sampler)
            if (.not. c_associated(texture)) then
                error = "Anlage auf der Karte: " // sdl_get_error()
                return
            end if
        end if
        call self%clear(device)
        self%texture = texture
        self%sampler = sampler
        self%path = path
        self%width = pixels%widths(1)
        self%height = pixels%heights(1)
        self%levels = pixels%levels
    end subroutine load

    ! Gibt die Maske frei (mehrfach sicher). SDL gibt die Textur erst frei, wenn abgegebene Aufträge fertig sind.
    subroutine clear(self, device)
        class(dirt_mask), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        if (c_associated(device)) then
            if (c_associated(self%texture)) call sdl_release_gpu_texture(device, self%texture)
            if (c_associated(self%sampler)) call sdl_release_gpu_sampler(device, self%sampler)
        end if
        self%texture = c_null_ptr
        self%sampler = c_null_ptr
        self%path = ""
        self%width = 0
        self%height = 0
        self%levels = 0
    end subroutine clear

    ! Liest eine Maske ohne Gerät: PNG-Kopf vor dem Decoder prüfen (Signatur, IHDR, Maße 1..2048, 8 Bit, Graustufen,
    ! RGB oder RGBA ohne Palette), entpacken, volle Deckkraft und R = G = B verlangen, Bytes unverändert als Maske
    ! nehmen (keine sRGB-Dekodierung) und die Mipmap-Stufen als 2×2-Mittel mit Rundung anhängen.
    subroutine read_dirt_mask(path, pixels, error)
        character(len=*), intent(in) :: path
        type(dirt_pixels), intent(out) :: pixels
        character(len=:), allocatable, intent(out) :: error

        integer(c_int8_t), allocatable, target :: content(:)
        type(decoded_image) :: image
        integer(int64) :: file_bytes
        integer :: unit, status, header(29), width, height, level, total, x, y, r, g, b

        error = ""
        if (len(path) == 0) then
            error = "kein Pfad"
            return
        end if
        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) then
            error = "Datei fehlt oder ist nicht lesbar"
            return
        end if
        inquire (unit=unit, size=file_bytes)
        if (file_bytes < 33 .or. file_bytes > DIRT_MAX_FILE) then
            close (unit)
            error = "keine PNG-Datei bis 32 MiB"
            return
        end if
        allocate (content(file_bytes), stat=status)
        if (status == 0) read (unit, iostat=status) content
        close (unit)
        if (status /= 0) then
            error = "PNG nicht lesbar"
            return
        end if
        header = iand(int(content(:29)), 255)
        if (any(header(:8) /= [137, 80, 78, 71, 13, 10, 26, 10]) .or. any(header(9:16) /= [0, 0, 0, 13, 73, 72, 68, 82])) then
            error = "PNG-Signatur oder IHDR ungültig"
            return
        end if
        ! Hohe Größenbytes zuerst, damit nichts überläuft.
        if (any(header([17, 18, 21, 22]) /= 0)) then
            error = "Maske größer als 2048 × 2048"
            return
        end if
        width = header(19) * 256 + header(20)
        height = header(23) * 256 + header(24)
        if (width < 1 .or. height < 1 .or. width > DIRT_MAX_SIZE .or. height > DIRT_MAX_SIZE) then
            error = "Maße außerhalb 1..2048"
            return
        end if
        if (header(25) /= 8 .or. all(header(26) /= [0, 2, 6])) then
            error = "PNG muss Graustufen, RGB oder RGBA mit 8 Bit je Kanal sein (keine Palette)"
            return
        end if
        if (any(header(27:28) /= 0) .or. header(29) > 1) then
            error = "PNG-Kompression, Filter oder Interlace ungültig"
            return
        end if
        image = decode_bytes("Linsendreck", content)
        if (.not. image%valid()) then
            error = "PNG-Decoder fehlgeschlagen"
            return
        end if
        if (image%width /= width .or. image%height /= height) then
            error = "entpackte Maße weichen vom Kopf ab"
        else if (image%translucent) then
            error = "Maske muss voll deckend sein"
        else
            call plan_levels(width, height, pixels)
            total = pixels%offsets(pixels%levels) + pixels%widths(pixels%levels) * pixels%heights(pixels%levels)
            allocate (pixels%bytes(total))
            pixels%bytes = 0_c_int8_t
            outer: do y = 1, height
                do x = 0, width - 1
                    r = iand(int(image%rows(4 * x + 1, y)), 255)
                    g = iand(int(image%rows(4 * x + 2, y)), 255)
                    b = iand(int(image%rows(4 * x + 3, y)), 255)
                    if (r /= g .or. g /= b) then
                        error = "Maske muss grau sein (R = G = B)"
                        exit outer
                    end if
                    pixels%bytes((y - 1) * width + x + 1) = image%rows(4 * x + 1, y)
                end do
            end do outer
            if (len(error) == 0) then
                do level = 2, pixels%levels
                    call reduce_level(pixels, level)
                end do
            end if
        end if
        call image%release()
        if (len(error) > 0) then
            pixels%levels = 0
            if (allocated(pixels%bytes)) deallocate (pixels%bytes)
        end if
    end subroutine read_dirt_mask

    ! Stufen bis 1 × 1 (Größe je Stufe wie bei Vulkan: halbiert, abgerundet, mindestens 1).
    subroutine plan_levels(width, height, pixels)
        integer, intent(in) :: width, height
        type(dirt_pixels), intent(inout) :: pixels

        integer :: level, offset

        pixels%levels = 1
        do while (max(width, height) / 2**pixels%levels > 0)
            pixels%levels = pixels%levels + 1
        end do
        allocate (pixels%widths(pixels%levels), pixels%heights(pixels%levels), pixels%offsets(pixels%levels))
        offset = 1
        do level = 1, pixels%levels
            pixels%widths(level) = max(width / 2**(level - 1), 1)
            pixels%heights(level) = max(height / 2**(level - 1), 1)
            pixels%offsets(level) = offset
            offset = offset + 16 * ((pixels%widths(level) * pixels%heights(level) + 15) / 16)
        end do
    end subroutine plan_levels

    ! Stufe level aus der vorigen: Mittel aus 2 × 2 Punkten (am Rand einer ungeraden oder einspaltigen Stufe der
    ! letzte Punkt doppelt), gerundet.
    subroutine reduce_level(pixels, level)
        type(dirt_pixels), intent(inout) :: pixels
        integer, intent(in) :: level

        integer :: x, y, x0, x1, y0, y1, w, sw, sh, from, into, total

        w = pixels%widths(level)
        sw = pixels%widths(level - 1)
        sh = pixels%heights(level - 1)
        from = pixels%offsets(level - 1)
        into = pixels%offsets(level)
        do y = 0, pixels%heights(level) - 1
            y0 = min(2 * y, sh - 1)
            y1 = min(2 * y + 1, sh - 1)
            do x = 0, w - 1
                x0 = min(2 * x, sw - 1)
                x1 = min(2 * x + 1, sw - 1)
                total = byte_at(from + y0 * sw + x0) + byte_at(from + y0 * sw + x1) &
                        + byte_at(from + y1 * sw + x0) + byte_at(from + y1 * sw + x1)
                pixels%bytes(into + y * w + x) = int((total + 2) / 4, c_int8_t)
            end do
        end do

    contains

        integer function byte_at(index)
            integer, intent(in) :: index

            byte_at = iand(int(pixels%bytes(index)), 255)
        end function byte_at

    end subroutine reduce_level

    ! R8-Textur mit allen Stufen über einen eigenen Befehlspuffer, dazu ein linearer Sampler mit Mipmaps und
    ! Randklemmung (kein Wiederholen über den Bildrand). Scheitert etwas, ist texture nicht gesetzt.
    subroutine upload(device, pixels, texture, sampler)
        type(c_ptr), intent(in) :: device
        type(dirt_pixels), intent(in) :: pixels
        type(c_ptr), intent(out) :: texture, sampler

        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_sampler_create_info) :: sampler_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        integer :: level
        logical(c_bool) :: done, ignored

        texture = c_null_ptr
        sampler = c_null_ptr
        transfer = c_null_ptr
        commands = c_null_ptr
        done = .false.
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = SDL_GPU_TEXTUREFORMAT_R8_UNORM
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(pixels%widths(1), uint32)
        info%height = int(pixels%heights(1), uint32)
        info%layer_count_or_depth = 1
        info%num_levels = int(pixels%levels, uint32)
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) return
        sampler_info%min_filter = SDL_GPU_FILTER_LINEAR
        sampler_info%mag_filter = SDL_GPU_FILTER_LINEAR
        sampler_info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_LINEAR
        sampler_info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%max_lod = real(pixels%levels, c_float)
        sampler = sdl_create_gpu_sampler(device, sampler_info)
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(size(pixels%bytes), uint32)
        if (c_associated(sampler)) transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (c_associated(transfer)) then
            address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
            if (c_associated(address)) then
                call c_f_pointer(address, mapped, [size(pixels%bytes)])
                mapped = pixels%bytes
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                commands = sdl_acquire_gpu_command_buffer(device)
            end if
        end if
        if (c_associated(commands)) then
            copy_pass = sdl_begin_gpu_copy_pass(commands)
            if (c_associated(copy_pass)) then
                source%transfer_buffer = transfer
                destination%texture = texture
                destination%d = 1
                do level = 1, pixels%levels
                    source%offset = int(pixels%offsets(level) - 1, uint32)
                    source%pixels_per_row = int(pixels%widths(level), uint32)
                    source%rows_per_layer = int(pixels%heights(level), uint32)
                    destination%mip_level = int(level - 1, uint32)
                    destination%w = source%pixels_per_row
                    destination%h = source%rows_per_layer
                    call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
                end do
                call sdl_end_gpu_copy_pass(copy_pass)
                done = sdl_submit_gpu_command_buffer(commands)
            else
                ignored = sdl_cancel_gpu_command_buffer(commands)
            end if
        end if
        if (c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device, transfer)
        if (.not. done) then
            call sdl_release_gpu_texture(device, texture)
            if (c_associated(sampler)) call sdl_release_gpu_sampler(device, sampler)
            texture = c_null_ptr
            sampler = c_null_ptr
        end if
    end subroutine upload

end module lens_dirt
