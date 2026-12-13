! Eine Textur, deren Inhalt sich Bild für Bild ersetzen lässt: das Ziel der Video-Wiedergabe. Anders als die
! Texturen aus Dateien (textures.f90) hat sie keine Mipmap-Stufen und behält ihren Zwischenspeicher fürs Hochladen.
module video_surface
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_int8_t, c_null_ptr, c_ptr
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    implicit none
    private

    public :: moving_picture

    type :: moving_picture
        type(c_ptr) :: device = c_null_ptr
        type(c_ptr) :: texture = c_null_ptr
        type(c_ptr) :: transfer = c_null_ptr
        integer :: width = 0, height = 0
    contains
        procedure :: create
        procedure :: show
        procedure :: release
    end type moving_picture

contains

    ! Legt die Textur an (Farben im sRGB-Raum, vier Bytes je Bildpunkt), anfangs schwarz und deckend.
    function create(self, device, width, height) result(ok)
        class(moving_picture), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: width, height
        logical :: ok

        type(sdl_gpu_texture_create_info) :: texture_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        integer(c_int8_t), allocatable :: black(:, :)

        call self%release()
        self%device = device
        self%width = width
        self%height = height
        texture_info%type = SDL_GPU_TEXTURETYPE_2D
        texture_info%format = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB
        texture_info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        texture_info%width = int(width, uint32)
        texture_info%height = int(height, uint32)
        texture_info%layer_count_or_depth = 1
        texture_info%num_levels = 1
        self%texture = sdl_create_gpu_texture(device, texture_info)
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(4 * width * height, uint32)
        self%transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        ok = c_associated(self%texture) .and. c_associated(self%transfer)
        if (.not. ok) then
            print '(2a)', "Video, Textur anlegen: ", sdl_get_error()
            call self%release()
            return
        end if
        allocate (black(4 * width, height))
        black = 0_c_int8_t
        black(4::4, :) = -1_c_int8_t
        call self%show(black)
    end function create

    ! Ersetzt den Inhalt: rows(:, zeile) sind die Bytes einer Bildzeile (rot, grün, blau, Deckkraft je Bildpunkt),
    ! oberste Zeile zuerst; eine Zeile darf länger sein als das Bild breit ist.
    subroutine show(self, rows)
        class(moving_picture), intent(in) :: self
        integer(c_int8_t), intent(in) :: rows(:, :)

        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: address, commands, copy_pass
        integer(c_int8_t), pointer :: mapped(:, :)
        logical(c_bool) :: done

        if (.not. c_associated(self%texture)) return
        if (size(rows, 1) < 4 * self%width .or. size(rows, 2) < self%height) return
        address = sdl_map_gpu_transfer_buffer(self%device, self%transfer, .true._c_bool)
        if (.not. c_associated(address)) return
        call c_f_pointer(address, mapped, [4 * self%width, self%height])
        mapped = rows(:4 * self%width, :self%height)
        call sdl_unmap_gpu_transfer_buffer(self%device, self%transfer)
        source%transfer_buffer = self%transfer
        source%pixels_per_row = int(self%width, uint32)
        source%rows_per_layer = int(self%height, uint32)
        destination%texture = self%texture
        destination%w = int(self%width, uint32)
        destination%h = int(self%height, uint32)
        destination%d = 1
        commands = sdl_acquire_gpu_command_buffer(self%device)
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        ! Frischer Speicher für die Textur, statt auf Bilder zu warten, die sie noch benutzen.
        call sdl_upload_to_gpu_texture(copy_pass, source, destination, .true._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        done = sdl_submit_gpu_command_buffer(commands)
    end subroutine show

    subroutine release(self)
        class(moving_picture), intent(inout) :: self

        if (c_associated(self%device)) then
            if (c_associated(self%texture)) call sdl_release_gpu_texture(self%device, self%texture)
            if (c_associated(self%transfer)) call sdl_release_gpu_transfer_buffer(self%device, self%transfer)
        end if
        self%texture = c_null_ptr
        self%transfer = c_null_ptr
        self%width = 0
        self%height = 0
    end subroutine release

end module video_surface
