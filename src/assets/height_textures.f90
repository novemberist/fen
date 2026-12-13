! Höhen auf der Grafikkarte für Parallax: je Höhenkennung eine Textur
! R16_UNORM (linear, Weiß hoch) mit allen Mipstufen. Die Stufen rechnet die CPU als Mittel über 2 × 2 Texel in
! fester Folge: unabhängig von Threads und Treiber, ohne Farbziel und ohne Mipmap-Durchgang der Karte.
! Hochgeladen wird erst, wenn ein Teil POM mit dieser Höhe bekommt; was kein Teil mehr braucht, wird frei.
module height_textures
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int16_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: height_maps, only: height_pool, MAX_HEIGHT_SLOTS
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    implicit none
    private

    ! Deckel aller Höhen auf der Karte einschließlich Mips (Vereinbarung des Höhenvertrags).
    integer(int64), parameter, public :: MAX_HEIGHT_GPU_BYTES = 134217728_int64
    ! Versatz jeder Mipstufe im Transferbuffer (Vielfaches für vkCmdCopyBufferToImage).
    integer(int64), parameter :: LEVEL_ALIGN = 16_int64

    type :: height_texture
        integer :: id = 0
        type(c_ptr) :: texture = c_null_ptr
        integer(int64) :: bytes = 0
        logical :: used = .false.
    end type height_texture

    type, public :: height_texture_cache
        private
        type(height_texture) :: entries(MAX_HEIGHT_SLOTS)
        integer(int64), public :: bytes = 0
        integer, public :: count = 0
        ! 0 ungeprüft, 1 R16_UNORM nutzbar, 2 nicht (dann kein POM, eine Meldung).
        integer :: format_state = 0
    contains
        procedure :: begin_use
        procedure :: get
        procedure :: finish_use
        procedure :: destroy
    end type height_texture_cache

    public :: height_mip_levels, height_mip_words
contains
    ! Zahl der Stufen bis 1 × 1 und die Maße jeder Stufe (dims(1:2, Stufe)).
    pure function height_mip_levels(width, rows) result(levels)
        integer, intent(in) :: width, rows
        integer :: levels
        levels = bit_size(0) - leadz(max(width, rows, 1))
    end function height_mip_levels

    ! Alle Stufen als 16-Bit-Zahlen hintereinander (je Stufe ab offsets(Stufe) Bytes, auf LEVEL_ALIGN gerundet);
    ! Stufe k + 1 ist das Mittel der 2 × 2 Texel von Stufe k (bei ungerader Seite fällt die letzte Spalte/Zeile weg,
    ! wie beim Halbieren üblich). Die Werte bleiben bis zur letzten Rundung Float in fester Folge.
    subroutine height_mip_words(values, words, offsets, dims)
        real(c_float), intent(in) :: values(:, :)
        integer(c_int16_t), allocatable, intent(out) :: words(:)
        integer(int64), allocatable, intent(out) :: offsets(:)
        integer, allocatable, intent(out) :: dims(:, :)
        real(c_float), allocatable :: level(:, :), next(:, :)
        integer(int64) :: total
        integer :: levels, k, x, y, w, h

        levels = height_mip_levels(size(values, 1), size(values, 2))
        allocate (offsets(levels), dims(2, levels))
        w = size(values, 1)
        h = size(values, 2)
        total = 0
        do k = 1, levels
            dims(:, k) = [w, h]
            offsets(k) = total
            total = total + ((2_int64 * w * h + LEVEL_ALIGN - 1) / LEVEL_ALIGN) * LEVEL_ALIGN
            w = max(1, w / 2)
            h = max(1, h / 2)
        end do
        allocate (words(total / 2))
        words = 0
        level = values
        do k = 1, levels
            if (k > 1) then
                w = dims(1, k)
                h = dims(2, k)
                allocate (next(w, h))
                do concurrent (y = 1:h, x = 1:w)
                    block
                        integer :: x0, x1, y0, y1
                        x0 = min(2 * x - 1, size(level, 1))
                        x1 = min(2 * x, size(level, 1))
                        y0 = min(2 * y - 1, size(level, 2))
                        y1 = min(2 * y, size(level, 2))
                        next(x, y) = ((level(x0, y0) + level(x1, y0)) + (level(x0, y1) + level(x1, y1))) * 0.25_c_float
                    end block
                end do
                call move_alloc(next, level)
            end if
            do concurrent (y = 1:dims(2, k), x = 1:dims(1, k))
                block
                    integer :: n
                    n = nint(min(max(level(x, y), 0.0_c_float), 1.0_c_float) * 65535.0_c_float)
                    if (n > 32767) n = n - 65536
                    words(offsets(k) / 2 + int(y - 1, int64) * dims(1, k) + x) = int(n, c_int16_t)
                end block
            end do
        end do
    end subroutine height_mip_words

    ! Zu Beginn einer Bestimmung aller Teile: Was danach nicht über get verlangt wird, gibt finish_use frei.
    subroutine begin_use(self)
        class(height_texture_cache), intent(inout) :: self
        self%entries%used = .false.
    end subroutine begin_use

    ! Textur der Höhe id (lädt sie beim ersten Mal hoch); c_null_ptr ohne Gerät oder mit Grund in error.
    function get(self, device, pool, id, error) result(texture)
        class(height_texture_cache), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        type(height_pool), intent(in) :: pool
        integer, intent(in) :: id
        character(len=:), allocatable, intent(out) :: error
        type(c_ptr) :: texture
        real(c_float), allocatable :: values(:, :)
        integer(c_int16_t), allocatable, target :: words(:)
        integer(int64), allocatable :: offsets(:)
        integer, allocatable :: dims(:, :)
        integer :: i, free

        texture = c_null_ptr
        error = ''
        if (.not. c_associated(device)) return
        free = 0
        do i = 1, MAX_HEIGHT_SLOTS
            if (self%entries(i)%id == id .and. c_associated(self%entries(i)%texture)) then
                self%entries(i)%used = .true.
                texture = self%entries(i)%texture
                return
            end if
            if (free == 0 .and. .not. c_associated(self%entries(i)%texture)) free = i
        end do
        if (self%format_state == 0) then
            self%format_state = 2
            if (sdl_gpu_texture_supports_format(device, SDL_GPU_TEXTUREFORMAT_R16_UNORM, SDL_GPU_TEXTURETYPE_2D, &
                                                SDL_GPU_TEXTUREUSAGE_SAMPLER)) self%format_state = 1
        end if
        error = 'die Grafikkarte kann R16_UNORM nicht abtasten'
        if (self%format_state /= 1) return
        error = 'Höhe nicht mehr vorhanden'
        if (pool%resolve(id) == 0) return
        call pool%field(id, values)
        error = 'Speicher nicht verfügbar'
        if (.not. allocated(values)) return
        call height_mip_words(values, words, offsets, dims)
        error = 'Deckel von 128 MiB für Höhen auf der Grafikkarte erreicht'
        if (self%bytes + 2_int64 * size(words, kind=int64) > MAX_HEIGHT_GPU_BYTES) return
        error = 'kein freier Platz'
        if (free == 0) return
        texture = upload(device, words, offsets, dims)
        error = 'Hochladen gescheitert: ' // sdl_get_error()
        if (.not. c_associated(texture)) return
        error = ''
        self%entries(free) = height_texture(id, texture, 2_int64 * size(words, kind=int64), .true.)
        self%bytes = self%bytes + self%entries(free)%bytes
        self%count = self%count + 1
    end function get

    ! Gibt frei, was seit begin_use kein Teil verlangt hat (auch Höhen, die es nicht mehr gibt).
    subroutine finish_use(self, device)
        class(height_texture_cache), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer :: i
        do i = 1, MAX_HEIGHT_SLOTS
            if (self%entries(i)%used .or. .not. c_associated(self%entries(i)%texture)) cycle
            call release(self, device, i)
        end do
    end subroutine finish_use

    subroutine destroy(self, device)
        class(height_texture_cache), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer :: i
        do i = 1, MAX_HEIGHT_SLOTS
            if (c_associated(self%entries(i)%texture)) call release(self, device, i)
        end do
    end subroutine destroy

    subroutine release(self, device, i)
        type(height_texture_cache), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: i
        if (c_associated(device)) call sdl_release_gpu_texture(device, self%entries(i)%texture)
        self%bytes = self%bytes - self%entries(i)%bytes
        self%count = self%count - 1
        self%entries(i) = height_texture()
    end subroutine release

    ! Abgeschlossen bei Rückkehr im Sinne der Abgabe: Der Befehlspuffer ist abgegeben und läuft vor jedem späteren.
    function upload(device, words, offsets, dims) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int16_t), intent(in), target :: words(:)
        integer(int64), intent(in) :: offsets(:)
        integer, intent(in) :: dims(:, :)
        type(c_ptr) :: texture
        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, mapped_address, command, copy_pass
        integer(c_int16_t), pointer :: mapped(:)
        integer :: level
        logical :: ok, ignored

        ok = .false.
        transfer = c_null_ptr
        command = c_null_ptr
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = SDL_GPU_TEXTUREFORMAT_R16_UNORM
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(dims(1, 1), uint32)
        info%height = int(dims(2, 1), uint32)
        info%layer_count_or_depth = 1
        info%num_levels = int(size(offsets), uint32)
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) goto 900
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(2 * size(words), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) goto 900
        mapped_address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        if (.not. c_associated(mapped_address)) goto 900
        call c_f_pointer(mapped_address, mapped, [size(words)])
        mapped = words
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        command = sdl_acquire_gpu_command_buffer(device)
        if (.not. c_associated(command)) goto 900
        copy_pass = sdl_begin_gpu_copy_pass(command)
        if (.not. c_associated(copy_pass)) goto 900
        source%transfer_buffer = transfer
        destination%texture = texture
        destination%d = 1
        do level = 1, size(offsets)
            source%offset = int(offsets(level), uint32)
            source%pixels_per_row = int(dims(1, level), uint32)
            source%rows_per_layer = int(dims(2, level), uint32)
            destination%mip_level = int(level - 1, uint32)
            destination%w = source%pixels_per_row
            destination%h = source%rows_per_layer
            call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        end do
        call sdl_end_gpu_copy_pass(copy_pass)
        ok = sdl_submit_gpu_command_buffer(command)
        command = c_null_ptr
900     if (c_associated(command)) ignored = sdl_cancel_gpu_command_buffer(command)
        if (c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device, transfer)
        if (.not. ok) then
            if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
            texture = c_null_ptr
        end if
    end function upload
end module height_textures
