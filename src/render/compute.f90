! Rechnen auf der Grafikkarte: Compute-Shader als Kerne, die die Engine mit Buffern und Texturen füttert.
!
! Ein Kern (compute_kernel) ist ein übersetzter Compute-Shader samt der Zahl dessen, was er bindet. Ein Lauf (run)
! bekommt, was gebunden wird (compute_bindings), die Zahl der Gruppen und, wenn der Shader einen hat, den
! Uniform-Block. Dazu Helfer, die Buffer und Texturen für solche Kerne anlegen und Zahlen hinein- und wieder
! herausbringen.
!
! Was der Shader wo erwartet, legt SDL3 GPU für SPIR-V fest:
!   Satz 0: erst Texturen mit Sampler, dann Texturen nur zum Lesen (image), dann Buffer nur zum Lesen
!   Satz 1: erst Texturen zum Schreiben (image), dann Buffer zum Lesen und Schreiben
!   Satz 2: Uniform-Buffer
! Die Bindungen zählen in jedem Satz von 0, in dieser Reihenfolge.
!
! Wofür und wofür nicht: Ergebnisse, die die Spiellogik braucht, gehören nicht hierher. Die Karte rundet anders als
! die CPU, und ein Ergebnis kommt erst nach dem Herunterladen zurück (download_floats wartet auf die Karte: für
! Prüfungen, nicht für jedes Bild). Gedacht ist das für alles, was nur das Bild braucht: Licht an Messpunkten,
! Partikel in großer Zahl.
module compute
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_int8_t, c_int16_t, c_loc, &
        c_null_char, c_null_ptr, c_ptr, c_size_t, c_int32_t
    use :: gpu_helpers, only: begin_compute_pass, bind_compute_samplers, bind_compute_storage_buffers, &
        bind_compute_storage_textures
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: spirv_patch, only: set_spec_constants
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_PIPELINES
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: compute_kernel, compute_bindings
    public :: storage_buffer, storage_texture, upload_floats, download_floats, upload_volume, download_volume, &
              download_half_volume, copy_texture_region, &
              sampled_texture, upload_texture_bytes, download_texture_bytes

    ! So viele Dinge je Art bindet ein Lauf höchstens.
    integer, parameter, public :: MAX_BOUND = 8

    type :: compute_kernel
        type(c_ptr) :: pipeline = c_null_ptr
        ! Größe einer Gruppe je Achse (local_size im Shader) und wie viel der Shader von jeder Art bindet.
        integer :: threads(3) = 1
        integer :: samplers = 0, read_textures = 0, read_buffers = 0, write_textures = 0, write_buffers = 0
        integer :: uniforms = 0
    contains
        procedure :: load
        procedure :: release
        procedure :: ready
        procedure :: groups_for
        procedure :: run
    end type compute_kernel

    ! Was ein Lauf bindet, je Art in der Reihenfolge der Bindungen im Shader. Gezählt wird, was der Kern angibt.
    type :: compute_bindings
        type(c_ptr) :: sampled(MAX_BOUND) = c_null_ptr          ! Texturen, die mit Sampler gelesen werden
        type(c_ptr) :: samplers(MAX_BOUND) = c_null_ptr         ! und ihre Sampler
        type(c_ptr) :: read_textures(MAX_BOUND) = c_null_ptr    ! Texturen nur zum Lesen (image)
        type(c_ptr) :: read_buffers(MAX_BOUND) = c_null_ptr     ! Buffer nur zum Lesen
        type(c_ptr) :: write_textures(MAX_BOUND) = c_null_ptr   ! Texturen zum Schreiben
        ! Mip-Stufe je Texturen zum Schreiben (0 die volle Größe). Dieselbe Textur darf mehrmals mit verschiedenen
        ! Stufen gebunden sein (die Verdeckung im Bildraum braucht es für den Vorpass). Die Stufe steht auch in der
        ! Speichertextur-Bindung, an der die Karte nachliest.
        integer :: write_mips(MAX_BOUND) = 0
        type(c_ptr) :: write_buffers(MAX_BOUND) = c_null_ptr    ! Buffer zum Lesen und Schreiben
    end type compute_bindings

contains

    ! Lädt einen Compute-Shader aus einer SPIR-V-Datei. threads ist seine local_size; die übrigen Zahlen nennen, wie
    ! viel er von jeder Art bindet (ohne Angabe 0). ok sagt, ob es geklappt hat; die Ursache steht im Terminal.
    ! specialization: Werte der Spezialisierungskonstanten mit SpecId 0, 1, … (wie bei load_shader in gpu_helpers).
    subroutine load(self, device, path, threads, ok, samplers, read_textures, read_buffers, write_textures, &
                    write_buffers, uniforms, specialization, strict)
        class(compute_kernel), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        character(len=*), intent(in) :: path
        integer, intent(in) :: threads(3)
        logical, intent(out) :: ok
        integer, intent(in), optional :: samplers, read_textures, read_buffers, write_textures, write_buffers, uniforms
        logical, intent(in), optional :: strict
        integer(c_int32_t), intent(in), optional :: specialization(0:)

        integer(c_int32_t), allocatable :: words(:)
        character(len=:), allocatable :: error
        logical :: patched
        integer(c_int8_t), allocatable, target :: code(:)
        character(len=:), allocatable, target :: entrypoint
        type(sdl_gpu_compute_pipeline_create_info) :: info
        integer :: unit, status, file_size

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        ok = .false.
        self%pipeline = c_null_ptr
        self%threads = max(threads, 1)
        self%samplers = 0
        self%read_textures = 0
        self%read_buffers = 0
        self%write_textures = 0
        self%write_buffers = 0
        self%uniforms = 0
        if (present(samplers)) then
            call limit_miss("Compute-Sampler", samplers - MAX_BOUND, MAX_BOUND)
            self%samplers = min(samplers, MAX_BOUND)
        end if
        if (present(read_textures)) then
            call limit_miss("Compute-Lesetexturen", read_textures - MAX_BOUND, MAX_BOUND)
            self%read_textures = min(read_textures, MAX_BOUND)
        end if
        if (present(read_buffers)) then
            call limit_miss("Compute-Lesepuffer", read_buffers - MAX_BOUND, MAX_BOUND)
            self%read_buffers = min(read_buffers, MAX_BOUND)
        end if
        if (present(write_textures)) then
            call limit_miss("Compute-Schreibtexturen", write_textures - MAX_BOUND, MAX_BOUND)
            self%write_textures = min(write_textures, MAX_BOUND)
        end if
        if (present(write_buffers)) then
            call limit_miss("Compute-Schreibpuffer", write_buffers - MAX_BOUND, MAX_BOUND)
            self%write_buffers = min(write_buffers, MAX_BOUND)
        end if
        if (present(uniforms)) self%uniforms = uniforms

        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) then
            print '(2a)', "Compute-Shader nicht gefunden (erst ./build.sh ausführen, dann aus dem Projektverzeichnis starten): ", path
            return
        end if
        inquire (unit=unit, size=file_size)
        allocate (code(file_size))
        read (unit, iostat=status) code
        close (unit)
        if (status /= 0) then
            print '(2a)', "Compute-Shader nicht lesbar: ", path
            return
        end if
        if (present(specialization)) then
            if (mod(file_size, 4) /= 0) return
            words = transfer(code, 0_c_int32_t, file_size / 4)
            call set_spec_constants(words, specialization, patched, error, strict)
            if (.not. patched) then
                print '(4a)', "Compute-Shader nicht spezialisierbar (", path, "): ", error
                return
            end if
            code = transfer(words, code, file_size)
        end if
        entrypoint = "main" // c_null_char
        info%code_size = int(file_size, c_size_t)
        info%code = c_loc(code)
        info%entrypoint = c_loc(entrypoint)
        info%format = SDL_GPU_SHADERFORMAT_SPIRV
        info%num_samplers = int(self%samplers, uint32)
        info%num_readonly_storage_textures = int(self%read_textures, uint32)
        info%num_readonly_storage_buffers = int(self%read_buffers, uint32)
        info%num_readwrite_storage_textures = int(self%write_textures, uint32)
        info%num_readwrite_storage_buffers = int(self%write_buffers, uint32)
        info%num_uniform_buffers = int(self%uniforms, uint32)
        info%threadcount_x = int(self%threads(1), uint32)
        info%threadcount_y = int(self%threads(2), uint32)
        info%threadcount_z = int(self%threads(3), uint32)
        self%pipeline = sdl_create_gpu_compute_pipeline(device, info)
        ok = c_associated(self%pipeline)
        if (.not. ok) print '(4a)', "SDL_CreateGPUComputePipeline (", path, "): ", sdl_get_error()
    end subroutine load

    subroutine release(self, device)
        class(compute_kernel), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        if (c_associated(self%pipeline)) call sdl_release_gpu_compute_pipeline(device, self%pipeline)
        self%pipeline = c_null_ptr
    end subroutine release

    pure function ready(self) result(is_ready)
        class(compute_kernel), intent(in) :: self
        logical :: is_ready

        is_ready = c_associated(self%pipeline)
    end function ready

    ! So viele Gruppen je Achse braucht es, um items Dinge je Achse abzudecken (aufgerundet; der Shader prüft selbst,
    ! ob eine Stelle noch dazugehört).
    pure function groups_for(self, items) result(groups)
        class(compute_kernel), intent(in) :: self
        integer, intent(in) :: items(3)
        integer :: groups(3)

        groups = max(1, (items + self%threads - 1) / self%threads)
    end function groups_for

    ! Ein Lauf des Kerns im Befehlspuffer command_buffer (zwischen anderen Durchgängen, nicht in einem): bindet, was
    ! bound nennt, und rechnet groups Gruppen je Achse. uniform_data und uniform_bytes: der Uniform-Block des Shaders
    ! (c_loc eines bind(C)-Structs und seine Größe), wenn er einen hat.
    subroutine run(self, command_buffer, bound, groups, uniform_data, uniform_bytes)
        class(compute_kernel), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(compute_bindings), intent(in) :: bound
        integer, intent(in) :: groups(3)
        type(c_ptr), intent(in), optional :: uniform_data
        integer, intent(in), optional :: uniform_bytes

        type(sdl_gpu_storage_texture_read_write_binding), target :: written_textures(MAX_BOUND)
        type(sdl_gpu_storage_buffer_read_write_binding), target :: written_buffers(MAX_BOUND)
        type(sdl_gpu_texture_sampler_binding) :: with_sampler(MAX_BOUND)
        type(c_ptr) :: pass, texture_list, buffer_list
        integer :: i

        if (.not. c_associated(self%pipeline)) return
        do i = 1, self%write_textures
            written_textures(i)%texture = bound%write_textures(i)
            written_textures(i)%mip_level = int(bound%write_mips(i), uint32)
        end do
        do i = 1, self%write_buffers
            written_buffers(i)%buffer = bound%write_buffers(i)
        end do
        texture_list = c_null_ptr
        buffer_list = c_null_ptr
        if (self%write_textures > 0) texture_list = c_loc(written_textures)
        if (self%write_buffers > 0) buffer_list = c_loc(written_buffers)
        pass = begin_compute_pass(command_buffer, texture_list, int(self%write_textures, uint32), buffer_list, &
                                  int(self%write_buffers, uint32))
        if (.not. c_associated(pass)) then
            print '(2a)', "SDL_BeginGPUComputePass: ", sdl_get_error()
            return
        end if
        call sdl_bind_gpu_compute_pipeline(pass, self%pipeline)
        if (self%samplers > 0) then
            do i = 1, self%samplers
                with_sampler(i)%texture = bound%sampled(i)
                with_sampler(i)%sampler = bound%samplers(i)
            end do
            call bind_compute_samplers(pass, 0_uint32, with_sampler, int(self%samplers, uint32))
        end if
        if (self%read_textures > 0) call bind_compute_storage_textures(pass, 0_uint32, bound%read_textures, &
                                                                       int(self%read_textures, uint32))
        if (self%read_buffers > 0) call bind_compute_storage_buffers(pass, 0_uint32, bound%read_buffers, &
                                                                     int(self%read_buffers, uint32))
        if (present(uniform_data) .and. present(uniform_bytes)) then
            call sdl_push_gpu_compute_uniform_data(command_buffer, 0_uint32, uniform_data, int(uniform_bytes, uint32))
        end if
        call sdl_dispatch_gpu_compute(pass, int(groups(1), uint32), int(groups(2), uint32), int(groups(3), uint32))
        call sdl_end_gpu_compute_pass(pass)
    end subroutine run

    ! Ein Buffer für Compute-Shader mit Platz für count Gleitkommazahlen. drawable: Auch Vertex- und Fragment-Shader
    ! dürfen ihn lesen (als Speicher-Buffer).
    function storage_buffer(device, count, drawable) result(buffer)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: count
        logical, intent(in), optional :: drawable
        type(c_ptr) :: buffer

        type(sdl_gpu_buffer_create_info) :: info

        info%usage = ior(SDL_GPU_BUFFERUSAGE_COMPUTE_STORAGE_READ, SDL_GPU_BUFFERUSAGE_COMPUTE_STORAGE_WRITE)
        if (present(drawable)) then
            if (drawable) info%usage = ior(info%usage, SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ)
        end if
        info%size = int(4 * count, uint32)
        buffer = sdl_create_gpu_buffer(device, info)
        if (.not. c_associated(buffer)) print '(2a)', "SDL_CreateGPUBuffer (Compute): ", sdl_get_error()
    end function storage_buffer

    ! Eine Textur mit drei Dimensionen aus vier Gleitkommazahlen je Stelle (volle Genauigkeit), in die ein
    ! Compute-Shader schreiben kann und die sich mit Sampler lesen lässt, von Compute- wie von Fragment-Shadern.
    ! Optional: format (Vorgabe R32G32B32A32_FLOAT), levels (Mip-Stufen, Vorgabe 1) und flat (eine 2D-Textur der
    ! Größe extent(1) × extent(2); extent(3) zählt dann nicht).
    function storage_texture(device, extent, format, levels, flat) result(texture)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: extent(3)
        integer(c_int), intent(in), optional :: format
        integer, intent(in), optional :: levels
        logical, intent(in), optional :: flat
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_3D
        info%format = SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT
        if (present(format)) info%format = format
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, ior(SDL_GPU_TEXTUREUSAGE_COMPUTE_STORAGE_WRITE, &
                                                           SDL_GPU_TEXTUREUSAGE_COMPUTE_STORAGE_READ))
        info%width = int(extent(1), uint32)
        info%height = int(extent(2), uint32)
        info%layer_count_or_depth = int(extent(3), uint32)
        info%num_levels = 1
        if (present(levels)) info%num_levels = int(max(levels, 1), uint32)
        if (present(flat)) then
            if (flat) then
                info%type = SDL_GPU_TEXTURETYPE_2D
                info%layer_count_or_depth = 1
            end if
        end if
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) print '(2a)', "SDL_CreateGPUTexture (Compute): ", sdl_get_error()
    end function storage_texture

    ! Eine Textur nur zum Lesen mit Sampler (etwa eine Nachschlagetabelle), 3D oder mit flat 2D, in beliebigem
    ! Format; Inhalt mit upload_texture_bytes.
    function sampled_texture(device, extent, format, flat) result(texture)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: extent(3)
        integer(c_int), intent(in) :: format
        logical, intent(in), optional :: flat
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_3D
        info%format = format
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(extent(1), uint32)
        info%height = int(extent(2), uint32)
        info%layer_count_or_depth = int(extent(3), uint32)
        info%num_levels = 1
        if (present(flat)) then
            if (flat) then
                info%type = SDL_GPU_TEXTURETYPE_2D
                info%layer_count_or_depth = 1
            end if
        end if
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) print '(2a)', "SDL_CreateGPUTexture (Compute, nur lesen): ", sdl_get_error()
    end function sampled_texture

    ! Schickt Zahlen in einen Buffer (von seinem Anfang an). Optional im vorhandenen Befehlsbuffer;
    ! dann Cycling, damit ältere Bilder/Ansichten ihren bisherigen Speicher behalten.
    subroutine upload_floats(device, buffer, values, command_buffer)
        type(c_ptr), intent(in) :: device, buffer
        real(c_float), contiguous, intent(in) :: values(:)
        type(c_ptr), intent(in), optional :: command_buffer

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        real(c_float), pointer :: mapped(:)
        logical(c_bool) :: done

        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(4 * size(values), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        call c_f_pointer(address, mapped, [size(values)])
        mapped = values
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        source%transfer_buffer = transfer
        destination%buffer = buffer
        destination%size = transfer_info%size
        if (present(command_buffer)) then
            commands = command_buffer
        else
            commands = sdl_acquire_gpu_command_buffer(device)
        end if
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, logical(present(command_buffer),c_bool))
        call sdl_end_gpu_copy_pass(copy_pass)
        if (.not. present(command_buffer)) done = sdl_submit_gpu_command_buffer(commands)
        call sdl_release_gpu_transfer_buffer(device, transfer)
    end subroutine upload_floats

    ! Holt Zahlen aus einem Buffer zurück (von seinem Anfang an). Wartet, bis die Karte alles Ausstehende erledigt
    ! hat: für Prüfungen und einmalige Ergebnisse, nicht für jedes Bild.
    subroutine download_floats(device, buffer, values)
        type(c_ptr), intent(in) :: device, buffer
        real(c_float), contiguous, intent(out) :: values(:)

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_transfer_buffer_location) :: destination
        type(sdl_gpu_buffer_region) :: source
        type(c_ptr) :: transfer, address, commands, copy_pass
        real(c_float), pointer :: mapped(:)
        logical(c_bool) :: done

        values = 0.0_c_float
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(4 * size(values), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        destination%transfer_buffer = transfer
        source%buffer = buffer
        source%size = transfer_info%size
        commands = sdl_acquire_gpu_command_buffer(device)
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        call sdl_download_from_gpu_buffer(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
        done = sdl_submit_gpu_command_buffer(commands)
        done = sdl_wait_for_gpu_idle(device)
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        call c_f_pointer(address, mapped, [size(values)])
        values = mapped
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        call sdl_release_gpu_transfer_buffer(device, transfer)
    end subroutine download_floats

    ! Schickt Zahlen in eine Textur aus storage_texture: values(:, i, j, k) sind die vier Zahlen der Stelle.
    subroutine upload_volume(device, texture, values, ok)
        type(c_ptr), intent(in) :: device, texture
        real(c_float), contiguous, intent(in) :: values(:, :, :, :)
        logical, optional, intent(out) :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        real(c_float), pointer :: mapped(:, :, :, :)
        logical(c_bool) :: done

        ! Optionaler Erfolgswert für atomare Ressourcenanlage.
        if (present(ok)) ok = .false.
        if (.not. c_associated(device) .or. .not. c_associated(texture)) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(4 * size(values), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        if (.not. c_associated(address)) then
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        call c_f_pointer(address, mapped, shape(values))
        mapped = values
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        source%transfer_buffer = transfer
        source%pixels_per_row = int(size(values, 2), uint32)
        source%rows_per_layer = int(size(values, 3), uint32)
        destination%texture = texture
        destination%w = int(size(values, 2), uint32)
        destination%h = int(size(values, 3), uint32)
        destination%d = int(size(values, 4), uint32)
        commands = sdl_acquire_gpu_command_buffer(device)
        if (.not. c_associated(commands)) then
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        if (.not. c_associated(copy_pass)) then
            done = sdl_cancel_gpu_command_buffer(commands)
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        done = sdl_submit_gpu_command_buffer(commands)
        call sdl_release_gpu_transfer_buffer(device, transfer)
        if (present(ok)) ok = done
    end subroutine upload_volume

    ! Holt eine Textur aus storage_texture zurück; wartet wie download_floats auf die Karte.
    subroutine download_volume(device, texture, values)
        type(c_ptr), intent(in) :: device, texture
        real(c_float), contiguous, intent(out) :: values(:, :, :, :)

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: destination
        type(sdl_gpu_texture_region) :: source
        type(c_ptr) :: transfer, address, commands, copy_pass
        real(c_float), pointer :: mapped(:, :, :, :)
        logical(c_bool) :: done

        values = 0.0_c_float
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(4 * size(values), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        destination%transfer_buffer = transfer
        destination%pixels_per_row = int(size(values, 2), uint32)
        destination%rows_per_layer = int(size(values, 3), uint32)
        source%texture = texture
        source%w = int(size(values, 2), uint32)
        source%h = int(size(values, 3), uint32)
        source%d = int(size(values, 4), uint32)
        commands = sdl_acquire_gpu_command_buffer(device)
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        call sdl_download_from_gpu_texture(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
        done = sdl_submit_gpu_command_buffer(commands)
        done = sdl_wait_for_gpu_idle(device)
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        call c_f_pointer(address, mapped, shape(values))
        values = mapped
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        call sdl_release_gpu_transfer_buffer(device, transfer)
    end subroutine download_volume

    ! Wie download_volume, für eine Textur im Format R16G16B16A16_FLOAT: Die Karte gibt die Texel roh als vier
    ! Halbwörter aus, hier werden daraus vier Zahlen. Wartet ebenfalls auf die Karte.
    subroutine download_half_volume(device, texture, values)
        type(c_ptr), intent(in) :: device, texture
        real(c_float), contiguous, intent(out) :: values(:, :, :, :)

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: destination
        type(sdl_gpu_texture_region) :: source
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int16_t), pointer :: halves(:, :, :, :)
        logical(c_bool) :: done

        values = 0.0_c_float
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        ! Acht Bytes je Texel (vier Halbwörter).
        transfer_info%size = int(2 * size(values), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        destination%transfer_buffer = transfer
        destination%pixels_per_row = int(size(values, 2), uint32)
        destination%rows_per_layer = int(size(values, 3), uint32)
        source%texture = texture
        source%w = int(size(values, 2), uint32)
        source%h = int(size(values, 3), uint32)
        source%d = int(size(values, 4), uint32)
        commands = sdl_acquire_gpu_command_buffer(device)
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        call sdl_download_from_gpu_texture(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
        done = sdl_submit_gpu_command_buffer(commands)
        done = sdl_wait_for_gpu_idle(device)
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        call c_f_pointer(address, halves, shape(values))
        values = half_float(halves)
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        call sdl_release_gpu_transfer_buffer(device, transfer)
    end subroutine download_half_volume

    ! Kopiert einen Quader von einer Textur in eine andere (drei Dimensionen, Versatz je Achse), als eine Abgabe.
    ! cycle falsch lässt den übrigen Inhalt der Zieltextur stehen. Für den Umzug des Lichtfensters: Licht,
    ! Gezeigtes und Voxel rücken auf der Karte, statt zurückgelesen und neu angelegt zu werden.
    function copy_texture_region(device, from, to, from_at, to_at, extent, cycle, commands_in) result(ok)
        type(c_ptr), intent(in) :: device, from, to
        integer, intent(in) :: from_at(3), to_at(3), extent(3)
        logical, intent(in), optional :: cycle
        ! Mit einem vorhandenen Befehlsbuffer werden mehrere Kopien in einer Abgabe gesammelt (der Aufrufer reicht
        ! ihn ein); ohne ihn holt und gibt die Kopie selbst einen aus.
        type(c_ptr), intent(in), optional :: commands_in
        logical :: ok, own

        type(sdl_gpu_texture_location) :: source, destination
        type(c_ptr) :: commands, copy_pass
        logical(c_bool) :: use_cycle, done

        ok = .false.
        if (.not. c_associated(from) .or. .not. c_associated(to)) return
        if (any(extent <= 0)) then
            ok = .true.
            return
        end if
        own = .not. present(commands_in)
        if (own) then
            commands = sdl_acquire_gpu_command_buffer(device)
        else
            commands = commands_in
        end if
        if (.not. c_associated(commands)) return
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        if (.not. c_associated(copy_pass)) then
            ! Einen geliehenen Befehlsbuffer verwirft der Aufrufer (er hat ihn geholt); nur den eigenen hier.
            if (own) done = sdl_cancel_gpu_command_buffer(commands)
            return
        end if
        source%texture = from
        source%mip_level = 0_uint32
        source%layer = 0_uint32
        source%x = int(from_at(1) - 1, uint32)
        source%y = int(from_at(2) - 1, uint32)
        source%z = int(from_at(3) - 1, uint32)
        destination%texture = to
        destination%mip_level = 0_uint32
        destination%layer = 0_uint32
        destination%x = int(to_at(1) - 1, uint32)
        destination%y = int(to_at(2) - 1, uint32)
        destination%z = int(to_at(3) - 1, uint32)
        use_cycle = .false._c_bool
        if (present(cycle)) use_cycle = logical(cycle, c_bool)
        call sdl_copy_gpu_texture_to_texture(copy_pass, source, destination, int(extent(1), uint32), &
                                             int(extent(2), uint32), int(extent(3), uint32), use_cycle)
        call sdl_end_gpu_copy_pass(copy_pass)
        if (own) then
            ok = sdl_submit_gpu_command_buffer(commands)
        else
            ok = .true.
        end if
    end function copy_texture_region

    ! Schickt rohe Bytes in eine Textur (eine Stufe mip, Vorgabe 0; ganze Ausdehnung extent, Breite × Höhe × Tiefe
    ! Texel). Für Formate, die keine Gleitkommazahlen sind (etwa R16_UNORM bei einer Nachschlagetabelle): Die Bytes
    ! stehen so, wie die Karte sie erwartet. ok sagt, ob es geklappt hat.
    subroutine upload_texture_bytes(device, texture, bytes, extent, ok, mip)
        type(c_ptr), intent(in) :: device, texture
        integer(c_int8_t), contiguous, intent(in) :: bytes(:)
        integer, intent(in) :: extent(3)
        logical, intent(out) :: ok
        integer, intent(in), optional :: mip

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        logical(c_bool) :: done

        ok = .false.
        if (.not. c_associated(device) .or. .not. c_associated(texture)) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(size(bytes), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        if (.not. c_associated(address)) then
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        call c_f_pointer(address, mapped, [size(bytes)])
        mapped = bytes
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        source%transfer_buffer = transfer
        source%pixels_per_row = int(extent(1), uint32)
        source%rows_per_layer = int(extent(2), uint32)
        destination%texture = texture
        if (present(mip)) destination%mip_level = int(mip, uint32)
        destination%w = int(extent(1), uint32)
        destination%h = int(extent(2), uint32)
        destination%d = int(extent(3), uint32)
        commands = sdl_acquire_gpu_command_buffer(device)
        if (.not. c_associated(commands)) then
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        done = sdl_submit_gpu_command_buffer(commands)
        call sdl_release_gpu_transfer_buffer(device, transfer)
        ok = done
    end subroutine upload_texture_bytes

    ! Holt rohe Bytes einer Stufe mip (Vorgabe 0) einer Textur zurück; wartet auf die Karte (für Prüfungen). ok sagt,
    ! ob Abgabe, Warten und Lesen gelangen; sonst bleiben die Bytes 0 (der Puffer wird nach einem Fehler nicht gelesen).
    subroutine download_texture_bytes(device, texture, bytes, extent, ok, mip)
        type(c_ptr), intent(in) :: device, texture
        integer(c_int8_t), contiguous, intent(out) :: bytes(:)
        integer, intent(in) :: extent(3)
        logical, intent(out) :: ok
        integer, intent(in), optional :: mip

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: destination
        type(sdl_gpu_texture_region) :: source
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int8_t), pointer :: mapped(:)
        logical(c_bool) :: submitted, idle

        ok = .false.
        bytes = 0_c_int8_t
        if (.not. c_associated(device) .or. .not. c_associated(texture)) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(size(bytes), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        destination%transfer_buffer = transfer
        destination%pixels_per_row = int(extent(1), uint32)
        destination%rows_per_layer = int(extent(2), uint32)
        source%texture = texture
        if (present(mip)) source%mip_level = int(mip, uint32)
        source%w = int(extent(1), uint32)
        source%h = int(extent(2), uint32)
        source%d = int(extent(3), uint32)
        commands = sdl_acquire_gpu_command_buffer(device)
        if (.not. c_associated(commands)) then
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        copy_pass = sdl_begin_gpu_copy_pass(commands)
        if (.not. c_associated(copy_pass)) then
            print '(2a)', "download_texture_bytes: SDL_BeginGPUCopyPass: ", sdl_get_error()
            submitted = sdl_cancel_gpu_command_buffer(commands)
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        call sdl_download_from_gpu_texture(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
        submitted = sdl_submit_gpu_command_buffer(commands)
        if (.not. submitted) print '(2a)', "download_texture_bytes: SDL_SubmitGPUCommandBuffer: ", sdl_get_error()
        idle = .false.
        if (submitted) then
            idle = sdl_wait_for_gpu_idle(device)
            if (.not. idle) print '(2a)', "download_texture_bytes: SDL_WaitForGPUIdle: ", sdl_get_error()
        end if
        if (submitted .and. idle) then
            address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
            if (c_associated(address)) then
                call c_f_pointer(address, mapped, [size(bytes)])
                bytes = mapped
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                ok = .true.
            end if
        end if
        call sdl_release_gpu_transfer_buffer(device, transfer)
    end subroutine download_texture_bytes

    ! Binary16 nach real: Vorzeichen, fünf Exponentenbits, zehn Mantissenbits; Subnormale sind Vielfache von 2^-24.
    ! Unendlich und NaN werden zur größten endlichen Zahl.
    elemental function half_float(word) result(value)
        integer(c_int16_t), intent(in) :: word
        real(c_float) :: value

        integer :: bits, exponent, mantissa, sign

        bits = iand(int(word, c_int32_t), 65535_c_int32_t)
        sign = ibits(bits, 15, 1)
        exponent = ibits(bits, 10, 5)
        mantissa = ibits(bits, 0, 10)
        if (exponent == 0) then
            value = real(mantissa, c_float) * 2.0_c_float**(-24)
        else if (exponent == 31) then
            value = 65504.0_c_float
        else
            value = (1.0_c_float + real(mantissa, c_float) / 1024.0_c_float) * 2.0_c_float**(exponent - 15)
        end if
        if (sign == 1) value = -value
    end function half_float

end module compute
