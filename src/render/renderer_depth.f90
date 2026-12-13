! Die Tiefe des zuletzt gezeichneten Bilds als kleines Raster im Hauptspeicher: für das Orakel der
! Verdeckungsprüfung. Teil des Renderers, nur der Übersicht wegen in einer eigenen Datei.
! Im gewöhnlichen Lauf ruft das niemand, und nichts davon wird angelegt.
submodule (renderer) renderer_depth
    implicit none

contains

    ! Verkleinert die Tiefe der Szene (wie sie nach dem letzten draw steht) auf columns x rows Felder, je Feld die
    ! fernste Tiefe seiner Bildpunkte, und holt sie in depth (Spalte, Zeile; Zeile 1 ist oben). step nennt die
    ! Unsicherheit der Zahlen: zwei Schritte des Tiefenformats. Wartet auf die Karte; nur für Messungen.
    module function fetch_depth(self, window, depth, step) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window
        real(c_float), intent(out) :: depth(:, :)
        real(c_float), intent(out) :: step
        logical :: ok

        type(sdl_gpu_texture_create_info) :: texture_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_color_target_info) :: target
        type(sdl_gpu_texture_sampler_binding) :: bindings(1)
        type(sdl_gpu_texture_region) :: source
        type(sdl_gpu_texture_transfer_info) :: destination
        type(c_ptr) :: device, small, transfer_buffer, command_buffer, pass, copy_pass, mapped_address
        real(c_float), pointer :: downloaded(:, :)
        integer :: columns, rows

        ok = .false.
        depth = 1.0_c_float
        columns = size(depth, 1)
        rows = size(depth, 2)
        select case (self%depth_format)
        case (SDL_GPU_TEXTUREFORMAT_D16_UNORM)
            step = 2.0_c_float / 65535.0_c_float
        case default
            ! 24 Bit fest und 32 Bit Gleitkomma lösen kurz vor 1 gleich fein auf.
            step = 2.0_c_float / 16777215.0_c_float
        end select
        device = window%gpu_device()
        if (.not. c_associated(self%depth_texture)) then
            print '(a)', "Tiefe holen: Es ist noch kein Bild gezeichnet."
            return
        end if
        if (.not. c_associated(self%depth_far_pipeline)) then
            self%depth_far_pipeline = create_screen_pipeline(device, "build/shaders/depth_far.frag.spv", &
                                                             SDL_GPU_TEXTUREFORMAT_R32_FLOAT, self%depth_format, samplers=1, &
                                                             with_depth=.false., uniform_buffers=0)
        end if

        texture_info%type = SDL_GPU_TEXTURETYPE_2D
        texture_info%format = SDL_GPU_TEXTUREFORMAT_R32_FLOAT
        texture_info%usage = SDL_GPU_TEXTUREUSAGE_COLOR_TARGET
        texture_info%width = int(columns, uint32)
        texture_info%height = int(rows, uint32)
        texture_info%layer_count_or_depth = 1
        texture_info%num_levels = 1
        small = sdl_create_gpu_texture(device, texture_info)
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(FLOAT_BYTES * columns * rows, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)

        if (c_associated(self%depth_far_pipeline) .and. c_associated(small) .and. c_associated(transfer_buffer)) then
            command_buffer = sdl_acquire_gpu_command_buffer(device)
            target%texture = small
            target%load_op = SDL_GPU_LOADOP_DONT_CARE
            target%store_op = SDL_GPU_STOREOP_STORE
            bindings(1)%texture = self%depth_texture
            bindings(1)%sampler = self%exact_sampler
            pass = begin_render_pass(command_buffer, target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(pass, self%depth_far_pipeline)
            call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
            call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(pass)

            source%texture = small
            source%w = int(columns, uint32)
            source%h = int(rows, uint32)
            source%d = 1
            destination%transfer_buffer = transfer_buffer
            destination%pixels_per_row = int(columns, uint32)
            destination%rows_per_layer = int(rows, uint32)
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            call sdl_download_from_gpu_texture(copy_pass, source, destination)
            call sdl_end_gpu_copy_pass(copy_pass)
            ok = sdl_submit_gpu_command_buffer(command_buffer)
            ! Die Daten liegen erst im Transfer-Buffer, wenn die GPU den Befehl abgearbeitet hat.
            if (ok) ok = sdl_wait_for_gpu_idle(device)
        end if

        mapped_address = c_null_ptr
        if (ok) mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        ok = c_associated(mapped_address)
        if (ok) then
            call c_f_pointer(mapped_address, downloaded, [columns, rows])
            depth = downloaded
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)
        end if
        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
        if (c_associated(small)) call sdl_release_gpu_texture(device, small)
        if (.not. ok) print '(2a)', "Tiefe holen: ", sdl_get_error()
    end function fetch_depth

end submodule renderer_depth
