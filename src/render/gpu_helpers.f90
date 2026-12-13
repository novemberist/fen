! Ergänzungen zum SDL3-GPU-Binding: Schnittstellen, die das Binding nicht passend deklariert, und das Laden von Shadern.
module gpu_helpers
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_char, c_f_pointer, c_int, c_int8_t, c_loc, &
                                           c_null_char, c_null_ptr, c_ptr, c_size_t, c_int16_t, c_int32_t
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_PIPELINES, LOAD_TIME_UPLOAD
    use :: spirv_patch, only: set_spec_constants, set_affine_uv
    implicit none
    private

    public :: key_from_scancode, sdl_scancode_from_key, key_name_pointer, sdl_set_text_input_area
    public :: begin_render_pass, begin_depth_pass, bind_vertex_buffers, bind_vertex_storage_buffers
    public :: bind_fragment_storage_buffers, bind_fragment_storage_textures, begin_compute_pass, bind_compute_storage_buffers
    public :: bind_compute_storage_textures, bind_compute_samplers
    public :: bind_fragment_samplers, load_shader, create_buffer_from, set_environment, unset_environment
    public :: wait_gpu_fences

    interface
        ! SDL_keyboard fehlt im Binding mit Funktionen; Typen nach den installierten SDL3-Headern.
        function key_from_scancode(scancode, modifiers, key_event) bind(C, name="SDL_GetKeyFromScancode") result(key)
            import :: c_int, c_int16_t, c_int32_t, c_bool
            implicit none
            integer(c_int), value, intent(in) :: scancode
            integer(c_int16_t), value, intent(in) :: modifiers
            logical(c_bool), value, intent(in) :: key_event
            integer(c_int32_t) :: key
        end function key_from_scancode

        ! Umkehrung zu SDL_GetKeyFromScancode: der Tastaturplatz (Scancode) des Zeichens (SDL-Keycode) nach der
        ! aktuellen Belegung. SDL3 erwartet als zweites Argument einen Zeiger auf die Umschaftermaske (darf NULL
        ! sein); ohne ihn läse die C-Funktion einen erfundenen Zeiger (SIGSEGV im Release).
        function sdl_scancode_from_key(key, modstate) bind(C, name="SDL_GetScancodeFromKey") result(scancode)
            import :: c_int32_t, c_ptr
            implicit none
            integer(c_int32_t), value, intent(in) :: key
            type(c_ptr), value, intent(in) :: modstate
            integer(c_int32_t) :: scancode
        end function sdl_scancode_from_key

        function key_name_pointer(key) bind(C, name="SDL_GetKeyName") result(address)
            import :: c_int32_t, c_ptr
            implicit none
            integer(c_int32_t), value, intent(in) :: key
            type(c_ptr) :: address
        end function key_name_pointer

        ! SDL_SetTextInputArea fehlt im Binding: Das Rechteck der Schreibmarke im
        ! Fenster, damit das Fenstersystem die Kandidatenliste des IME dorthin setzt. rect ist eine SDL_Rect oder
        ! NULL; cursor ist der Abstand der Schreibmarke von rect%x.
        function sdl_set_text_input_area(window, rect, cursor) bind(C, name="SDL_SetTextInputArea") result(ok)
            import :: c_ptr, c_int, c_bool
            implicit none
            type(c_ptr), value, intent(in) :: window
            type(c_ptr), value, intent(in) :: rect
            integer(c_int), value, intent(in) :: cursor
            logical(c_bool) :: ok
        end function sdl_set_text_input_area

        ! Im Binding fehlt die Liste der Zäune; SDL erwartet vier Argumente.
        function wait_gpu_fences(device, wait_all, fences, num_fences) &
                bind(C, name="SDL_WaitForGPUFences") result(done)
            import :: c_ptr, c_bool, uint32
            implicit none
            type(c_ptr), value, intent(in) :: device
            logical(c_bool), value, intent(in) :: wait_all
            type(c_ptr), intent(in) :: fences(*)
            integer(uint32), value, intent(in) :: num_fences
            logical(c_bool) :: done
        end function wait_gpu_fences

        ! SDL_setenv_unsafe fehlt im Binding: setzt eine Umgebungsvariable des eigenen
        ! Prozesses, hier für Einstellungen der Vulkan-Prüfschicht, die sie beim Anlegen der Instanz liest.
        function set_environment(name, value, overwrite) bind(C, name="SDL_setenv_unsafe") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: name(*), value(*)
            integer(c_int), value, intent(in) :: overwrite
            integer(c_int) :: status
        end function set_environment

        function unset_environment(name) bind(C, name="SDL_unsetenv_unsafe") result(status)
            import :: c_char, c_int
            implicit none
            character(kind=c_char), intent(in) :: name(*)
            integer(c_int) :: status
        end function unset_environment

        ! Das Binding deklariert depth_stencil_target_info als Struct per Referenz und lässt damit kein NULL zu.
        function begin_render_pass(command_buffer, color_target_infos, num_color_targets, depth_stencil_target_info) &
                bind(C, name="SDL_BeginGPURenderPass") result(render_pass)
            import :: c_ptr, sdl_gpu_color_target_info, uint32
            implicit none
            type(c_ptr), value, intent(in) :: command_buffer
            type(sdl_gpu_color_target_info), intent(in) :: color_target_infos
            integer(uint32), value, intent(in) :: num_color_targets
            type(c_ptr), value, intent(in) :: depth_stencil_target_info
            type(c_ptr) :: render_pass
        end function begin_render_pass

        ! Render-Pass ohne Farbziel, nur mit Tiefe: Auch das Farbziel ist im Binding ein Struct per Referenz und
        ! lässt kein NULL zu. color_target_infos ist hier c_null_ptr, num_color_targets 0.
        function begin_depth_pass(command_buffer, color_target_infos, num_color_targets, depth_stencil_target_info) &
                bind(C, name="SDL_BeginGPURenderPass") result(render_pass)
            import :: c_ptr, sdl_gpu_depth_stencil_target_info, uint32
            implicit none
            type(c_ptr), value, intent(in) :: command_buffer
            type(c_ptr), value, intent(in) :: color_target_infos
            integer(uint32), value, intent(in) :: num_color_targets
            type(sdl_gpu_depth_stencil_target_info), intent(in) :: depth_stencil_target_info
            type(c_ptr) :: render_pass
        end function begin_depth_pass

        ! Wie bei den Vertex-Buffern: Das Binding deklariert ein einzelnes Struct, die C-Funktion erwartet ein Array.
        subroutine bind_fragment_samplers(render_pass, first_slot, texture_sampler_bindings, num_bindings) &
                bind(C, name="SDL_BindGPUFragmentSamplers")
            import :: c_ptr, sdl_gpu_texture_sampler_binding, uint32
            implicit none
            type(c_ptr), value, intent(in) :: render_pass
            integer(uint32), value, intent(in) :: first_slot
            type(sdl_gpu_texture_sampler_binding), intent(in) :: texture_sampler_bindings(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_fragment_samplers

        ! Das Binding deklariert bindings als einzelnes Struct; hier ist es das Array, das die C-Funktion erwartet.
        subroutine bind_vertex_buffers(render_pass, first_slot, bindings, num_bindings) bind(C, name="SDL_BindGPUVertexBuffers")
            import :: c_ptr, sdl_gpu_buffer_binding, uint32
            implicit none
            type(c_ptr), value, intent(in) :: render_pass
            integer(uint32), value, intent(in) :: first_slot
            type(sdl_gpu_buffer_binding), intent(in) :: bindings(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_vertex_buffers

        ! Im Binding fehlt bei dieser Funktion das Argument mit den Buffern ganz.
        subroutine bind_vertex_storage_buffers(render_pass, first_slot, storage_buffers, num_bindings) &
                bind(C, name="SDL_BindGPUVertexStorageBuffers")
            import :: c_ptr, uint32
            implicit none
            type(c_ptr), value, intent(in) :: render_pass
            integer(uint32), value, intent(in) :: first_slot
            type(c_ptr), intent(in) :: storage_buffers(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_vertex_storage_buffers

        ! SDL_BeginGPUComputePass: Das Binding nimmt beide Listen als einzelnes Struct und lässt kein NULL zu; ein
        ! Durchgang nur mit Buffern (ohne Texturen zum Schreiben) wäre damit nicht auszudrücken. Hier sind beide
        ! Listen Adressen: c_loc eines Arrays von Bindungen oder c_null_ptr.
        function begin_compute_pass(command_buffer, storage_texture_bindings, num_storage_texture_bindings, &
                                    storage_buffer_bindings, num_storage_buffer_bindings) &
                bind(C, name="SDL_BeginGPUComputePass") result(compute_pass)
            import :: c_ptr, uint32
            implicit none
            type(c_ptr), value, intent(in) :: command_buffer
            type(c_ptr), value, intent(in) :: storage_texture_bindings
            integer(uint32), value, intent(in) :: num_storage_texture_bindings
            type(c_ptr), value, intent(in) :: storage_buffer_bindings
            integer(uint32), value, intent(in) :: num_storage_buffer_bindings
            type(c_ptr) :: compute_pass
        end function begin_compute_pass

        ! Buffer und Texturen, die ein Compute-Shader nur liest: Im Binding fehlt jeweils das Argument mit der Liste.
        subroutine bind_compute_storage_buffers(compute_pass, first_slot, storage_buffers, num_bindings) &
                bind(C, name="SDL_BindGPUComputeStorageBuffers")
            import :: c_ptr, uint32
            implicit none
            type(c_ptr), value, intent(in) :: compute_pass
            integer(uint32), value, intent(in) :: first_slot
            type(c_ptr), intent(in) :: storage_buffers(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_compute_storage_buffers

        subroutine bind_compute_storage_textures(compute_pass, first_slot, storage_textures, num_bindings) &
                bind(C, name="SDL_BindGPUComputeStorageTextures")
            import :: c_ptr, uint32
            implicit none
            type(c_ptr), value, intent(in) :: compute_pass
            integer(uint32), value, intent(in) :: first_slot
            type(c_ptr), intent(in) :: storage_textures(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_compute_storage_textures

        ! Texturen mit Sampler für einen Compute-Shader: im Binding ein einzelnes Struct statt einer Liste.
        subroutine bind_compute_samplers(compute_pass, first_slot, texture_sampler_bindings, num_bindings) &
                bind(C, name="SDL_BindGPUComputeSamplers")
            import :: c_ptr, sdl_gpu_texture_sampler_binding, uint32
            implicit none
            type(c_ptr), value, intent(in) :: compute_pass
            integer(uint32), value, intent(in) :: first_slot
            type(sdl_gpu_texture_sampler_binding), intent(in) :: texture_sampler_bindings(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_compute_samplers

        ! Wie bind_vertex_storage_buffers, für den Fragment-Shader.
        subroutine bind_fragment_storage_buffers(render_pass, first_slot, storage_buffers, num_bindings) &
                bind(C, name="SDL_BindGPUFragmentStorageBuffers")
            import :: c_ptr, uint32
            implicit none
            type(c_ptr), value, intent(in) :: render_pass
            integer(uint32), value, intent(in) :: first_slot
            type(c_ptr), intent(in) :: storage_buffers(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_fragment_storage_buffers

        ! Texturen, die ein Fragment-Shader als Speicherbild liest: Im Binding fehlt das Argument mit der Liste. Für
        ! den Abschluss der Abtastungen (msaa_settle.frag).
        subroutine bind_fragment_storage_textures(render_pass, first_slot, storage_textures, num_bindings) &
                bind(C, name="SDL_BindGPUFragmentStorageTextures")
            import :: c_ptr, uint32
            implicit none
            type(c_ptr), value, intent(in) :: render_pass
            integer(uint32), value, intent(in) :: first_slot
            type(c_ptr), intent(in) :: storage_textures(*)
            integer(uint32), value, intent(in) :: num_bindings
        end subroutine bind_fragment_storage_textures
    end interface

contains

    ! Lädt einen SPIR-V-Shader aus einer Datei; liefert bei Fehlern c_null_ptr und gibt die Ursache aus.
    ! num_storage_buffers ist die Zahl der Speicher-Buffer, die der Shader liest (ohne Angabe 0).
    ! specialization: Werte der Spezialisierungskonstanten mit SpecId 0, 1, …, als Vorgaben in die SPIR-V geschrieben
    ! (spirv_patch; SDL3 GPU reicht keine Spezialisierung durch). Ohne Angabe geht die Datei unverändert an SDL.
    function load_shader(device, path, stage, num_uniform_buffers, num_samplers, num_storage_buffers, &
                         specialization, num_storage_textures, affine_uv, strict) result(shader)
        type(c_ptr), intent(in) :: device
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: stage
        integer, intent(in) :: num_uniform_buffers, num_samplers
        integer, intent(in), optional :: num_storage_buffers
        logical, intent(in), optional :: strict
        integer(c_int32_t), intent(in), optional :: specialization(0:)
        logical, intent(in), optional :: affine_uv
        ! Zahl der Texturen, die der Shader als Speicherbild liest (ohne Angabe 0).
        integer, intent(in), optional :: num_storage_textures
        type(c_ptr) :: shader

        character(len=5, kind=c_char), target :: entrypoint
        integer(c_int8_t), allocatable, target :: code(:)
        integer(c_int32_t), allocatable :: words(:)
        character(len=:), allocatable :: error
        type(sdl_gpu_shader_create_info) :: info
        integer :: unit, status, file_size
        logical :: patched, change_uv

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        shader = c_null_ptr
        entrypoint = "main" // c_null_char

        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) then
            print '(2a)', "Shader nicht gefunden (erst ./build.sh ausführen, dann aus dem Projektverzeichnis starten): ", path
            return
        end if
        inquire (unit=unit, size=file_size)
        allocate (code(file_size))
        read (unit, iostat=status) code
        close (unit)
        if (status /= 0) then
            print '(2a)', "Shader nicht lesbar: ", path
            return
        end if
        change_uv = .false.
        if (present(affine_uv)) change_uv = affine_uv
        if (present(specialization) .or. change_uv) then
            if (mod(file_size, 4) /= 0) then
                print '(2a)', "Shader ist keine SPIR-V: ", path
                return
            end if
            words = transfer(code, 0_c_int32_t, file_size / 4)
            if (present(specialization)) then
                call set_spec_constants(words, specialization, patched, error, strict)
                if (.not. patched) then
                    print '(4a)', "Shader nicht spezialisierbar (", path, "): ", error
                    return
                end if
            end if
            if (change_uv) then
                call set_affine_uv(words, patched)
                if (.not. patched) then
                    print '(2a)', "UV-Eingänge für affine Interpolation fehlen: ", path
                    return
                end if
                file_size = 4*size(words)
            end if
            code = transfer(words, code, file_size)
        end if

        info%code_size = int(file_size, c_size_t)
        info%code = c_loc(code)
        info%entrypoint = c_loc(entrypoint)
        info%format = SDL_GPU_SHADERFORMAT_SPIRV
        info%stage = stage
        info%num_uniform_buffers = int(num_uniform_buffers, uint32)
        info%num_samplers = int(num_samplers, uint32)
        if (present(num_storage_buffers)) info%num_storage_buffers = int(num_storage_buffers, uint32)
        if (present(num_storage_textures)) info%num_storage_textures = int(num_storage_textures, uint32)

        shader = sdl_create_gpu_shader(device, info)
        if (.not. c_associated(shader)) print '(4a)', "SDL_CreateGPUShader (", path, "): ", sdl_get_error()
    end function load_shader

    ! Legt einen GPU-Buffer an und füllt ihn mit byte_size Bytes ab der Adresse source.
    ! usage ist SDL_GPU_BUFFERUSAGE_VERTEX oder SDL_GPU_BUFFERUSAGE_INDEX. Liefert bei Fehlern c_null_ptr.
    function create_buffer_from(device, usage, source, byte_size) result(buffer)
        type(c_ptr), intent(in) :: device, source
        integer(sdl_gpu_buffer_usage_flags), intent(in) :: usage
        integer, intent(in) :: byte_size
        type(c_ptr) :: buffer

        type(sdl_gpu_buffer_create_info) :: buffer_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_transfer_buffer_location) :: upload_source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: transfer_buffer, mapped_address, command_buffer, copy_pass, fences(1)
        integer(c_int8_t), pointer :: from(:), to(:)
        logical :: ok

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_UPLOAD)
        buffer_info%usage = usage
        buffer_info%size = int(byte_size, uint32)
        buffer = sdl_create_gpu_buffer(device, buffer_info)

        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(byte_size, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)

        mapped_address = c_null_ptr
        if (c_associated(buffer) .and. c_associated(transfer_buffer)) then
            mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        end if
        ok = c_associated(mapped_address)

        if (ok) then
            call c_f_pointer(source, from, [byte_size])
            call c_f_pointer(mapped_address, to, [byte_size])
            to = from
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)

            upload_source%transfer_buffer = transfer_buffer
            destination%buffer = buffer
            destination%size = int(byte_size, uint32)
            command_buffer = sdl_acquire_gpu_command_buffer(device)
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            call sdl_upload_to_gpu_buffer(copy_pass, upload_source, destination, .false._c_bool)
            call sdl_end_gpu_copy_pass(copy_pass)
            ! Pro Helfer-Upload bleibt nur ein Transfer-/Befehlspuffer offen.
            ! Große Nachladefolgen halten dadurch keine unbenutzten Uploads zurück.
            fences(1) = sdl_submit_gpu_command_buffer_and_acquire_fence(command_buffer)
            ok = c_associated(fences(1))
            if (ok) then
                ok = wait_gpu_fences(device, .true._c_bool, fences, 1_uint32)
                call sdl_release_gpu_fence(device, fences(1))
            end if
        end if

        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
        if (.not. ok) then
            print '(2a)', "GPU-Buffer anlegen: ", sdl_get_error()
            if (c_associated(buffer)) call sdl_release_gpu_buffer(device, buffer)
            buffer = c_null_ptr
        end if
    end function create_buffer_from

end module gpu_helpers
