! Welttext: Buffer-Upload, Pipelines und Zeichnen (ausgelagert aus src/render/renderer.f90).
submodule (renderer) renderer_world_text
    implicit none

contains

    ! Welttext: gibt Buffer und Pipelines frei; der nächste Text legt sie neu an.
    module subroutine release_world_text(self, device)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        integer :: kind, air

        if (c_associated(self%world_glyph_buffer)) call sdl_release_gpu_buffer(device, self%world_glyph_buffer)
        if (c_associated(self%world_glyph_transfer)) call sdl_release_gpu_transfer_buffer(device, self%world_glyph_transfer)
        self%world_glyph_buffer = c_null_ptr
        self%world_glyph_transfer = c_null_ptr
        self%world_glyph_version = -1
        do air = 1, 2
            do kind = 0, 2
                if (c_associated(self%world_text_pipelines(kind, air))) &
                    call sdl_release_gpu_graphics_pipeline(device, self%world_text_pipelines(kind, air))
            end do
        end do
        self%world_text_pipelines = c_null_ptr
        self%world_text_tried = .false.
    end subroutine release_world_text

    ! Welttext: legt beim ersten Text den Speicher-Buffer an und lädt die Zeichen hoch, wenn sich ihr Stand seit dem
    ! letzten Hochladen geändert hat. Vor dem ersten Durchgang des Bildes aufrufen. Falsch, wenn es nichts zu zeichnen
    ! gibt oder der Buffer fehlt.
    module function prepare_world_text(self, command_buffer, scene) result(ready)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(frame_scene), intent(in) :: scene
        logical :: ready

        type(sdl_gpu_buffer_create_info) :: buffer_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: mapped_address, copy_pass
        real(c_float), pointer :: mapped(:)
        integer :: values

        ready = .false.
        if (.not. associated(scene%world_texts) .or. .not. associated(scene%world_glyph_data)) return
        if (size(scene%world_texts) == 0 .or. scene%world_glyph_count <= 0) return
        if (.not. c_associated(self%world_glyph_buffer)) then
            buffer_info%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
            buffer_info%size = int(MAX_WORLD_GLYPHS * WORLD_GLYPH_BYTES, uint32)
            self%world_glyph_buffer = sdl_create_gpu_buffer(self%device, buffer_info)
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            transfer_info%size = buffer_info%size
            self%world_glyph_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
            self%world_glyph_version = -1
            if (.not. c_associated(self%world_glyph_buffer) .or. .not. c_associated(self%world_glyph_transfer)) then
                print '(2a)', "Welttext: Buffer nicht anlegbar: ", sdl_get_error()
                call release_world_text(self, self%device)
                return
            end if
        end if
        if (self%world_glyph_version /= scene%world_glyph_version) then
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%world_glyph_transfer, .true._c_bool)
            if (.not. c_associated(mapped_address)) return
            values = min(scene%world_glyph_count, MAX_WORLD_GLYPHS) * WORLD_GLYPH_FLOATS
            call c_f_pointer(mapped_address, mapped, [values])
            mapped = scene%world_glyph_data(:values)
            call sdl_unmap_gpu_transfer_buffer(self%device, self%world_glyph_transfer)
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            source%transfer_buffer = self%world_glyph_transfer
            destination%buffer = self%world_glyph_buffer
            destination%size = int(values * FLOAT_BYTES, uint32)
            call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
            call sdl_end_gpu_copy_pass(copy_pass)
            self%world_glyph_version = scene%world_glyph_version
        end if
        ready = .true.
    end function prepare_world_text

    ! Welttext: zeichnet die Texte der Szene im laufenden Durchgang mit einer Abtastung (nach den Partikeln), einen
    ! Aufruf je Text in der Folge der Szene (von hinten nach vorn). Die Pipelines entstehen beim ersten Gebrauch.
    module subroutine draw_world_texts(self, command_buffer, render_pass, scene, view_projection, use_air, air_bindings, &
                                       world_buffers, air_parameters, width, height)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: view_projection(4, 4)
        logical, intent(in) :: use_air
        type(sdl_gpu_texture_sampler_binding), intent(in) :: air_bindings(2)
        type(c_ptr), intent(in) :: world_buffers(1)
        type(atmosphere_uniforms), intent(in), target :: air_parameters
        integer, intent(in) :: width, height

        real(c_float), target :: view(20), place(12), look(12)
        type(c_ptr) :: glyph_buffers(1), wanted, bound
        type(sdl_gpu_texture_sampler_binding) :: atlas(1)
        integer :: i, air

        air = merge(2, 1, use_air)
        ! Block "View" in shaders/world_text.vert: Matrix, dazu Bildraum je Bildpunkt (2/Breite, 2/Höhe).
        view(1:16) = reshape(view_projection, [16])
        view(17:20) = [2.0_c_float / real(max(width, 1), c_float), 2.0_c_float / real(max(height, 1), c_float), &
                       0.0_c_float, 0.0_c_float]
        glyph_buffers(1) = self%world_glyph_buffer
        bound = c_null_ptr
        do i = 1, size(scene%world_texts)
            associate (text => scene%world_texts(i))
                if (text%count <= 0 .or. .not. c_associated(text%texture)) cycle
                if (text%first + text%count > MAX_WORLD_GLYPHS) cycle
                wanted = world_text_pipeline(self, text%kind, use_air)
                if (.not. c_associated(wanted)) cycle
                if (.not. c_associated(wanted, bound)) then
                    call sdl_bind_gpu_graphics_pipeline(render_pass, wanted)
                    call bind_vertex_storage_buffers(render_pass, 0_uint32, glyph_buffers, 1_uint32)
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(view), &
                                                          int(20 * FLOAT_BYTES, uint32))
                    if (use_air) then
                        call bind_fragment_samplers(render_pass, 1_uint32, air_bindings, 2_uint32)
                        call bind_fragment_storage_buffers(render_pass, 0_uint32, world_buffers, 1_uint32)
                        call sdl_push_gpu_fragment_uniform_data(command_buffer, 2_uint32, c_loc(air_parameters), &
                                                                int(c_sizeof(air_parameters), uint32))
                    end if
                    bound = wanted
                end if
                place = [text%place, text%right, text%up]
                look = [text%color, text%shape, text%fade]
                call sdl_push_gpu_vertex_uniform_data(command_buffer, 1_uint32, c_loc(place), int(12 * FLOAT_BYTES, uint32))
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(look), int(12 * FLOAT_BYTES, uint32))
                atlas(1)%texture = text%texture
                atlas(1)%sampler = self%sampler
                call bind_fragment_samplers(render_pass, 0_uint32, atlas, 1_uint32)
                call sdl_draw_gpu_primitives(render_pass, int(6 * text%count, uint32), 1_uint32, &
                                             int(6 * text%first, uint32), 0_uint32)
            end associate
        end do
    end subroutine draw_world_texts

    ! Pipeline einer Art von Welttext, beim ersten Gebrauch angelegt.
    function world_text_pipeline(self, kind, use_air) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: kind
        logical, intent(in) :: use_air
        type(c_ptr) :: pipeline

        integer :: air

        air = merge(2, 1, use_air)
        if (.not. self%world_text_tried(kind, air)) then
            self%world_text_tried(kind, air) = .true.
            self%world_text_pipelines(kind, air) = create_world_text_pipeline(self%device, SCENE_FORMAT, &
                SCENE_FORMAT, self%depth_format, kind, use_air)
        end if
        pipeline = self%world_text_pipelines(kind, air)
    end function world_text_pipeline

    ! Die Pipelines, die draw_world_texts für diese Szene anlegte, schon vor dem Bild (prepare_frame).
    module subroutine prepare_world_text_pipelines(self, scene, use_air)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene
        logical, intent(in) :: use_air

        type(c_ptr) :: pipeline
        integer :: i

        if (.not. associated(scene%world_texts)) return
        do i = 1, size(scene%world_texts)
            associate (text => scene%world_texts(i))
                if (text%count <= 0 .or. .not. c_associated(text%texture)) cycle
                if (text%first + text%count > MAX_WORLD_GLYPHS) cycle
                pipeline = world_text_pipeline(self, text%kind, use_air)
            end associate
        end do
    end subroutine prepare_world_text_pipelines

end submodule renderer_world_text
