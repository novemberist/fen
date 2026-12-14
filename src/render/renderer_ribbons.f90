! Bänder im Renderer: Die Einträge des Bildes (ribbons.f90, RIBBON_FLOATS je Band, von hinten nach vorn) gehen je Bild
! in einen Speicher-Buffer, und ein Zeichenaufruf ohne Vertex-Buffer legt sechs Ecken je Band (shaders/ribbon.vert).
! Gezeichnet wird im Durchgang mit einer Abtastung nach dem Welttext: Tiefentest gegen alles, was deckt, ohne Tiefe zu
! schreiben, vormultipliziert gemischt, unbeleuchtet, ohne Nebel. Hauptbild, alle Ansichtsrechtecke (je Rechteck
! eigenes Hochladen mit cycle) und Fotos, keine Weltansichten. Buffer und Pipeline entstehen mit dem ersten Band; ohne
! Band geschieht nichts.
submodule (renderer) renderer_ribbons
    use :: ribbons, only: RIBBON_FLOATS
    use :: pipelines, only: create_ribbon_pipeline
    implicit none

contains

    module function prepare_ribbons(self, command_buffer, scene) result(ready)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(frame_scene), intent(in) :: scene
        logical :: ready

        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: mapped_address, copy_pass
        real(c_float), pointer :: mapped(:)
        integer :: values

        ready = .false.
        if (.not. associated(scene%ribbon_data) .or. scene%ribbon_count <= 0) return
        if (.not. ensure_ribbon_resources(self)) return
        values = min(scene%ribbon_count, MAX_RIBBONS) * RIBBON_FLOATS
        ! Jedes Bild neu: Die Enden mischen mit der Zeit des Bildes. cycle verwirft, was die Karte noch liest.
        mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%ribbon_transfer, .true._c_bool)
        if (.not. c_associated(mapped_address)) return
        call c_f_pointer(mapped_address, mapped, [values])
        mapped = scene%ribbon_data(:values)
        call sdl_unmap_gpu_transfer_buffer(self%device, self%ribbon_transfer)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        source%transfer_buffer = self%ribbon_transfer
        destination%buffer = self%ribbon_buffer
        destination%size = int(values * FLOAT_BYTES, uint32)
        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        ready = .true.
    end function prepare_ribbons

    ! Buffer, Transferpuffer und Pipeline der Bänder beim ersten Band, ohne Befehlspuffer (prepare_ribbons und
    ! prepare_frame); scheitert es, bleibt es für den Lauf dabei (eine Zeile).
    module function ensure_ribbon_resources(self) result(ok)
        class(scene_renderer), intent(inout) :: self
        logical :: ok

        type(sdl_gpu_buffer_create_info) :: buffer_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info

        ok = c_associated(self%ribbon_buffer)
        if (ok .or. self%ribbon_tried) return
        self%ribbon_tried = .true.
        buffer_info%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
        buffer_info%size = int(MAX_RIBBONS * RIBBON_FLOATS * FLOAT_BYTES, uint32)
        self%ribbon_buffer = sdl_create_gpu_buffer(self%device, buffer_info)
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = buffer_info%size
        self%ribbon_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
        self%ribbon_pipeline = create_ribbon_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format)
        if (.not. c_associated(self%ribbon_buffer) .or. .not. c_associated(self%ribbon_transfer) .or. &
            .not. c_associated(self%ribbon_pipeline)) then
            print '(2a)', "Bänder: Buffer oder Pipeline nicht anlegbar: ", sdl_get_error()
            call release_ribbons(self, self%device)
            self%ribbon_tried = .true.
            return
        end if
        ok = .true.
    end function ensure_ribbon_resources

    module subroutine draw_ribbons(self, command_buffer, render_pass, scene, view_projection, eye, up)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: view_projection(4, 4), eye(4), up(3)

        ! Block "View" in shaders/ribbon.vert: Matrix, Kamera (Ort mit w 1 oder Richtung zu ihr mit w 0), oben im Bild.
        real(c_float), target :: view(24)
        type(c_ptr) :: ribbon_buffers(1)
        integer :: count

        if (.not. c_associated(self%ribbon_pipeline)) return
        count = min(scene%ribbon_count, MAX_RIBBONS)
        if (count <= 0) return
        view(1:16) = reshape(view_projection, [16])
        view(17:20) = eye
        view(21:24) = [up, 0.0_c_float]
        ribbon_buffers(1) = self%ribbon_buffer
        call sdl_bind_gpu_graphics_pipeline(render_pass, self%ribbon_pipeline)
        call bind_vertex_storage_buffers(render_pass, 0_uint32, ribbon_buffers, 1_uint32)
        call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(view), int(24 * FLOAT_BYTES, uint32))
        call sdl_draw_gpu_primitives(render_pass, int(6 * count, uint32), 1_uint32, 0_uint32, 0_uint32)
    end subroutine draw_ribbons

    module subroutine release_ribbons(self, device)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        if (c_associated(self%ribbon_buffer)) call sdl_release_gpu_buffer(device, self%ribbon_buffer)
        if (c_associated(self%ribbon_transfer)) call sdl_release_gpu_transfer_buffer(device, self%ribbon_transfer)
        if (c_associated(self%ribbon_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%ribbon_pipeline)
        self%ribbon_buffer = c_null_ptr
        self%ribbon_transfer = c_null_ptr
        self%ribbon_pipeline = c_null_ptr
        self%ribbon_tried = .false.
    end subroutine release_ribbons

end submodule renderer_ribbons
