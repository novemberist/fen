! Zeichnet die Linien der Debug-Ansichten (Rechenkern: debug_lines) über das fertige Bild: nach Tonwertkurve und
! Kantenglättung, vor dem Text, mit der Tiefe der Szene. Jede Strecke erscheint zweimal: blass, wo etwas davorsteht,
! und kräftig, wo sie frei liegt. So sieht man einen Körper auch hinter einer Wand, ohne die Lage zu verwechseln.
! Ohne Strecken geschieht nichts, und das Bild ist dasselbe wie ohne dieses Modul.
module line_overlay
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_loc, c_null_ptr, c_ptr, &
                                           c_sizeof
    use :: debug_lines, only: LINE_FLOATS, MAX_LINES
    use :: gpu_helpers, only: bind_vertex_storage_buffers, load_shader
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_PIPELINES
    implicit none
    private

    public :: line_layer

    integer, parameter :: FLOAT_BYTES = 4
    ! So viel Deckkraft behält, was verdeckt ist.
    real(c_float), parameter :: HIDDEN_SHARE = 0.22_c_float

    ! Entspricht dem Uniform-Block "View" in shaders/lines.vert.
    type, bind(C) :: line_uniforms
        real(c_float) :: view_projection(4, 4)
        real(c_float) :: eye(4)
    end type line_uniforms

    type :: line_layer
        private
        type(c_ptr) :: device = c_null_ptr
        type(c_ptr) :: buffer = c_null_ptr
        type(c_ptr) :: transfer = c_null_ptr
        type(c_ptr) :: seen_pipeline = c_null_ptr
        type(c_ptr) :: hidden_pipeline = c_null_ptr
    contains
        procedure :: init
        procedure :: prepare
        procedure :: draw
        procedure :: destroy
    end type line_layer

contains

    function init(self, device, color_format, depth_format) result(ok)
        class(line_layer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format
        logical :: ok

        type(sdl_gpu_buffer_create_info) :: buffer_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info

        self%device = device
        buffer_info%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
        buffer_info%size = int(MAX_LINES * LINE_FLOATS * FLOAT_BYTES, uint32)
        self%buffer = sdl_create_gpu_buffer(device, buffer_info)
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = buffer_info%size
        self%transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        self%seen_pipeline = create_line_pipeline(device, color_format, depth_format, hidden=.false.)
        self%hidden_pipeline = create_line_pipeline(device, color_format, depth_format, hidden=.true.)
        ok = c_associated(self%buffer) .and. c_associated(self%transfer) .and. c_associated(self%seen_pipeline) &
             .and. c_associated(self%hidden_pipeline)
        if (.not. ok) print '(2a)', "Linien im Bild: ", sdl_get_error()
    end function init

    ! Lädt die ersten count Strecken aus values hoch. Vor den Durchgängen des Bildes aufrufen.
    subroutine prepare(self, command_buffer, values, count)
        class(line_layer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        real(c_float), intent(in) :: values(:)
        integer, intent(in) :: count

        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: mapped_address, copy_pass
        real(c_float), pointer :: mapped(:)
        integer :: floats

        if (count <= 0 .or. .not. c_associated(self%buffer)) return
        floats = min(count, MAX_LINES) * LINE_FLOATS
        mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%transfer, .true._c_bool)
        if (.not. c_associated(mapped_address)) return
        call c_f_pointer(mapped_address, mapped, [floats])
        mapped = values(:floats)
        call sdl_unmap_gpu_transfer_buffer(self%device, self%transfer)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        source%transfer_buffer = self%transfer
        destination%buffer = self%buffer
        destination%size = int(floats * FLOAT_BYTES, uint32)
        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
    end subroutine prepare

    ! Zeichnet die ersten count hochgeladenen Strecken in den laufenden Durchgang, dessen Tiefenziel die Tiefe der
    ! Szene hält.
    subroutine draw(self, command_buffer, render_pass, count, view_projection, eye)
        class(line_layer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        integer, intent(in) :: count
        real(c_float), intent(in) :: view_projection(4, 4), eye(3)

        type(line_uniforms), target :: uniforms
        type(c_ptr) :: buffers(1)
        integer :: shown

        shown = min(count, MAX_LINES)
        if (shown <= 0 .or. .not. c_associated(self%buffer)) return
        buffers(1) = self%buffer
        uniforms%view_projection = view_projection
        uniforms%eye = [eye, HIDDEN_SHARE]
        call sdl_bind_gpu_graphics_pipeline(render_pass, self%hidden_pipeline)
        call bind_vertex_storage_buffers(render_pass, 0_uint32, buffers, 1_uint32)
        call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), int(c_sizeof(uniforms), uint32))
        call sdl_draw_gpu_primitives(render_pass, int(2 * shown, uint32), 1_uint32, 0_uint32, 0_uint32)
        uniforms%eye(4) = 1.0_c_float
        call sdl_bind_gpu_graphics_pipeline(render_pass, self%seen_pipeline)
        call bind_vertex_storage_buffers(render_pass, 0_uint32, buffers, 1_uint32)
        call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), int(c_sizeof(uniforms), uint32))
        call sdl_draw_gpu_primitives(render_pass, int(2 * shown, uint32), 1_uint32, 0_uint32, 0_uint32)
    end subroutine draw

    subroutine destroy(self)
        class(line_layer), intent(inout) :: self

        if (.not. c_associated(self%device)) return
        if (c_associated(self%buffer)) call sdl_release_gpu_buffer(self%device, self%buffer)
        if (c_associated(self%transfer)) call sdl_release_gpu_transfer_buffer(self%device, self%transfer)
        if (c_associated(self%seen_pipeline)) call sdl_release_gpu_graphics_pipeline(self%device, self%seen_pipeline)
        if (c_associated(self%hidden_pipeline)) call sdl_release_gpu_graphics_pipeline(self%device, self%hidden_pipeline)
        self%buffer = c_null_ptr
        self%transfer = c_null_ptr
        self%seen_pipeline = c_null_ptr
        self%hidden_pipeline = c_null_ptr
        self%device = c_null_ptr
    end subroutine destroy

    ! hidden: zeichnet nur, was hinter der Szene liegt; sonst nur, was davor liegt. Die Tiefe wird nie geschrieben.
    function create_line_pipeline(device, color_format, depth_format, hidden) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format
        logical, intent(in) :: hidden
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(1)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        vertex_shader = load_shader(device, "build/shaders/lines.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 1, 0, &
                                    num_storage_buffers=1)
        fragment_shader = load_shader(device, "build/shaders/lines.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 0, 0)
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
            color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_LINELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            info%depth_stencil_state%compare_op = merge(SDL_GPU_COMPAREOP_GREATER, SDL_GPU_COMPAREOP_LESS_OR_EQUAL, hidden)
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 1
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Linien): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_line_pipeline

end module line_overlay
