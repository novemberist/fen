! Decals mit Material: Gruppen, deren .material Rauheit, Metall oder Normale setzt, ändern die Fläche darunter vor dem
! Licht, wie Unreals DBuffer-Decals. Dafür zeichnet dies, nur wenn ein solches Decal im Bild ist, zuerst die Tiefe der
! deckenden Teile vorweg (mit den Pipelines des Schattens, aus Sicht der Kamera) und dann je Decal seinen Quader in
! drei Schichten (Farbe, Normale in der Welt, Rauheit und Metall; vormultipliziert, Alpha der Rest der Fläche).
! mesh.frag liest sie danach im Durchgang der Szene an seinem Bildpunkt (material.mirror.y = 1). Ohne solche Decals
! läuft nichts von hier, und jedes Bild bleibt bitgleich.
! Teil des Renderers, nur der Übersicht wegen in einer eigenen Datei.
submodule (renderer) renderer_decals
    use :: gpu_helpers, only: bind_fragment_storage_textures
    implicit none

    ! Format der Schichten: acht Bit je Anteil wie Unreals DBuffer (Farbe linear).
    integer(c_int), parameter :: LAYER_FORMAT = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM

contains

    ! Die leere Schicht, die mesh.frag ohne Decals vor dem Licht gebunden bekommt (1 × 1, drei Schichten), beim ersten
    ! Bild angelegt und einmal gelöscht (gelesen wird sie dann nicht).
    module function empty_decal_layers(self, command_buffer) result(texture)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_color_target_info) :: targets(3)
        type(c_ptr) :: render_pass
        integer :: k

        if (.not. c_associated(self%no_decal_layers)) then
            info%type = SDL_GPU_TEXTURETYPE_2D_ARRAY
            info%format = LAYER_FORMAT
            info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ)
            info%width = 1_uint32
            info%height = 1_uint32
            info%layer_count_or_depth = 3
            info%num_levels = 1
            info%sample_count = SDL_GPU_SAMPLECOUNT_1
            self%no_decal_layers = sdl_create_gpu_texture(self%device, info)
            if (c_associated(self%no_decal_layers)) then
                do k = 1, 3
                    targets(k)%texture = self%no_decal_layers
                    targets(k)%layer_or_depth_plane = int(k - 1, uint32)
                    targets(k)%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
                    targets(k)%load_op = SDL_GPU_LOADOP_CLEAR
                    targets(k)%store_op = SDL_GPU_STOREOP_STORE
                end do
                render_pass = begin_render_pass(command_buffer, targets(1), 3_uint32, c_null_ptr)
                call sdl_end_gpu_render_pass(render_pass)
            end if
        end if
        texture = self%no_decal_layers
    end function empty_decal_layers

    ! 1×1×1-Ersatztextur für den Tiefenfeld-Atlas, wenn eine Szene oder ein Modultest kein eigenes Feld setzt.
    module function empty_probe_field(self) result(texture)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        if (.not. c_associated(self%no_probe_field)) then
            info%type = SDL_GPU_TEXTURETYPE_3D
            info%format = SDL_GPU_TEXTUREFORMAT_R16G16_FLOAT
            info%usage = SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ
            info%width = 1_uint32
            info%height = 1_uint32
            info%layer_count_or_depth = 1_uint32
            info%num_levels = 1_uint32
            info%sample_count = SDL_GPU_SAMPLECOUNT_1
            self%no_probe_field = sdl_create_gpu_texture(self%device, info)
        end if
        texture = self%no_probe_field
    end function empty_probe_field

    module function draw_decal_layers(self, command_buffer, scene, view, slot, view_projection, lighting, lens) &
        result(active)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(frame_scene), intent(in) :: scene
        type(view_resources), intent(in) :: view
        integer, intent(in) :: slot
        real(c_float), intent(in) :: view_projection(4, 4)
        type(lighting_uniforms), intent(in), target :: lighting
        type(decal_uniforms), intent(in), target :: lens
        logical :: active

        type(sdl_gpu_color_target_info) :: targets(3)
        type(c_ptr) :: render_pass, buffers(2)
        real(c_float), target :: camera_matrix(4, 4)
        integer :: group, k

        active = .false.
        if (.not. associated(scene%decal_groups)) return
        if (scene%decal_count <= 0) return
        if (.not. any(scene%decal_groups%layers .and. scene%decal_groups%count > 0)) return
        if (.not. ensure_pipelines(self)) return
        if (.not. ensure_targets(self, view, slot)) return

        call draw_depth(self, command_buffer, scene, view, slot, view_projection)

        do k = 1, 3
            targets(k)%texture = self%decal_layers(slot)
            targets(k)%layer_or_depth_plane = int(k - 1, uint32)
            targets(k)%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
            targets(k)%load_op = SDL_GPU_LOADOP_CLEAR
            targets(k)%store_op = SDL_GPU_STOREOP_STORE
        end do
        render_pass = begin_render_pass(command_buffer, targets(1), 3_uint32, c_null_ptr)
        call sdl_bind_gpu_graphics_pipeline(render_pass, self%decal_layers_pipeline)
        buffers = [view%decal_buffer, view%light_buffer]
        camera_matrix = view_projection
        do group = 1, size(scene%decal_groups)
            associate (g => scene%decal_groups(group))
                if (.not. g%layers .or. g%count <= 0 .or. .not. c_associated(g%texture)) cycle
                call bind_decal_material(self, command_buffer, render_pass, scene, g, self%decal_depth(slot), &
                                         self%decal_depth(slot), .false., .false., buffers)
                call bind_vertex_storage_buffers(render_pass, 0_uint32, buffers(1:1), 1_uint32)
                call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(camera_matrix), &
                                                      int(16 * FLOAT_BYTES, uint32))
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), &
                                                        int(c_sizeof(lighting), uint32))
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(lens), &
                                                        int(c_sizeof(lens), uint32))
                call sdl_draw_gpu_primitives(render_pass, 36_uint32, int(g%count, uint32), 0_uint32, int(g%first, uint32))
            end associate
        end do
        call sdl_end_gpu_render_pass(render_pass)
        active = .true.
    end function draw_decal_layers

    ! Die Tiefe der deckenden Teile der Welt aus Sicht der Kamera, wie sie der Durchgang der Szene im Lauf 1 zeichnet
    ! (ohne Durchsichtiges, Schablonenmasken, POV- und Himmelsmodelle). Die Eckpunkte gehen über die Pipelines des
    ! Schattens (shadow.vert: Haut, Verformungen, Ausstanzen); Eckpunktprogramme und Wind kennt sie nicht, dort kann die
    ! Tiefe vorweg um den Versatz neben der des Bildes liegen.
    subroutine draw_depth(self, command_buffer, scene, view, slot, view_projection)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(frame_scene), intent(in) :: scene
        type(view_resources), intent(in) :: view
        integer, intent(in) :: slot
        real(c_float), intent(in) :: view_projection(4, 4)

        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(sdl_gpu_buffer_binding) :: vertex_bindings(3), index_binding
        type(sdl_gpu_texture_sampler_binding) :: sampler_bindings(1)
        type(shadow_uniforms), target :: uniforms
        type(c_ptr) :: render_pass, storage_buffers(2)
        real(c_float), target :: morph(4), cutout_values(4)
        integer :: i, wanted, bound
        integer, parameter :: PLAIN = 1, SKINNED = 2, CUTOUT = 3, CUTOUT_UV = 4

        depth_target%texture = self%decal_depth(slot)
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        render_pass = begin_depth_pass(command_buffer, c_null_ptr, 0_uint32, depth_target)
        if (.not. associated(scene%batches)) then
            call sdl_end_gpu_render_pass(render_pass)
            return
        end if
        if (size(scene%order) == 0 .or. size(scene%transforms, 3) == 0) then
            call sdl_end_gpu_render_pass(render_pass)
            return
        end if
        uniforms%light_view_projection = view_projection
        vertex_bindings(2)%buffer = view%instance_buffer
        storage_buffers(1) = view%transform_buffer
        sampler_bindings(1)%sampler = self%sampler
        cutout_values = 0.0_c_float
        bound = 0
        do i = 1, size(scene%batches)
            associate (batch => scene%batches(i))
                if (batch%transparent .or. batch%stencil_volume > 0 .or. batch%stencil_mask > 0) cycle
                if (batch%view_model .or. batch%sky_model) cycle
                if (.not. camera_drawable(batch, view%instance_capacity)) cycle
                if (batch%skinned .and. .not. c_associated(batch%mesh%skin_buffer)) cycle
                wanted = PLAIN
                if (batch%skinned) then
                    wanted = SKINNED
                else if (batch%surface(4) > 0.0_c_float .and. c_associated(batch%texture)) then
                    wanted = CUTOUT
                    if (batch%mesh%uv_maps) wanted = CUTOUT_UV
                end if
                if (.not. c_associated(self%decal_depth_pipelines(wanted))) cycle
                if (bound /= wanted) then
                    call sdl_bind_gpu_graphics_pipeline(render_pass, self%decal_depth_pipelines(wanted))
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), &
                                                          int(c_sizeof(uniforms), uint32))
                    bound = wanted
                end if
                if (wanted == CUTOUT .or. wanted == CUTOUT_UV) then
                    sampler_bindings(1)%texture = batch%texture
                    call bind_fragment_samplers(render_pass, 0_uint32, sampler_bindings, 1_uint32)
                    cutout_values(1) = batch%base_color(4)
                    cutout_values(2) = batch%surface(4)
                    call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(cutout_values), &
                                                            int(c_sizeof(cutout_values), uint32))
                end if
                storage_buffers(2) = self%no_extras
                if (c_associated(batch%mesh%extras_buffer)) storage_buffers(2) = batch%mesh%extras_buffer
                call bind_vertex_storage_buffers(render_pass, 0_uint32, storage_buffers, 2_uint32)
                morph = extras_of(batch)
                call sdl_push_gpu_vertex_uniform_data(command_buffer, 1_uint32, c_loc(morph), int(c_sizeof(morph), uint32))
                vertex_bindings(1)%buffer = batch%mesh%vertex_buffer
                vertex_bindings(3)%buffer = batch%mesh%skin_buffer
                call bind_vertex_buffers(render_pass, 0_uint32, vertex_bindings, merge(3_uint32, 2_uint32, batch%skinned))
                index_binding%buffer = batch%mesh%index_buffer
                call sdl_bind_gpu_index_buffer(render_pass, index_binding, SDL_GPU_INDEXELEMENTSIZE_32BIT)
                call sdl_draw_gpu_indexed_primitives(render_pass, int(batch%index_count, uint32), &
                                                     int(batch%instance_count, uint32), int(batch%first_index, uint32), &
                                                     0_sint32, int(batch%first_instance, uint32))
            end associate
        end do
        call sdl_end_gpu_render_pass(render_pass)
    end subroutine draw_depth

    module subroutine bind_decal_material(self, command_buffer, render_pass, scene, group, depth, surface, air, &
                                          glow_only, buffers)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        type(frame_scene), intent(in) :: scene
        type(decal_draw), intent(in) :: group
        type(c_ptr), intent(in) :: depth, surface
        logical, intent(in) :: air, glow_only
        type(c_ptr), intent(in) :: buffers(2)

        type(sdl_gpu_texture_sampler_binding) :: bindings(8)
        type(decal_look_uniforms), target :: look
        type(c_ptr) :: programs(1)
        integer :: k

        bindings(1)%texture = depth
        bindings(1)%sampler = self%exact_sampler
        bindings(2)%texture = surface
        bindings(2)%sampler = self%exact_sampler
        bindings(3)%texture = self%shadow_map
        bindings(3)%sampler = self%shadow_sampler
        bindings(4)%texture = group%texture
        bindings(5)%texture = group%normal_texture
        bindings(6)%texture = group%surface_texture
        ! Programmkarten 1 und 2 sind Schichtbilder; ohne Karte das leere.
        bindings(7:8)%texture = self%no_layers
        do k = 1, 2
            if (c_associated(group%maps(k))) bindings(6 + k)%texture = group%maps(k)
        end do
        bindings(4:8)%sampler = self%sampler
        call bind_fragment_samplers(render_pass, 0_uint32, bindings, 8_uint32)
        call bind_fragment_storage_buffers(render_pass, 0_uint32, buffers, 2_uint32)
        ! Der Vorrat der Programme: nach jeder Änderung neu, ohne Programme ein beliebiger Buffer, den niemand liest.
        if (group%look%program(1) > 0 .and. self%uv_program_version /= scene%uv_program_version) &
            call upload_uv_programs(self, scene)
        programs(1) = self%no_extras
        if (c_associated(self%uv_program_buffer)) programs(1) = self%uv_program_buffer
        call bind_fragment_storage_buffers(render_pass, merge(3_uint32, 2_uint32, air), programs, 1_uint32)
        look = group%look
        look%clocks = scene%uv_clocks
        if (glow_only) look%program(4) = ior(look%program(4), 8_c_int32_t)
        call sdl_push_gpu_fragment_uniform_data(command_buffer, merge(3_uint32, 2_uint32, air), c_loc(look), &
                                                int(c_sizeof(look), uint32))
    end subroutine bind_decal_material

    module function decal_material_pipeline(self, multiply, air) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        logical, intent(in) :: multiply, air
        type(c_ptr) :: pipeline

        integer :: a, b

        a = merge(2, 1, multiply)
        b = merge(2, 1, air)
        if (.not. self%decal_material_tried(a, b)) then
            self%decal_material_tried(a, b) = .true.
            self%decal_material_pipelines(a, b) = create_decal_pipeline(self%device, SCENE_FORMAT, multiply, &
                                                                        atmosphere=air, material=.true.)
        end if
        pipeline = self%decal_material_pipelines(a, b)
    end function decal_material_pipeline

    ! Die Pipelines der Decals dieser Szene schon vor dem Bild (prepare_frame): die der Schichten, wenn es Schichten
    ! gibt und layered sie zulässt (keine Bühne), und die der Materialdecals wie in draw_scene.
    module subroutine prepare_decal_pipelines(self, scene, use_air, layered)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene
        logical, intent(in) :: use_air, layered

        type(c_ptr) :: pipeline
        logical :: layers
        integer :: group

        if (.not. associated(scene%decal_groups)) return
        if (scene%decal_count <= 0) return
        layers = layered .and. any(scene%decal_groups%layers .and. scene%decal_groups%count > 0)
        if (layers) layers = ensure_pipelines(self)
        do group = 1, size(scene%decal_groups)
            associate (g => scene%decal_groups(group))
                if (g%count <= 0 .or. .not. c_associated(g%texture)) cycle
                if (g%layers .and. layers .and. .not. g%glow) cycle
                if (g%material) pipeline = decal_material_pipeline(self, g%multiply .and. .not. (g%layers .and. layers), &
                                                                   use_air)
            end associate
        end do
    end subroutine prepare_decal_pipelines

    ! Pipelines der Schichten und der Tiefe vorweg; einmal versucht, danach bleibt es dabei.
    function ensure_pipelines(self) result(ok)
        class(scene_renderer), intent(inout) :: self
        logical :: ok

        if (.not. self%decal_layers_tried) then
            self%decal_layers_tried = .true.
            self%decal_layers_pipeline = create_decal_pipeline(self%device, LAYER_FORMAT, .false., layers=.true.)
            self%decal_depth_pipelines(1) = create_shadow_pipeline(self%device, self%depth_format, .false., .false., &
                                                                   camera=.true.)
            self%decal_depth_pipelines(2) = create_shadow_pipeline(self%device, self%depth_format, .true., .false., &
                                                                   camera=.true.)
            self%decal_depth_pipelines(3) = create_shadow_pipeline(self%device, self%depth_format, .false., .true., &
                                                                   camera=.true.)
            self%decal_depth_pipelines(4) = create_shadow_pipeline(self%device, self%depth_format, .false., .true., &
                                                                   material_uvs=.true., camera=.true.)
            if (.not. c_associated(self%decal_layers_pipeline) .or. .not. c_associated(self%decal_depth_pipelines(1))) &
                print '(a)', 'Decals: Pipelines der Schichten vor dem Licht fehlen; Decals mit Rauheit, Metall oder ' // &
                    'Normale bleiben ohne Wirkung.'
        end if
        ok = c_associated(self%decal_layers_pipeline) .and. c_associated(self%decal_depth_pipelines(1))
    end function ensure_pipelines

    ! Tiefe vorweg und Schichten in der Größe der Tiefentextur der Ansicht; neu nur bei anderer Größe oder anderem Format.
    function ensure_targets(self, view, slot) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(view_resources), intent(in) :: view
        integer, intent(in) :: slot
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info

        ok = .false.
        if (view%depth_width <= 0 .or. view%depth_height <= 0) return
        if (c_associated(self%decal_depth(slot)) .and. c_associated(self%decal_layers(slot)) .and. &
            all(self%decal_targets(:, slot) == [view%depth_width, view%depth_height, int(self%depth_format)])) then
            ok = .true.
            return
        end if
        call release_targets(self, slot)
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = self%depth_format
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET)
        info%width = int(view%depth_width, uint32)
        info%height = int(view%depth_height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        info%sample_count = SDL_GPU_SAMPLECOUNT_1
        self%decal_depth(slot) = sdl_create_gpu_texture(self%device, info)
        info%type = SDL_GPU_TEXTURETYPE_2D_ARRAY
        info%format = LAYER_FORMAT
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ)
        info%layer_count_or_depth = 3
        self%decal_layers(slot) = sdl_create_gpu_texture(self%device, info)
        ok = c_associated(self%decal_depth(slot)) .and. c_associated(self%decal_layers(slot))
        if (ok) then
            self%decal_targets(:, slot) = [view%depth_width, view%depth_height, int(self%depth_format)]
        else
            print '(a)', 'Decals: Ziele der Schichten vor dem Licht lassen sich nicht anlegen.'
            call release_targets(self, slot)
        end if
    end function ensure_targets

    subroutine release_targets(self, slot)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: slot

        if (c_associated(self%decal_depth(slot))) call sdl_release_gpu_texture(self%device, self%decal_depth(slot))
        if (c_associated(self%decal_layers(slot))) call sdl_release_gpu_texture(self%device, self%decal_layers(slot))
        self%decal_depth(slot) = c_null_ptr
        self%decal_layers(slot) = c_null_ptr
        self%decal_targets(:, slot) = 0
    end subroutine release_targets

    module subroutine release_decal_layers(self)
        class(scene_renderer), intent(inout) :: self

        integer :: k

        call release_targets(self, 1)
        call release_targets(self, 2)
        do k = 1, 4
            if (c_associated(self%decal_depth_pipelines(k))) &
                call sdl_release_gpu_graphics_pipeline(self%device, self%decal_depth_pipelines(k))
        end do
        self%decal_depth_pipelines = c_null_ptr
        if (c_associated(self%decal_layers_pipeline)) &
            call sdl_release_gpu_graphics_pipeline(self%device, self%decal_layers_pipeline)
        self%decal_layers_pipeline = c_null_ptr
        self%decal_layers_tried = .false.
        do k = 1, 4
            if (c_associated(self%decal_material_pipelines(mod(k - 1, 2) + 1, (k - 1) / 2 + 1))) &
                call sdl_release_gpu_graphics_pipeline(self%device, &
                                                       self%decal_material_pipelines(mod(k - 1, 2) + 1, (k - 1) / 2 + 1))
        end do
        self%decal_material_pipelines = c_null_ptr
        self%decal_material_tried = .false.
        if (c_associated(self%no_decal_layers)) call sdl_release_gpu_texture(self%device, self%no_decal_layers)
        self%no_decal_layers = c_null_ptr
        if (c_associated(self%no_probe_field)) call sdl_release_gpu_texture(self%device, self%no_probe_field)
        self%no_probe_field = c_null_ptr
    end subroutine release_decal_layers

end submodule renderer_decals
