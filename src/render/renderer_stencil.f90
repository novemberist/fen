! Schablonenmasken: Pipelines und Renderpässe (ausgelagert aus src/render/renderer.f90).
submodule (renderer) renderer_stencil
    implicit none

contains

    ! Gibt alle Pipelines der Masken frei; sie gehören zur jetzigen Zahl der Abtastungen.
    module subroutine release_stencil_pipelines(self, device)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        integer :: a, b, c, d, e, f, k, pass

        do pass = 1, 2
            do k = 1, 2
                if (c_associated(self%stencil_volume_pipeline(k, pass))) &
                    call sdl_release_gpu_graphics_pipeline(device, self%stencil_volume_pipeline(k, pass))
            end do
        end do
        do k = 1, 2
            if (c_associated(self%stencil_basic(k))) &
                call sdl_release_gpu_graphics_pipeline(device, self%stencil_basic(k))
            if (c_associated(self%stencil_blend_pipeline(k))) &
                call sdl_release_gpu_graphics_pipeline(device, self%stencil_blend_pipeline(k))
            if (c_associated(self%stencil_add_pipeline(k))) &
                call sdl_release_gpu_graphics_pipeline(device, self%stencil_add_pipeline(k))
            if (c_associated(self%stencil_multiply_pipeline(k))) &
                call sdl_release_gpu_graphics_pipeline(device, self%stencil_multiply_pipeline(k))
        end do
        do f = 1, UV_AXIS
            do e = 1, 2
                do d = 1, 2
                    do c = 1, 3
                        do b = 1, 2
                            do a = 1, MATERIAL_SLOTS
                                if (c_associated(self%stencil_materials(a, b, c, d, e, f))) &
                                    call sdl_release_gpu_graphics_pipeline(device, self%stencil_materials(a, b, c, d, e, f))
                            end do
                        end do
                    end do
                end do
            end do
        end do
        self%stencil_volume_pipeline = c_null_ptr
        self%stencil_basic = c_null_ptr
        self%stencil_blend_pipeline = c_null_ptr
        self%stencil_add_pipeline = c_null_ptr
        self%stencil_multiply_pipeline = c_null_ptr
        self%stencil_materials = c_null_ptr
        self%stencil_volume_tried = .false.
        self%stencil_basic_tried = .false.
        self%stencil_blend_tried = .false.
        self%stencil_add_tried = .false.
        self%stencil_multiply_tried = .false.
        self%stencil_material_tried = .false.
    end subroutine release_stencil_pipelines

    ! Die Pipeline, die ein Volumen der Maske aufbaut (ohne/mit Haut, mit der Abtastung der Szene). increment: die
    ! Rückseiten (Erhöhen), sonst die Vorderseiten (Verringern).
    module function stencil_volume_of(self, batch, samples, increment) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        type(draw_batch), intent(in) :: batch
        integer, intent(in) :: samples
        logical, intent(in) :: increment
        type(c_ptr) :: pipeline

        integer :: k, pass

        k = merge(2, 1, batch%skinned)
        pass = merge(2, 1, increment)
        if (.not. self%stencil_volume_tried(k, pass)) then
            self%stencil_volume_tried(k, pass) = .true.
            self%stencil_volume_pipeline(k, pass) = create_stencil_pipeline(self%device, SCENE_FORMAT, &
                self%depth_format, batch%skinned, samples, increment)
        end if
        pipeline = self%stencil_volume_pipeline(k, pass)
    end function stencil_volume_of

    ! Die Pipeline eines Beitrags, der nur bei Zähler null wirkt: dieselben Materialvarianten wie im übrigen Bild,
    ! mit Schablonentest.
    module function gate_pipeline(self, batch, use_air, samples) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        type(draw_batch), intent(in) :: batch
        logical, intent(in) :: use_air
        integer, intent(in) :: samples
        type(c_ptr) :: pipeline

        logical :: use_maps, programmed, parallax, extended
        integer :: slot, air_index, tangent_index, map_index, emission_index, uv_index, k

        pipeline = c_null_ptr
        if (use_air) then
            if (.not. self%stencil_air_said) then
                self%stencil_air_said = .true.
                print '(a)', "Schablonenmaske: ein Beitrag mit Atmosphäre wird nicht gezeichnet (keine maskierte Atmosphären-Pipeline)."
            end if
            return
        end if
        use_maps = batch%specular_mapped .or. batch%specular_color_mapped
        programmed = uv_programmed(batch)
        parallax = parallax_active(batch)
        extended = use_maps .or. batch%mesh%tangented .or. batch%emissive_mapped .or. batch%mesh%uv_maps &
                   .or. programmed .or. parallax .or. (batch%skinned .and. batch%mesh%weighted_skin_normals) &
                   .or. batch%destination_blend > 0
        if (.not. extended) then
            ! Gewöhnliche Aufträge: je Mischart eine Fassung, ohne und mit Haut.
            k = merge(2, 1, batch%skinned)
            if (batch%transparent .and. batch%surface(4) == -2.0_c_float .and. batch%skinned) then
                if (.not. self%stencil_multiply_tried(k)) then
                    self%stencil_multiply_tried(k) = .true.
                    self%stencil_multiply_pipeline(k) = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, &
                        self%depth_format, blended=.true., skinned=.true., multiply=.true., samples=samples, &
                        stencil_gate=.true., blended_samples=.true.)
                end if
                pipeline = self%stencil_multiply_pipeline(k)
            else if (batch%transparent .and. batch%additive) then
                if (.not. self%stencil_add_tried(k)) then
                    self%stencil_add_tried(k) = .true.
                    self%stencil_add_pipeline(k) = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, &
                        self%depth_format, blended=.true., skinned=batch%skinned, additive=.true., samples=samples, &
                        stencil_gate=.true., blended_samples=.true.)
                end if
                pipeline = self%stencil_add_pipeline(k)
            else if (batch%transparent) then
                if (.not. self%stencil_blend_tried(k)) then
                    self%stencil_blend_tried(k) = .true.
                    self%stencil_blend_pipeline(k) = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, &
                        self%depth_format, blended=.true., skinned=batch%skinned, samples=samples, &
                        stencil_gate=.true., blended_samples=.true.)
                end if
                pipeline = self%stencil_blend_pipeline(k)
            else
                if (.not. self%stencil_basic_tried(k)) then
                    self%stencil_basic_tried(k) = .true.
                    self%stencil_basic(k) = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                        blended=.false., skinned=batch%skinned, samples=samples, stencil_gate=.true.)
                end if
                pipeline = self%stencil_basic(k)
            end if
            return
        end if
        ! Erweiterte Materialien (Karten, UV-Programme, Parallax, eigene UV, Zielfarbmischung).
        slot = material_slot_of(batch)
        air_index = 1
        tangent_index = tangent_slot(batch%mesh)
        map_index = merge(2, 1, use_maps)
        emission_index = merge(2, 1, batch%emissive_mapped)
        uv_index = program_pipeline_index(batch, .false.)
        if (parallax) uv_index = 4
        if (.not. self%stencil_material_tried(slot, air_index, tangent_index, map_index, emission_index, uv_index)) then
            self%stencil_material_tried(slot, air_index, tangent_index, map_index, emission_index, uv_index) = .true.
            self%stencil_materials(slot, air_index, tangent_index, map_index, emission_index, uv_index) = &
                create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                    blended=batch%transparent, skinned=batch%skinned, additive=batch%additive, &
                    destination_blend=batch%destination_blend, &
                    multiply=slot == 7 .or. slot == 11, tangents=batch%mesh%tangented, specular_maps=use_maps, &
                    emissive_map=batch%emissive_mapped, interpolated_handedness=batch%mesh%tangent_interpolated, &
                    map_uvs=batch%mesh%uv_maps, uv_programs=programmed, parallax=parallax, &
                    weighted_skin_normals=batch%mesh%weighted_skin_normals, uv_level=program_level(uv_index), &
                    samples=samples, stencil_gate=.true., blended_samples=.true.)
            if (.not. c_associated(self%stencil_materials(slot, air_index, tangent_index, map_index, emission_index, &
                                                         uv_index))) &
                print '(a)', "Schablonenmaske: Pipeline eines Beitrags fehlt; der Auftrag entfällt."
        end if
        pipeline = self%stencil_materials(slot, air_index, tangent_index, map_index, emission_index, uv_index)
    end function gate_pipeline

    ! Durchgang einer Maske ohne Mehrfachabtastung: Farbe und Oberfläche bleiben stehen, die Tiefe wird geladen und
    ! weitergeführt, die Schablone gelöscht (clear) oder übernommen.
    module function begin_stencil_pass(self, command_buffer, view, clear) result(render_pass)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(view_resources), intent(in) :: view
        logical, intent(in) :: clear
        type(c_ptr) :: render_pass

        type(sdl_gpu_color_target_info) :: targets(2)
        type(sdl_gpu_depth_stencil_target_info) :: depth_target

        targets(1)%texture = view%scene_texture
        targets(1)%load_op = SDL_GPU_LOADOP_LOAD
        targets(1)%store_op = SDL_GPU_STOREOP_STORE
        targets(2)%texture = view%surface_texture
        targets(2)%load_op = SDL_GPU_LOADOP_LOAD
        targets(2)%store_op = SDL_GPU_STOREOP_STORE
        depth_target%texture = view%depth_texture
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_LOAD
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_LOAD
        if (clear) depth_target%stencil_load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%stencil_store_op = SDL_GPU_STOREOP_STORE
        depth_target%clear_stencil = 0
        depth_target%cycle = .false._c_bool
        render_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 2_uint32, depth_target)
    end function begin_stencil_pass

    ! Durchgang nach den Masken ohne Mehrfachabtastung: Durchsichtiges und Partikel über das schon gezeichnete Bild; die
    ! Schablone zählt nicht mehr.
    module function begin_stencil_continue(self, command_buffer, view) result(render_pass)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(view_resources), intent(in) :: view
        type(c_ptr) :: render_pass

        type(sdl_gpu_color_target_info) :: targets(2)
        type(sdl_gpu_depth_stencil_target_info) :: depth_target

        targets(1)%texture = view%scene_texture
        targets(1)%load_op = SDL_GPU_LOADOP_LOAD
        targets(1)%store_op = SDL_GPU_STOREOP_STORE
        targets(2)%texture = view%surface_texture
        targets(2)%load_op = SDL_GPU_LOADOP_LOAD
        targets(2)%store_op = SDL_GPU_STOREOP_STORE
        depth_target%texture = view%depth_texture
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_LOAD
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%cycle = .false._c_bool
        render_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 2_uint32, depth_target)
    end function begin_stencil_continue

end submodule renderer_stencil
