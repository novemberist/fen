! Schattendurchgang: zeichnet die Tiefe der Szene in die Felder der Schattenkarte, aus Sicht der Sonne in vier Stufen
! und aus Sicht der Strahler mit Schatten in die kleineren Felder darunter. Teil des Renderers, nur der Übersicht
! wegen in einer eigenen Datei. Ein Teil mit wirksamer Materialmaske stanzt seinen Schatten mit dem Programm der Maske
! aus: je Maskenstruktur eine spezialisierte Pipeline aus dem Pool der UV-Programme (shadow_special_of), sonst die zwei
! Interpreter-Pipelines starr/Haut (shadow_mask.frag). Parameter reisen je Exemplar (scene%shadow_params), damit
! gesetzte Parameter je Entity den Auftrag nicht teilen.
submodule (renderer) renderer_shadows
    implicit none

contains

    ! Je Auftrag mit Programm der Maske seine Schattenpipeline (specials, c_null_ptr: Interpreter). draw_shadow_map und
    ! prepare_frame rufen es mit derselben Szene in derselben Reihenfolge.
    module subroutine shadow_mask_pipelines(self, scene, specials)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene
        type(c_ptr), allocatable, intent(out) :: specials(:)

        integer :: i, made, pooled
        integer(int64) :: started, finished, rate
        real(c_double) :: seconds, longest

        ! Je Struktur der Maske eine spezialisierte Pipeline aus dem Vorrat (shadow_special_of);
        ! die zwei Pipelines des Interpreters erst, wenn ein Auftrag keine bekommt.
        allocate (specials(size(scene%shadow_batches)))
        specials = c_null_ptr
        made = 0
        seconds = 0.0_c_double
        longest = 0.0_c_double
        call system_clock(count_rate=rate)
        do i = 1, size(scene%shadow_batches)
            if (scene%shadow_batches(i)%uv_program(9) == 0) cycle
            if (scene%shadow_batches(i)%transparent .or. scene%shadow_batches(i)%index_count == 0) cycle
            pooled = self%uv_special_count
            call system_clock(started)
            specials(i) = shadow_special_of(self, scene, scene%shadow_batches(i))
            if (self%uv_special_count > pooled) then
                call system_clock(finished)
                made = made + 1
                seconds = seconds + real(finished - started, c_double) / real(rate, c_double)
                longest = max(longest, real(finished - started, c_double) / real(rate, c_double))
            end if
            if (c_associated(specials(i)) .or. self%mask_shadow_tried) cycle
            self%mask_shadow_tried = .true.
            self%mask_shadow_pipelines(1) = create_shadow_pipeline(self%device, self%shadow_format, skinned=.false., &
                                                                   cutout=.false., mask=.true.)
            self%mask_shadow_pipelines(2) = create_shadow_pipeline(self%device, self%shadow_format, skinned=.true., &
                                                                   cutout=.false., mask=.true.)
        end do
        if (made > 0) print '(a, i0, a, f0.1, a, f0.1, a, i0, a)', 'Schatten: ', made, &
            ' spezialisierte Pipelines der Maske angelegt (', 1000 * seconds, ' ms, längste ', 1000 * longest, &
            ' ms; zusammen ', self%uv_special_count, ')'
    end subroutine shadow_mask_pipelines

    ! Zeichnet die Tiefe der Szene aus Sicht der Sonne in die Schattenkarte. Durchsichtiges wirft keinen Schatten.
    module subroutine draw_shadow_map(self, command_buffer, scene)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(frame_scene), intent(in) :: scene

        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(sdl_gpu_buffer_binding) :: vertex_bindings(3), index_binding
        type(shadow_uniforms), target :: uniforms
        type(sdl_gpu_viewport) :: field
        type(c_ptr) :: render_pass, storage_buffers(4)
        ! Hinter den vier Werten der Verformungen für Haut mit Maske der Abstand zum Weltmatrixträger und ob die
        ! Hautnormalen gewichtet sind (shape.skin_world).
        real(c_float), target :: morph(8)
        type(sdl_gpu_texture_sampler_binding) :: sampler_bindings(1)
        real(c_float), target :: cutout_values(4)
        ! Bindungen eines Auftrags mit Programm der Maske (zehn Sampler, Grundfarbe und Schwelle, UvDraw).
        type(sdl_gpu_texture_sampler_binding) :: mask_bindings(10)
        type(c_ptr) :: mask_buffers(2)
        real(c_float), target :: mask_values(8)
        type(uv_draw_uniforms), target :: mask_draw
        logical :: masks
        ! Spezialisierte Schattenpipeline je Auftrag mit Programm der Maske (c_null_ptr: Interpreter) und die zuletzt
        ! gebundene.
        type(c_ptr), allocatable :: specials(:)
        type(c_ptr) :: bound_special
        integer :: i, cascade, wanted, bound, first, listed
        ! Was zuletzt gebunden wurde: Gebunden wird nur bei Wechsel. fresh: Seit dem letzten Wechsel der Pipeline ist
        ! noch nichts gebunden.
        type(c_ptr) :: bound_extras, bound_vertices, bound_skin, bound_indices, extras
        real(c_float) :: bound_morph(8)
        logical :: fresh
        ! Welche Pipeline ein Auftrag braucht.
        integer, parameter :: PLAIN = 1, SKINNED = 2, CUTOUT = 3, CUTOUT_UV = 4, MASK = 5, MASK_SKINNED = 6, SPECIAL = 7

        if (.not. scene%shadows .or. .not. associated(scene%shadow_batches)) return
        if (size(scene%order) == 0 .or. size(scene%transforms, 3) == 0) return
        ! Aufträge mit Programm der Maske (Wort 9 trägt sein Programm): Pipelines und Vorrat der Programme vor dem
        ! Durchgang (beides entsteht außerhalb eines Render-Pass).
        masks = any(scene%shadow_batches%uv_program(9) /= 0)
        if (masks) then
            if (self%uv_program_version /= scene%uv_program_version) call upload_uv_programs(self, scene)
            call upload_shadow_params()
            call shadow_mask_pipelines(self, scene, specials)
        end if
        bound_special = c_null_ptr

        depth_target%texture = self%shadow_map
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%cycle = .true._c_bool

        vertex_bindings(2)%buffer = self%instance_buffer
        storage_buffers(1) = self%transform_buffer

        ! Ein Durchgang für alle Stufen; jede zeichnet in ihr Feld der Karte.
        render_pass = begin_depth_pass(command_buffer, c_null_ptr, 0_uint32, depth_target)
        bound = 0
        fresh = .true.
        bound_extras = c_null_ptr
        bound_vertices = c_null_ptr
        bound_skin = c_null_ptr
        bound_indices = c_null_ptr
        bound_morph = 0.0_c_float
        sampler_bindings(1)%sampler = self%sampler
        cutout_values = 0.0_c_float
        field%w = real(SHADOW_MAP_SIZE, c_float)
        field%h = real(SHADOW_MAP_SIZE, c_float)
        field%min_depth = 0.0_c_float
        field%max_depth = 1.0_c_float
        ! Hinter den Strahlern die Würfelflächen der Punktlichter, je Fläche ein Feld unter der Zeile der Strahler.
        do cascade = 1, SHADOW_VIEWS + scene%point_views
          if (cascade <= SHADOW_VIEWS) then
              first = scene%shadow_first(cascade)
              listed = scene%shadow_count(cascade)
          else
              first = scene%point_first(cascade - SHADOW_VIEWS)
              listed = scene%point_count(cascade - SHADOW_VIEWS)
          end if
          if (listed == 0) cycle
          if (cascade > SHADOW_VIEWS) then
              field%x = real(scene%point_origin(1, cascade - SHADOW_VIEWS), c_float)
              field%y = real(scene%point_origin(2, cascade - SHADOW_VIEWS), c_float)
              field%w = real(scene%point_field_size, c_float)
          else if (cascade <= SHADOW_CASCADES) then
              field%x = real(mod(cascade - 1, 2) * SHADOW_MAP_SIZE, c_float)
              field%y = real(((cascade - 1) / 2) * SHADOW_MAP_SIZE, c_float)
              field%w = real(SHADOW_MAP_SIZE, c_float)
          else
              ! Die Strahler: kleinere Felder in einer Zeile unter den Stufen der Sonne.
              field%x = real((cascade - SHADOW_CASCADES - 1) * SPOT_MAP_SIZE, c_float)
              field%y = real(2 * SHADOW_MAP_SIZE, c_float)
              field%w = real(SPOT_MAP_SIZE, c_float)
          end if
          field%h = field%w
          call sdl_set_gpu_viewport(render_pass, field)
          if (cascade <= SHADOW_VIEWS) then
              uniforms%light_view_projection = scene%shadow_matrix(:, :, cascade)
          else
              uniforms%light_view_projection = scene%point_matrix(:, :, cascade - SHADOW_VIEWS)
          end if
          call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), int(c_sizeof(uniforms), uint32))
          do i = first + 1, first + listed
            associate (batch => scene%shadow_batches(i))
                if (batch%transparent .or. batch%index_count == 0 .or. batch%instance_count == 0) cycle
                if (batch%first_instance + batch%instance_count > self%instance_capacity) cycle
                if (batch%skinned .and. .not. c_associated(batch%mesh%skin_buffer)) cycle
                ! Die Pipeline wechselt nur zwischen Aufträgen mit Haut, mit ausgestanztem Material und den übrigen.
                ! Ausgestanzte Modelle mit eigener UV-Lage und Transformation nehmen eine eigene Variante,
                ! die die Farbkarte an derselben Koordinate wie der Bilddurchgang liest; sonst bliebe der Schatten
                ! bei UV0 ohne Transformation.
                wanted = PLAIN
                if (batch%skinned) then
                    wanted = SKINNED
                else if (batch%surface(4) > 0.0_c_float .and. c_associated(batch%texture)) then
                    wanted = CUTOUT
                    if (batch%mesh%uv_maps) wanted = CUTOUT_UV
                end if
                if (batch%uv_program(9) /= 0) then
                    ! Programm der Maske; ohne Pipeline oder Vorrat der Weg ohne Maske (mit Farbkartenalpha
                    ! ausgestanzt, nicht voll).
                    if (c_associated(self%mask_shadow_pipelines(merge(2, 1, batch%skinned))) .and. &
                        c_associated(self%uv_program_buffer) .and. c_associated(self%shadow_param_buffer)) &
                        wanted = merge(MASK_SKINNED, MASK, batch%skinned)
                    if (c_associated(self%uv_program_buffer) .and. c_associated(self%shadow_param_buffer) .and. &
                        c_associated(specials(i))) then
                        wanted = SPECIAL
                        if (bound == SPECIAL .and. .not. c_associated(specials(i), bound_special)) bound = 0
                    end if
                end if
                if (bound /= wanted) then
                    select case (wanted)
                    case (SPECIAL)
                        call sdl_bind_gpu_graphics_pipeline(render_pass, specials(i))
                        bound_special = specials(i)
                    case (MASK); call sdl_bind_gpu_graphics_pipeline(render_pass, self%mask_shadow_pipelines(1))
                    case (MASK_SKINNED); call sdl_bind_gpu_graphics_pipeline(render_pass, self%mask_shadow_pipelines(2))
                    case (SKINNED); call sdl_bind_gpu_graphics_pipeline(render_pass, self%skinned_shadow_pipeline)
                    case (CUTOUT); call sdl_bind_gpu_graphics_pipeline(render_pass, self%cutout_shadow_pipeline)
                    case (CUTOUT_UV); call sdl_bind_gpu_graphics_pipeline(render_pass, self%cutout_uv_shadow_pipeline)
                    case default; call sdl_bind_gpu_graphics_pipeline(render_pass, self%shadow_pipeline)
                    end select
                    bound = wanted
                    ! Nach einem Wechsel der Pipeline gilt nichts mehr als gebunden.
                    fresh = .true.
                end if
                if (wanted == CUTOUT .or. wanted == CUTOUT_UV) then
                    sampler_bindings(1)%texture = batch%texture
                    call bind_fragment_samplers(render_pass, 0_uint32, sampler_bindings, 1_uint32)
                    cutout_values(1) = batch%base_color(4)
                    cutout_values(2) = batch%surface(4)
                    call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(cutout_values), &
                                                            int(c_sizeof(cutout_values), uint32))
                end if
                if (wanted == MASK .or. wanted == MASK_SKINNED .or. wanted == SPECIAL) call bind_mask(batch)
                ! Verformungen gelten auch für den Schatten. Speicher-Buffer, Werte der Verformungen, Vertex- und
                ! Index-Buffer sind für aufeinanderfolgende Aufträge oft dieselben (fast immer no_extras und Nullen,
                ! bei mehreren Teilen eines Modells auch die Buffer): Gebunden wird nur, was sich geändert hat.
                extras = self%no_extras
                if (c_associated(batch%mesh%extras_buffer)) extras = batch%mesh%extras_buffer
                if (fresh .or. .not. c_associated(extras, bound_extras)) then
                    storage_buffers(2) = extras
                    ! Mit Maske dahinter Vorrat und Parameter je Exemplar (Eckpunktprogramme).
                    storage_buffers(3) = self%uv_program_buffer
                    storage_buffers(4) = self%shadow_param_buffer
                    call bind_vertex_storage_buffers(render_pass, 0_uint32, storage_buffers, &
                        merge(4_uint32, 2_uint32, wanted == MASK .or. wanted == MASK_SKINNED .or. wanted == SPECIAL))
                    bound_extras = extras
                end if
                morph = 0.0_c_float
                morph(1:4) = extras_of(batch)
                if (batch%skinned .and. (wanted == MASK_SKINNED .or. wanted == SPECIAL)) then
                    ! Wie im Bild: der Abstand zum Träger der Weltmatrix auch für Hautrichtungen
                    ! und die Modellmatrix in Eckpunktprogrammen; morph(6) sagt dem Shader, dass gewichtet wird.
                    if (batch%mesh%weighted_skin_normals .or. batch%mesh%skin_directions) &
                        morph(5) = real(batch%weights_offset - batch%mesh%skin_world_back, c_float)
                    if (batch%mesh%weighted_skin_normals) morph(6) = 1.0_c_float
                    if (fresh .or. any(morph /= bound_morph)) &
                        call sdl_push_gpu_vertex_uniform_data(command_buffer, 1_uint32, c_loc(morph), 32_uint32)
                else if (fresh .or. any(morph /= bound_morph)) then
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 1_uint32, c_loc(morph), 16_uint32)
                end if
                bound_morph = morph
                if (fresh .or. .not. c_associated(batch%mesh%vertex_buffer, bound_vertices) &
                    .or. (batch%skinned .and. .not. c_associated(batch%mesh%skin_buffer, bound_skin))) then
                    vertex_bindings(1)%buffer = batch%mesh%vertex_buffer
                    vertex_bindings(3)%buffer = batch%mesh%skin_buffer
                    call bind_vertex_buffers(render_pass, 0_uint32, vertex_bindings, merge(3_uint32, 2_uint32, batch%skinned))
                    bound_vertices = batch%mesh%vertex_buffer
                    bound_skin = batch%mesh%skin_buffer
                end if
                if (fresh .or. .not. c_associated(batch%mesh%index_buffer, bound_indices)) then
                    index_binding%buffer = batch%mesh%index_buffer
                    call sdl_bind_gpu_index_buffer(render_pass, index_binding, SDL_GPU_INDEXELEMENTSIZE_32BIT)
                    bound_indices = batch%mesh%index_buffer
                end if
                fresh = .false.
                call sdl_draw_gpu_indexed_primitives(render_pass, int(batch%index_count, uint32), &
                                                     int(batch%instance_count, uint32), int(batch%first_index, uint32), &
                                                     0_sint32, int(batch%first_instance, uint32))
            end associate
          end do
        end do
        call sdl_end_gpu_render_pass(render_pass)

    contains

        ! Karten, Vorrat und Werte eines Auftrags mit Programm der Maske, wie im Bild (Teilkarten, Abhängigkeitsplatz,
        ! Programmkarten 1 und 2 mit ihrem Sampler, Würfel; UvDraw mit den Uhren und Parametern des Laufs).
        subroutine bind_mask(batch)
            type(draw_batch), intent(in) :: batch
            integer :: k

            mask_bindings%sampler = self%sampler
            mask_bindings(1)%texture = batch%texture
            mask_bindings(2:6)%texture = batch%texture
            if (c_associated(batch%normal_texture)) mask_bindings(2)%texture = batch%normal_texture
            if (c_associated(batch%surface_texture)) mask_bindings(3)%texture = batch%surface_texture
            if (batch%specular_mapped) mask_bindings(4)%texture = batch%specular_texture
            if (batch%specular_color_mapped) mask_bindings(5)%texture = batch%specular_color_texture
            if (batch%emissive_mapped) mask_bindings(6)%texture = batch%emissive_texture
            mask_bindings(7)%texture = batch%texture
            if (c_associated(batch%dependent%texture)) then
                mask_bindings(7)%texture = batch%dependent%texture
                mask_bindings(7)%sampler = dependent_sampler(self, batch%dependent%wrap(1), batch%dependent%wrap(2), &
                    batch%dependent%nearest, batch%dependent%mips, batch%dependent%mip_nearest, batch%dependent%anisotropy)
            end if
            do k = 1, 2
                mask_bindings(7 + k)%texture = self%no_layers
                if (.not. c_associated(batch%dependent%program_texture(k))) cycle
                mask_bindings(7 + k)%texture = batch%dependent%program_texture(k)
                mask_bindings(7 + k)%sampler = dependent_sampler(self, batch%dependent%program_wrap(1, k), &
                    batch%dependent%program_wrap(2, k), batch%dependent%program_nearest(k), &
                    batch%dependent%program_mips(k), batch%dependent%program_mip_nearest(k), &
                    batch%dependent%program_anisotropy(k))
            end do
            mask_bindings(10)%texture = self%no_cube
            if (c_associated(batch%dependent%cube_texture)) then
                mask_bindings(10)%texture = batch%dependent%cube_texture
                mask_bindings(10)%sampler = dependent_sampler(self, 2, 2, batch%dependent%cube_nearest, &
                    batch%dependent%cube_mips, batch%dependent%cube_mip_nearest, batch%dependent%cube_anisotropy)
            end if
            call bind_fragment_samplers(render_pass, 0_uint32, mask_bindings, 10_uint32)
            mask_buffers(1) = self%uv_program_buffer
            mask_buffers(2) = self%shadow_param_buffer
            call bind_fragment_storage_buffers(render_pass, 0_uint32, mask_buffers, 2_uint32)
            mask_values = 0.0_c_float
            mask_values(1:4) = batch%base_color
            mask_values(5) = batch%surface(4)
            mask_values(6) = transfer(int(batch%param_first, c_int32_t), 0.0_c_float)
            mask_values(7) = transfer(int(batch%first_instance, c_int32_t), 0.0_c_float)
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(mask_values), &
                                                    int(c_sizeof(mask_values), uint32))
            mask_draw = uv_draw_of(batch, scene%uv_clocks)
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(mask_draw), &
                                                    int(c_sizeof(mask_draw), uint32))
            ! UvDraw der Eckpunktstufe (Uhren der Stufe 1); screen.zw wie mask_values(6:7).
            mask_draw = uv_draw_of(batch, scene%uv_clocks, 1)
            mask_draw%screen(3:4) = mask_values(6:7)
            call sdl_push_gpu_vertex_uniform_data(command_buffer, 2_uint32, c_loc(mask_draw), &
                                                  int(c_sizeof(mask_draw), uint32))
        end subroutine bind_mask

        ! Parameter je Exemplar (scene%shadow_params) in ihren Speicher, vor dem Durchgang; der Speicher wächst auf das
        ! Doppelte. Ohne ihn werfen die Aufträge mit Maske den vollen Schatten.
        subroutine upload_shadow_params()
            type(sdl_gpu_buffer_create_info) :: buffer_info
            type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
            type(sdl_gpu_transfer_buffer_location) :: source
            type(sdl_gpu_buffer_region) :: destination
            type(c_ptr) :: mapped_address, copy_pass
            integer(c_int32_t), pointer :: mapped(:, :)
            integer :: columns

            if (.not. associated(scene%shadow_params)) return
            columns = size(scene%shadow_params, 2)
            if (columns == 0) return
            if (columns > self%shadow_param_capacity) then
                if (c_associated(self%shadow_param_buffer)) call sdl_release_gpu_buffer(self%device, self%shadow_param_buffer)
                if (c_associated(self%shadow_param_transfer)) &
                    call sdl_release_gpu_transfer_buffer(self%device, self%shadow_param_transfer)
                self%shadow_param_capacity = max(columns, 2 * self%shadow_param_capacity, 256)
                buffer_info%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
                buffer_info%size = int(self%shadow_param_capacity * 28 * 4, uint32)
                self%shadow_param_buffer = sdl_create_gpu_buffer(self%device, buffer_info)
                transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
                transfer_info%size = buffer_info%size
                self%shadow_param_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
                if (.not. c_associated(self%shadow_param_buffer) .or. .not. c_associated(self%shadow_param_transfer)) then
                    print '(a)', 'Renderer: Speicher der Parameter je Exemplar im Schatten fehlt; Aufträge mit Maske ' // &
                        'werfen den vollen Schatten.'
                    if (c_associated(self%shadow_param_buffer)) &
                        call sdl_release_gpu_buffer(self%device, self%shadow_param_buffer)
                    if (c_associated(self%shadow_param_transfer)) &
                        call sdl_release_gpu_transfer_buffer(self%device, self%shadow_param_transfer)
                    self%shadow_param_buffer = c_null_ptr
                    self%shadow_param_transfer = c_null_ptr
                    self%shadow_param_capacity = 0
                    return
                end if
            end if
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, self%shadow_param_transfer, .true._c_bool)
            if (.not. c_associated(mapped_address)) return
            call c_f_pointer(mapped_address, mapped, [28, columns])
            mapped = scene%shadow_params(:28, :columns)
            call sdl_unmap_gpu_transfer_buffer(self%device, self%shadow_param_transfer)
            copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
            source%transfer_buffer = self%shadow_param_transfer
            source%offset = 0
            destination%buffer = self%shadow_param_buffer
            destination%offset = 0
            destination%size = int(columns * 28 * 4, uint32)
            call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
            call sdl_end_gpu_copy_pass(copy_pass)
        end subroutine upload_shadow_params
    end subroutine draw_shadow_map

end submodule renderer_shadows
