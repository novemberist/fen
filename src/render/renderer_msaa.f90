! Mehrfachabtastung (MSAA) des Szenendurchgangs. Mit mehr als einer Abtastung teilt draw_scene den Durchgang der
! Szene:
!   1. Himmel und Deckendes (samt Ausgestanztem) mit mehreren Abtastungen in drei Ziele: Farbe RGBA16F, Oberfläche als
!      Bits der vier Halbzahlen (RGBA16_UINT) und Tiefe als Bits von gl_FragCoord.z (R32_UINT), dazu die Tiefe selbst.
!      Am Ende löst SDL auf: die Farbe gemittelt, die beiden Ganzzahlziele mit genau einer Abtastung (Abtastung 0)
!      nach settled_surface und settled_depth. Die Farbe schreiben Himmel und Deckendes mit gestauchten hellen Werten
!      (shaders/msaa_compress.glsl), sie wird nach msaa_packed aufgelöst; eine Bühne löst linear direkt nach ihrer
!      scene_texture auf.
!   2. Abschluss der Abtastungen (msaa_unpack.frag, für eine Bühne msaa_settle.frag): die entpackte Farbe nach
!      scene_texture, Oberfläche und Tiefe in die gewöhnlichen Ziele surface_texture und depth_texture, die alle Leser
!      danach unverändert nehmen.
!   3. Durchsichtiges, Hautflecken und Partikel mit einer Abtastung und den gewöhnlichen Pipelines, über das Geladene.
! Alpha-to-Coverage: Die deckenden Pipelines mit mehreren Abtastungen decken Abtastungen nach dem Alpha des ersten
! Ziels; mesh.frag schreibt dafür bei Ausgestanztem ein geschärftes Alpha statt des Alphatests, sonst 1. Die Himmel
! und die Schatten bleiben ohne.
! Die Pipelines mit mehreren Abtastungen entstehen beim ersten Gebrauch (die nötigsten beim Einschalten); ein Wechsel
! der Zahl gibt sie frei. Ohne Mehrfachabtastung läuft nichts von hier, und jedes Bild bleibt, wie es war.
submodule (renderer) renderer_msaa
    use :: multisampling, only: DEPTH_BITS_FORMAT, SURFACE_BITS_FORMAT, sample_count_code, multisampling_samples, &
        multisampling_refusal, stage_pass_refusal
    use :: gpu_helpers, only: bind_fragment_storage_textures, begin_render_pass
    implicit none

contains

    module subroutine set_multisampling(self, samples)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: samples

        self%samples = 1
        if (samples == 2 .or. samples == 4) self%samples = samples
        ! Was schon einmal nicht anzulegen war, versucht der Renderer nicht in jedem Bild neu.
        if (self%samples == self%failed_samples) self%samples = 1
    end subroutine set_multisampling

    module subroutine ensure_msaa_targets(self, device, width, height)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: width, height

        type(sdl_gpu_texture_create_info) :: info
        logical :: ok

        call release_msaa(self, device, self%samples /= self%target_samples)
        self%target_samples = self%samples
        if (self%samples <= 1) return

        self%msaa_made = self%samples
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        info%sample_count = sample_count_code(self%samples)
        info%usage = SDL_GPU_TEXTUREUSAGE_COLOR_TARGET
        info%format = SCENE_FORMAT
        self%msaa_color = sdl_create_gpu_texture(device, info)
        info%format = SURFACE_BITS_FORMAT
        self%msaa_surface = sdl_create_gpu_texture(device, info)
        info%format = DEPTH_BITS_FORMAT
        self%msaa_depth_bits = sdl_create_gpu_texture(device, info)
        info%format = self%depth_format
        info%usage = SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET
        self%msaa_depth = sdl_create_gpu_texture(device, info)
        ! Auflöseziele der Ganzzahlziele: Farbziel mit einer Abtastung, das msaa_settle.frag als Speicherbild liest.
        info%sample_count = SDL_GPU_SAMPLECOUNT_1
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ)
        info%format = SURFACE_BITS_FORMAT
        self%settled_surface = sdl_create_gpu_texture(device, info)
        info%format = DEPTH_BITS_FORMAT
        self%settled_depth = sdl_create_gpu_texture(device, info)
        ok = c_associated(self%msaa_color) .and. c_associated(self%msaa_surface) .and. c_associated(self%msaa_depth_bits) &
             .and. c_associated(self%msaa_depth) .and. c_associated(self%settled_surface) .and. c_associated(self%settled_depth)
        ! Auflöseziel der gestauchten Farbe: dasselbe Format wie die Szene, gelesen vom Abschluss.
        if (ok) then
            info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
            info%format = SCENE_FORMAT
            self%msaa_packed = sdl_create_gpu_texture(device, info)
            ok = c_associated(self%msaa_packed)
        end if

        if (ok) ok = msaa_pipelines(self, device)
        if (ok) return

        print '(a, i0, 2a)', "Mehrfachabtastung: Ziele oder Pipelines mit ", self%samples, &
            " Abtastungen nicht anlegbar; es bleibt bei einer Abtastung: ", sdl_get_error()
        self%failed_samples = self%samples
        self%samples = 1
        self%target_samples = 1
        multisampling_samples = 1
        call release_msaa(self, device, .true.)
    end subroutine ensure_msaa_targets

    ! Was jedes Bild mit mehreren Abtastungen braucht, entsteht gleich: Abschluss, Deckendes ohne und mit Haut.
    function msaa_pipelines(self, device) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical :: ok

        ok = .true.
        if (.not. c_associated(self%msaa_settle_pipeline)) then
            self%msaa_settle_pipeline = create_screen_pipeline(device, "build/shaders/msaa_settle.frag.spv", SCENE_FORMAT, &
                self%depth_format, samplers=0, uniform_buffers=0, storage_textures=2, writes_depth=.true.)
            ok = c_associated(self%msaa_settle_pipeline)
        end if
        if (ok .and. .not. c_associated(self%msaa_unpack_pipeline)) then
            self%msaa_unpack_pipeline = create_screen_pipeline(device, "build/shaders/msaa_unpack.frag.spv", SCENE_FORMAT, &
                self%depth_format, samplers=1, uniform_buffers=1, storage_textures=2, writes_depth=.true., &
                second_format=SCENE_FORMAT)
            ok = c_associated(self%msaa_unpack_pipeline)
        end if
        if (ok) ok = c_associated(msaa_basic_of(self, 1)) .and. c_associated(msaa_basic_of(self, 2))
    end function msaa_pipelines

    ! Vor dem Bild (prepare_frame): stellt die Pipelines auf die gewünschte Zahl von Abtastungen um, wie es
    ! ensure_msaa_targets im Bild täte, und legt die gemeinsamen an. Die Ziele (Größe des Bildes) entstehen weiter dort;
    ! weil msaa_made dabei auf 1 fällt, legt ensure_depth_texture sie im Bild an. Scheitert es, entscheidet das Bild.
    module subroutine prepare_msaa(self)
        class(scene_renderer), intent(inout) :: self

        logical :: ok

        if (self%samples /= self%target_samples) then
            call release_msaa(self, self%device, .true.)
            self%target_samples = self%samples
        end if
        if (self%samples > 1) ok = msaa_pipelines(self, self%device)
    end subroutine prepare_msaa

    module subroutine release_msaa(self, device, pipelines)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical, intent(in) :: pipelines

        integer :: k, a, b, c, d, e, f

        call drop_texture(self%msaa_color)
        call drop_texture(self%msaa_surface)
        call drop_texture(self%msaa_depth_bits)
        call drop_texture(self%msaa_depth)
        call drop_texture(self%settled_surface)
        call drop_texture(self%settled_depth)
        call drop_texture(self%msaa_packed)
        self%msaa_made = 1
        if (.not. pipelines) return
        call drop_pipeline(self%msaa_settle_pipeline)
        call drop_pipeline(self%msaa_unpack_pipeline)
        do k = 1, 3
            call drop_pipeline(self%msaa_basic(k))
            call drop_pipeline(self%msaa_air(k))
        end do
        do f = 1, UV_AXIS
            do e = 1, 2
                do d = 1, 2
                    do c = 1, 3
                        do b = 1, 2
                            do a = 1, 11
                                call drop_pipeline(self%msaa_materials(a, b, c, d, e, f))
                            end do
                        end do
                    end do
                end do
            end do
        end do
        do k = 1, self%uv_special_count
            call drop_pipeline(self%uv_specials(k)%msaa_pipeline)
            self%uv_specials(k)%msaa_tried = .false.
        end do
        ! Die Pipelines der Schablonenmasken gehören zur Zahl der Abtastungen.
        call release_stencil_pipelines(self, device)
        self%msaa_basic_tried = .false.
        self%msaa_air_tried = .false.
        self%msaa_material_tried = .false.

    contains

        subroutine drop_texture(texture)
            type(c_ptr), intent(inout) :: texture

            if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
            texture = c_null_ptr
        end subroutine drop_texture

        subroutine drop_pipeline(pipeline)
            type(c_ptr), intent(inout) :: pipeline

            if (c_associated(pipeline)) call sdl_release_gpu_graphics_pipeline(device, pipeline)
            pipeline = c_null_ptr
        end subroutine drop_pipeline
    end subroutine release_msaa

    module function begin_msaa_pass(self, command_buffer, clear_color, keep, stencil, compress_weight, load_color, &
            view) result(render_pass)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        real(c_float), intent(in) :: clear_color(3)
        logical, intent(in), optional :: keep, stencil
        real(c_float), intent(in), optional :: compress_weight
        ! Die Farbe laden statt löschen (Szene nach den Himmelsmodellen); Oberfläche und Tiefe beginnen leer.
        logical, intent(in), optional :: load_color
        type(view_resources), intent(in), optional :: view
        type(c_ptr) :: render_pass

        type(sdl_gpu_color_target_info) :: targets(3)
        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        logical :: preserve, with_stencil
        real(c_float) :: cleared(3), weight

        ! Eine Bühne hat eigene Ziele, beginnt durchsichtig (Alpha 0: was nichts deckt, bleibt leer, und das
        ! Auflösen mittelt die Deckung) und löst die Farbe linear auf. keep, stencil und load_color kann sie nicht;
        ! wer sie dennoch verlangt, hat einen Programmfehler, der nicht still übergangen wird.
        if (present(view)) then
            block
                character(len=:), allocatable :: refused
                logical :: wants(3)
                wants = .false.
                if (present(keep)) wants(1) = keep
                if (present(stencil)) wants(2) = stencil
                if (present(load_color)) wants(3) = load_color
                refused = stage_pass_refusal(wants(1), wants(2), wants(3))
                if (len(refused) > 0) then
                    print '(2a)', "begin_msaa_pass: Auf einer Bühne gibt es nicht:", refused
                    error stop "begin_msaa_pass: Angabe auf einer Bühne nicht möglich (Programmfehler)"
                end if
            end block
            targets(1)%texture = view%msaa_color
            targets(1)%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
            targets(1)%resolve_texture = view%scene_texture
            targets(2)%texture = view%msaa_surface
            targets(2)%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
            targets(2)%resolve_texture = view%settled_surface
            targets(3)%texture = view%msaa_depth_bits
            targets(3)%clear_color = sdl_fcolor(1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
            targets(3)%resolve_texture = view%settled_depth
            targets%load_op = SDL_GPU_LOADOP_CLEAR
            targets%store_op = SDL_GPU_STOREOP_RESOLVE
            depth_target%texture = view%msaa_depth
            depth_target%clear_depth = 1.0_c_float
            depth_target%load_op = SDL_GPU_LOADOP_CLEAR
            depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
            depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
            depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
            depth_target%clear_stencil = 0
            depth_target%cycle = .true._c_bool
            render_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 3_uint32, depth_target)
            return
        end if

        preserve = .false.
        if (present(keep)) preserve = keep
        with_stencil = .false.
        if (present(stencil)) with_stencil = stencil
        ! Himmel und Deckendes schreiben gestauchte helle Werte, der Abschluss entpackt sie wieder. Die Löschfarbe
        ! schreibt kein Shader; sie erfährt dieselbe Stauchung, sonst kommt ein heller Hintergrund entpackt heller
        ! heraus als ohne Mehrfachabtastung (0,9 statt 0,848).
        cleared = clear_color
        weight = 0.0_c_float
        if (present(compress_weight)) weight = compress_weight
        if (weight > 0.0_c_float) cleared = msaa_squeezed(clear_color, weight)

        targets(1)%texture = self%msaa_color
        targets(1)%clear_color = sdl_fcolor(cleared(1), cleared(2), cleared(3), 1.0_c_float)
        ! Leere Oberfläche wie ohne Mehrfachabtastung (alle Bits null: vier Halbzahlen null).
        targets(2)%texture = self%msaa_surface
        targets(2)%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        ! Tiefe 1 als Bits: SDL legt den Wert zum Löschen als Gleitkommazahl in den Speicher, ein Ganzzahlziel liest
        ! dieselben Bits, also genau floatBitsToUint(1.0) wie der Shader sie schriebe.
        targets(3)%texture = self%msaa_depth_bits
        targets(3)%clear_color = sdl_fcolor(1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        ! Auflöseziele nur, wenn dieser Durchgang selbst auflöst; sonst hätte er mehr Anhänge als die Durchgänge der
        ! Masken, und SDL legt dafür andere Framebuffer an.
        if (.not. preserve) then
            targets(1)%resolve_texture = self%msaa_packed
            targets(2)%resolve_texture = self%settled_surface
            targets(3)%resolve_texture = self%settled_depth
        end if
        targets%load_op = SDL_GPU_LOADOP_CLEAR
        if (present(load_color)) then
            if (load_color) targets(1)%load_op = SDL_GPU_LOADOP_LOAD
        end if
        ! Mit Masken bleibt der Durchgang bis nach ihren Durchgängen offen und wird erst am Ende aufgelöst.
        targets%store_op = SDL_GPU_STOREOP_RESOLVE
        if (preserve) targets%store_op = SDL_GPU_STOREOP_STORE
        depth_target%texture = self%msaa_depth
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
        if (preserve) depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%clear_stencil = 0
        if (with_stencil) then
            depth_target%stencil_load_op = SDL_GPU_LOADOP_CLEAR
            depth_target%stencil_store_op = SDL_GPU_STOREOP_STORE
        end if
        depth_target%cycle = .true._c_bool
        render_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 3_uint32, depth_target)
    end function begin_msaa_pass

    ! Durchgang einer Schablone mit mehreren Abtastungen. Die drei Farbziele und die Tiefe werden geladen (die
    ! Szene steht schon darin); die Schablone wird gelöscht oder von der vorigen Maske übernommen. resolve schreibt
    ! die Abtastungen am Ende des Durchgangs auf (nur der letzte Durchgang vor dem Abschluss).
    module function begin_msaa_mask_pass(self, command_buffer, clear) result(render_pass)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        logical, intent(in) :: clear
        type(c_ptr) :: render_pass

        type(sdl_gpu_color_target_info) :: targets(3)
        type(sdl_gpu_depth_stencil_target_info) :: depth_target

        ! Ohne Auflöseziele: Alle Durchgänge zwischen dem der Szene und dem Auflöse-Durchgang haben dieselbe Zahl
        ! von Anhängen (SDL legt Framebuffer je nach Durchgang an und stolpert sonst über die Auflöseziele).
        targets(1)%texture = self%msaa_color
        targets(1)%load_op = SDL_GPU_LOADOP_LOAD
        targets(1)%store_op = SDL_GPU_STOREOP_STORE
        targets(2)%texture = self%msaa_surface
        targets(2)%load_op = SDL_GPU_LOADOP_LOAD
        targets(2)%store_op = SDL_GPU_STOREOP_STORE
        targets(3)%texture = self%msaa_depth_bits
        targets(3)%load_op = SDL_GPU_LOADOP_LOAD
        targets(3)%store_op = SDL_GPU_STOREOP_STORE
        depth_target%texture = self%msaa_depth
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_LOAD
        ! Tiefe und Schablone müssen bis zum nächsten Durchgang stehen bleiben.
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_LOAD
        if (clear) depth_target%stencil_load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%stencil_store_op = SDL_GPU_STOREOP_STORE
        depth_target%clear_stencil = 0
        depth_target%cycle = .false._c_bool
        render_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 3_uint32, depth_target)
    end function begin_msaa_mask_pass

    ! Durchgang ohne Zeichnen, der die Abtastungen in ihre Ziele auflöst. Ohne Tiefenziel: Es wird nichts
    ! gezeichnet, und die Tiefe hat kein Auflöseziel.
    module function begin_msaa_resolve_pass(self, command_buffer) result(render_pass)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(c_ptr) :: render_pass

        type(sdl_gpu_color_target_info) :: targets(3)

        targets(1)%texture = self%msaa_color
        targets(1)%load_op = SDL_GPU_LOADOP_LOAD
        targets(1)%store_op = SDL_GPU_STOREOP_RESOLVE
        targets(1)%resolve_texture = self%msaa_packed
        targets(2)%texture = self%msaa_surface
        targets(2)%load_op = SDL_GPU_LOADOP_LOAD
        targets(2)%store_op = SDL_GPU_STOREOP_RESOLVE
        targets(2)%resolve_texture = self%settled_surface
        targets(3)%texture = self%msaa_depth_bits
        targets(3)%load_op = SDL_GPU_LOADOP_LOAD
        targets(3)%store_op = SDL_GPU_STOREOP_RESOLVE
        targets(3)%resolve_texture = self%settled_depth
        render_pass = begin_render_pass(command_buffer, targets(1), 3_uint32, c_null_ptr)
    end function begin_msaa_resolve_pass

    module function settle_samples(self, command_buffer, render_pass, copy_depth, view) result(next_pass)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer, render_pass
        logical, intent(in), optional :: copy_depth
        type(view_resources), intent(in), optional :: view
        type(c_ptr) :: next_pass

        type(sdl_gpu_color_target_info) :: targets(2)
        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(sdl_gpu_texture_sampler_binding) :: packed(1)
        type(c_ptr) :: pass, bits(2), scene_target, surface_target, depth_texture
        type(view_resources) :: copy_view
        logical :: with_copy, plain

        call sdl_end_gpu_render_pass(render_pass)

        ! Eine Bühne bringt ihre eigenen Ziele mit und löst linear auf (kein Entpacken).
        if (present(view)) then
            scene_target = view%scene_texture
            surface_target = view%surface_texture
            depth_texture = view%depth_texture
            bits = [view%settled_surface, view%settled_depth]
            plain = .true.
        else
            scene_target = self%scene_texture
            surface_target = self%surface_texture
            depth_texture = self%depth_texture
            bits = [self%settled_surface, self%settled_depth]
            plain = .false.
        end if

        ! Oberfläche und Tiefe aus den aufgelösten Ganzzahlzielen in ihre gewöhnlichen Ziele, jeder Bildpunkt; mit
        ! Kompression davor die entpackte Farbe nach scene_texture.
        targets(1)%texture = surface_target
        targets(1)%load_op = SDL_GPU_LOADOP_DONT_CARE
        targets(1)%store_op = SDL_GPU_STOREOP_STORE
        targets(2) = targets(1)
        if (.not. plain) targets(1)%texture = scene_target
        depth_target%texture = depth_texture
        depth_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%cycle = .true._c_bool
        if (plain) then
            pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 1_uint32, depth_target)
            call sdl_bind_gpu_graphics_pipeline(pass, self%msaa_settle_pipeline)
        else
            pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 2_uint32, depth_target)
            call sdl_bind_gpu_graphics_pipeline(pass, self%msaa_unpack_pipeline)
            packed(1)%texture = self%msaa_packed
            packed(1)%sampler = self%sampler
            call bind_fragment_samplers(pass, 0_uint32, packed, 1_uint32)
        end if
        call bind_fragment_storage_textures(pass, 0_uint32, bits, 2_uint32)
        call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
        call sdl_end_gpu_render_pass(pass)

        ! Die aufgelöste Tiefe vor dem Durchscheinenden in ihre Kopie; zwischen den Durchgängen, weil sie hier
        ! gelesen und im nächsten Durchgang als Tiefenziel steht.
        with_copy = .false.
        if (present(copy_depth)) with_copy = copy_depth
        if (with_copy) then
            if (present(view)) then
                call copy_scene_depth(self, command_buffer, view, 2, view%depth_texture)
            else
                copy_view%depth_width = self%depth_width
                copy_view%depth_height = self%depth_height
                call copy_scene_depth(self, command_buffer, copy_view, 1, self%depth_texture)
            end if
        end if

        ! Durchsichtiges und Partikel mit einer Abtastung über das Aufgelöste, mit dessen Tiefe.
        targets(1)%texture = scene_target
        targets(1)%load_op = SDL_GPU_LOADOP_LOAD
        targets(2)%texture = surface_target
        targets(2)%load_op = SDL_GPU_LOADOP_LOAD
        targets(2)%store_op = SDL_GPU_STOREOP_STORE
        depth_target%load_op = SDL_GPU_LOADOP_LOAD
        depth_target%cycle = .false._c_bool
        next_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 2_uint32, depth_target)
    end function settle_samples

    module function stage_samples(self, samples) result(granted)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: samples
        integer :: granted

        character(len=:), allocatable :: reason

        granted = 1
        if (samples /= 4) return
        if (.not. self%stage_msaa%checked) then
            self%stage_msaa%checked = .true.
            reason = multisampling_refusal(self%device, self%depth_format, 4)
            self%stage_msaa%able = len(reason) == 0
            if (.not. self%stage_msaa%able) &
                print '(3a)', "Bühne: 4 Abtastungen abgelehnt (", reason, "); es bleibt bei einer."
        end if
        if (.not. self%stage_msaa%able) return
        ! Der Abschluss der Abtastungen hängt an keiner Zahl; ohne Mehrfachabtastung im Hauptbild entsteht er hier.
        if (.not. c_associated(self%msaa_settle_pipeline)) then
            self%msaa_settle_pipeline = create_screen_pipeline(self%device, "build/shaders/msaa_settle.frag.spv", &
                SCENE_FORMAT, self%depth_format, samplers=0, uniform_buffers=0, storage_textures=2, writes_depth=.true.)
            if (.not. c_associated(self%msaa_settle_pipeline)) then
                print '(2a)', "Bühne: Abschluss der Abtastungen nicht anlegbar; es bleibt bei einer: ", sdl_get_error()
                self%stage_msaa%able = .false.
                return
            end if
        end if
        granted = 4
    end function stage_samples

    module subroutine swap_stage_msaa(self)
        class(scene_renderer), intent(inout) :: self

        type(c_ptr) :: held3(3), held(11, 2, 3, 2, 2, UV_AXIS)
        logical :: tried3(3), tried(11, 2, 3, 2, 2, UV_AXIS), flag
        type(c_ptr) :: pipeline
        integer :: count, k

        associate (store => self%stage_msaa)
            count = store%samples
            store%samples = self%target_samples
            self%target_samples = count
            held3 = self%msaa_basic
            self%msaa_basic = store%basic
            store%basic = held3
            tried3 = self%msaa_basic_tried
            self%msaa_basic_tried = store%basic_tried
            store%basic_tried = tried3
            held3 = self%msaa_air
            self%msaa_air = store%air
            store%air = held3
            tried3 = self%msaa_air_tried
            self%msaa_air_tried = store%air_tried
            store%air_tried = tried3
            held = self%msaa_materials
            self%msaa_materials = store%materials
            store%materials = held
            tried = self%msaa_material_tried
            self%msaa_material_tried = store%material_tried
            store%material_tried = tried
        end associate
        do k = 1, self%uv_special_count
            pipeline = self%uv_specials(k)%msaa_pipeline
            self%uv_specials(k)%msaa_pipeline = self%uv_specials(k)%stage_pipeline
            self%uv_specials(k)%stage_pipeline = pipeline
            flag = self%uv_specials(k)%msaa_tried
            self%uv_specials(k)%msaa_tried = self%uv_specials(k)%stage_tried
            self%uv_specials(k)%stage_tried = flag
        end do
    end subroutine swap_stage_msaa

    module subroutine release_stage_msaa(self, device)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        integer :: k, a, b, c, d, e, f

        associate (store => self%stage_msaa)
            do k = 1, 3
                call drop(store%basic(k))
                call drop(store%air(k))
            end do
            do f = 1, UV_AXIS
                do e = 1, 2
                    do d = 1, 2
                        do c = 1, 3
                            do b = 1, 2
                                do a = 1, 11
                                    call drop(store%materials(a, b, c, d, e, f))
                                end do
                            end do
                        end do
                    end do
                end do
            end do
        end associate
        self%stage_msaa = stage_msaa_pipelines()
        do k = 1, self%uv_special_count
            call drop(self%uv_specials(k)%stage_pipeline)
            self%uv_specials(k)%stage_tried = .false.
        end do

    contains

        subroutine drop(pipeline)
            type(c_ptr), intent(inout) :: pipeline

            if (c_associated(pipeline)) call sdl_release_gpu_graphics_pipeline(device, pipeline)
            pipeline = c_null_ptr
        end subroutine drop
    end subroutine release_stage_msaa

    ! Deckend ohne (1) und mit Haut (2), Himmel (3), beim ersten Gebrauch angelegt.
    function msaa_basic_of(self, which) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: which
        type(c_ptr) :: pipeline

        if (.not. self%msaa_basic_tried(which)) then
            self%msaa_basic_tried(which) = .true.
            select case (which)
            case (1, 2)
                self%msaa_basic(which) = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                                                         blended=.false., skinned=which == 2, samples=self%target_samples, &
                                                         coverage=.true.)
            case (3)
                self%msaa_basic(which) = create_screen_pipeline(self%device, sky_file("sky"), SCENE_FORMAT, &
                    self%depth_format, samplers=0, untouched_format=SCENE_FORMAT, samples=self%target_samples)
            end select
            if (.not. c_associated(self%msaa_basic(which))) call report_missing("Szene")
        end if
        pipeline = self%msaa_basic(which)
    end function msaa_basic_of

    module function msaa_sky_of(self, which) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: which
        type(c_ptr) :: pipeline

        integer :: slot

        select case (which)
        case (1)
            pipeline = msaa_basic_of(self, 3)
        case default
            slot = 3
            if (.not. self%msaa_air_tried(slot)) then
                self%msaa_air_tried(slot) = .true.
                self%msaa_air(slot) = create_screen_pipeline(self%device, sky_file("atmosphere_sky"), &
                    SCENE_FORMAT, self%depth_format, samplers=4, uniform_buffers=2, storage_buffers=1, &
                    untouched_format=SCENE_FORMAT, samples=self%target_samples)
                if (.not. c_associated(self%msaa_air(slot))) call report_missing("Himmel der Atmosphäre")
            end if
            pipeline = self%msaa_air(slot)
        end select
    end function msaa_sky_of

    module function msaa_pipeline_of(self, batch, use_air) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        type(draw_batch), intent(in) :: batch
        logical, intent(in) :: use_air
        type(c_ptr) :: pipeline

        logical :: use_maps, programmed, parallax
        integer :: slot, air_index, tangent_index, map_index, emission_index, uv_index

        pipeline = c_null_ptr
        air_index = merge(2, 1, use_air)
        use_maps = batch%specular_mapped .or. batch%specular_color_mapped
        programmed = uv_programmed(batch)
        parallax = parallax_active(batch)
        if (.not. (use_maps .or. batch%mesh%tangented .or. batch%emissive_mapped .or. batch%mesh%uv_maps &
                   .or. programmed .or. parallax .or. (batch%skinned .and. batch%mesh%weighted_skin_normals))) then
            ! Die gewöhnlichen Aufträge: deckend ohne oder mit Haut, mit Atmosphäre deren Fassung.
            if (use_air) then
                slot = merge(2, 1, batch%skinned)
                if (.not. self%msaa_air_tried(slot)) then
                    self%msaa_air_tried(slot) = .true.
                    self%msaa_air(slot) = create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                        .false., batch%skinned, atmosphere=.true., samples=self%target_samples, coverage=.true.)
                    if (.not. c_associated(self%msaa_air(slot))) call report_missing("Atmosphäre")
                end if
                pipeline = self%msaa_air(slot)
            else
                pipeline = msaa_basic_of(self, merge(2, 1, batch%skinned))
            end if
            return
        end if
        ! UV-Programme: die spezialisierte Fassung, sonst der Interpreter wie ohne Mehrfachabtastung.
        if (programmed) then
            pipeline = uv_special_msaa(self, batch, use_air)
            if (c_associated(pipeline)) return
        end if
        slot = material_slot_of(batch)
        tangent_index = tangent_slot(batch%mesh)
        map_index = merge(2, 1, use_maps)
        emission_index = merge(2, 1, batch%emissive_mapped)
        uv_index = merge(2, 1, batch%mesh%uv_maps)
        if (programmed) uv_index = program_pipeline_index(batch, .false.)
        if (parallax) uv_index = 4
        if (.not. self%msaa_material_tried(slot, air_index, tangent_index, map_index, emission_index, uv_index)) then
            self%msaa_material_tried(slot, air_index, tangent_index, map_index, emission_index, uv_index) = .true.
            self%msaa_materials(slot, air_index, tangent_index, map_index, emission_index, uv_index) = &
                create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, .false., batch%skinned, &
                    atmosphere=use_air, multiply=slot == 7 .or. slot == 11, tangents=batch%mesh%tangented, &
                    specular_maps=use_maps, emissive_map=batch%emissive_mapped, &
                    interpolated_handedness=batch%mesh%tangent_interpolated, map_uvs=batch%mesh%uv_maps, &
                    uv_programs=programmed, parallax=parallax, weighted_skin_normals=batch%mesh%weighted_skin_normals, &
                    uv_level=program_level(uv_index), samples=self%target_samples, coverage=.true.)
            if (.not. c_associated(self%msaa_materials(slot, air_index, tangent_index, map_index, emission_index, &
                                                       uv_index))) call report_missing("erweiterte glTF-Materialien")
        end if
        pipeline = self%msaa_materials(slot, air_index, tangent_index, map_index, emission_index, uv_index)
    end function msaa_pipeline_of

    ! Der Shader eines Himmels im Durchgang mit mehreren Abtastungen: die Fassung name_msaa mit Kompression heller
    ! Werte (build.sh, -DMSAA_COMPRESS).
    function sky_file(name) result(path)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: path

        path = "build/shaders/" // name // "_msaa.frag.spv"
    end function sky_file

    ! Eine Zeile je fehlender Fassung; betroffene Aufträge entfallen wie ohne Pipeline.
    subroutine report_missing(what)
        character(len=*), intent(in) :: what

        print '(3a)', "Mehrfachabtastung: Pipeline (", what, ") fehlt; betroffene Aufträge entfallen."
    end subroutine report_missing

    ! Stauchung der Löschfarbe wie msaa_compress.glsl auf der CPU: x = Gewicht · größter Kanal, c' = c · f(x)/x
    ! mit der Schulter der neutralen Tonwertkurve, ab 4 als Gerade. Was nicht heller als 0,76 ist, bleibt Bit für Bit.
    pure function msaa_squeezed(color, weight) result(squeezed)
        real(c_float), intent(in) :: color(3), weight
        real(c_float) :: squeezed(3)

        real(c_float), parameter :: TOE = 0.76_c_float, SHOULDER = 0.24_c_float, KNEE = 4.0_c_float
        real(c_float) :: x, shoulder2, lift, bend, rise

        shoulder2 = SHOULDER * SHOULDER
        lift = SHOULDER - TOE
        x = weight * max(max(color(1), color(2)), max(color(3), 0.0_c_float))
        squeezed = color
        if (x <= TOE) return
        if (x <= KNEE) then
            squeezed = color * ((1.0_c_float - shoulder2 / (x + lift)) / x)
        else
            bend = 1.0_c_float - shoulder2 / (KNEE + lift)
            rise = shoulder2 / ((KNEE + lift) * (KNEE + lift))
            squeezed = color * ((bend + rise * (x - KNEE)) / x)
        end if
    end function msaa_squeezed

end submodule renderer_msaa
