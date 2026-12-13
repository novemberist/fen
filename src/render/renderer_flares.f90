! Gezielte Flares im Renderer: Das Hauptbild und Fotos projizieren die Quellen des Auftrags auf der CPU (flares.f90),
! ein kleiner Durchgang misst danach je Quelle gegen die fertige Tiefe der Szene, wie viel von ihr zu sehen ist
! (shaders/flare_visibility.frag, 32 × 1 Punkte), und die Elemente gehen als Liste an den Abschluss (post.f90), der sie
! mit dieser Sichtbarkeit zeichnet. Kein Verlauf und kein Rücklesen: Das Bild der Sichtbarkeit wird in jedem Bild neu
! geschrieben, ein Foto ändert nichts für die folgenden. Die Nebenansicht zeichnet keine Flares. Mit Dauerblendung
! gehen dazu die sichtbaren Quellen als Richtungen mit ihrer Energie an den Abschluss, der um jede einen Schleier
! zeichnet (shaders/glare.frag).
submodule (renderer) renderer_flares
    use :: flares, only: flare_projection, project_flare, place_element, element_amplitude, glare_direction, MAX_FLARES, &
        PLACE_SUN, SUN_DISC_RADIUS
    implicit none

    ! Uniform-Block Flares in shaders/flare_visibility.frag (std140).
    type, bind(C) :: visibility_uniforms
        real(c_float) :: settings(4)
        real(c_float) :: place(4, MAX_FLARES)
        real(c_float) :: extent(4, MAX_FLARES)
    end type visibility_uniforms

    ! Vorhalt beim Vergleich mit der Tiefe: zwei Stufen eines Tiefenformats nahe 1 (2^−23) fest und 2^−22 der Tiefe
    ! dazu. Mehr nicht: Die eigene Leuchtfläche deckt schon der Radius der Quelle (Tiefe ihrer Vorderseite), und ein
    ! größerer Vorhalt ließe eine Wand dicht vor der Quelle durchscheinen.
    real(c_float), parameter :: DEPTH_STEPS = 1.1920929e-7_c_float, DEPTH_SHARE = 2.3841858e-7_c_float

contains

    module subroutine prepare_flares(self, command_buffer, scene, camera, view_projection, aspect, depth_texture, &
                                     depth_height, lighting, air_parameters, use_air, settings)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, depth_texture
        type(frame_scene), intent(in) :: scene
        type(camera_view), intent(in) :: camera
        real(c_float), intent(in) :: view_projection(4, 4), aspect
        integer, intent(in) :: depth_height
        type(lighting_uniforms), intent(in), target :: lighting
        type(atmosphere_uniforms), intent(in), target :: air_parameters
        logical, intent(in) :: use_air
        type(post_settings), intent(inout) :: settings

        type(flare_projection) :: seen(MAX_FLARES)
        type(visibility_uniforms), target :: block
        type(sdl_gpu_color_target_info) :: color_target
        type(sdl_gpu_texture_sampler_binding) :: bindings(1)
        type(c_ptr) :: pass
        real(c_float) :: tangent, sun_radius, sun_color(3), sun(3), center(2), half(2), amplitude(3), energy(3)
        integer :: k, e, drawn, sky_kind, veiled
        logical :: any_shown

        settings%flare_count = 0
        settings%glare_count = 0
        if (self%flare_visibility_failed) return
        tangent = tan(0.5_c_float * camera%fov_y)
        sun = normalize(scene%lights%sun_direction)
        if (use_air) then
            sun_radius = SUN_DISC_RADIUS
            sun_color = scene%lights%atmosphere_sun_color
        else
            sun_radius = 0.5_c_float * scene%lights%sky_sun_size
            sun_color = scene%lights%sun_color
        end if
        any_shown = .false.
        do k = 1, scene%flares%count
            seen(k) = project_flare(scene%flares, k, view_projection, camera%eye, sun, sun_radius, sun_color, tangent, &
                                    depth_height, camera%near)
            any_shown = any_shown .or. seen(k)%shown
        end do
        if (.not. any_shown) return
        if (.not. ensure_flare_visibility(self)) return

        ! Himmel, wie draw_scene ihn gezeichnet hat: 0 keiner, 1 der ohne Atmosphäre, 2 die Atmosphäre.
        sky_kind = 0
        if (scene%lights%sky) sky_kind = merge(2, 1, use_air)
        block%settings = [real(scene%flares%count, c_float), DEPTH_STEPS, DEPTH_SHARE, real(sky_kind, c_float)]
        block%place = 0.0_c_float
        block%extent = 0.0_c_float
        do k = 1, scene%flares%count
            if (.not. seen(k)%shown) cycle
            block%place(:, k) = [seen(k)%ndc, seen(k)%depth, merge(2.0_c_float, 1.0_c_float, &
                                                                  scene%flares%place(k) == PLACE_SUN)]
            block%extent(:, k) = [seen(k)%pixels, seen(k)%window, 0.0_c_float, 0.0_c_float]
        end do
        color_target%texture = self%flare_visibility
        color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        color_target%store_op = SDL_GPU_STOREOP_STORE
        bindings(1)%texture = depth_texture
        bindings(1)%sampler = self%exact_sampler
        pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
        call sdl_bind_gpu_graphics_pipeline(pass, self%flare_visibility_pipeline)
        call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
        call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), int(c_sizeof(lighting), uint32))
        call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(air_parameters), &
                                                int(c_sizeof(air_parameters), uint32))
        call sdl_push_gpu_fragment_uniform_data(command_buffer, 2_uint32, c_loc(block), int(c_sizeof(block), uint32))
        call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
        call sdl_end_gpu_render_pass(pass)

        ! Die Elemente in der Folge der Quellen und ihrer Profile; Helligkeit nach manueller Belichtung wie die Auswahl
        ! des Leuchtens (Automatik und EV wendet die Tonwertkurve an).
        drawn = 0
        do k = 1, scene%flares%count
            if (.not. seen(k)%shown) cycle
            do e = 1, scene%flares%elements(k)
                associate (element => scene%flares%element(e, k))
                    call place_element(element, seen(k)%ndc, aspect, center, half)
                    amplitude = element_amplitude(element%kind, element%color * element%strength * seen(k)%color &
                                                  * settings%exposure, 0.5_c_float * [element%size * element%aspect, &
                                                                                      element%size])
                    if (all(amplitude <= 0.0_c_float)) cycle
                    drawn = drawn + 1
                    settings%flare_elements(:, 1, drawn) = [center, half]
                    settings%flare_elements(:, 2, drawn) = [amplitude, real(element%kind + 8 * (k - 1), c_float)]
                end associate
            end do
        end do
        settings%flare_count = drawn

        ! Dauerblendung: je sichtbare Quelle ihre Richtung im Raum der Kamera und ihre Energie (Farbe mal Stärke mal
        ! Kegel, Stärke des Schleiers, Abnahme mit dem Abstand zur Lampe, manuelle Belichtung wie die Elemente).
        veiled = 0
        if (scene%flares%glare > 0.0_c_float) then
            settings%glare_tangents = [tangent * aspect, tangent]
            do k = 1, scene%flares%count
                if (.not. seen(k)%shown) cycle
                energy = seen(k)%color * (scene%flares%glare * seen(k)%reach * settings%exposure)
                if (all(energy <= 0.0_c_float)) cycle
                veiled = veiled + 1
                settings%glare_sources(:, 1, veiled) = [glare_direction(seen(k)%ndc, settings%glare_tangents), &
                                                        real(k - 1, c_float)]
                settings%glare_sources(:, 2, veiled) = [energy, 0.0_c_float]
            end do
        end if
        settings%glare_count = veiled
        settings%flare_visibility = self%flare_visibility
        settings%flare_sampler = self%exact_sampler
    end subroutine prepare_flares

    ! Bild und Durchgang der Sichtbarkeit beim ersten Bedarf; scheitert es, eine Zeile und bis destroy keine Flares.
    function ensure_flare_visibility(self) result(ok)
        class(scene_renderer), intent(inout) :: self
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info

        ok = c_associated(self%flare_visibility) .and. c_associated(self%flare_visibility_pipeline)
        if (ok) return
        if (.not. c_associated(self%flare_visibility)) then
            info%type = SDL_GPU_TEXTURETYPE_2D
            info%format = SDL_GPU_TEXTUREFORMAT_R16_FLOAT
            info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
            info%width = int(MAX_FLARES, uint32)
            info%height = 1_uint32
            info%layer_count_or_depth = 1
            info%num_levels = 1
            self%flare_visibility = sdl_create_gpu_texture(self%device, info)
        end if
        if (.not. c_associated(self%flare_visibility_pipeline)) &
            self%flare_visibility_pipeline = create_screen_pipeline(self%device, "build/shaders/flare_visibility.frag.spv", &
                                                                    SDL_GPU_TEXTUREFORMAT_R16_FLOAT, self%depth_format, &
                                                                    samplers=1, with_depth=.false., uniform_buffers=3)
        ok = c_associated(self%flare_visibility) .and. c_associated(self%flare_visibility_pipeline)
        if (.not. ok) then
            print '(2a)', "Gezielte Flares nicht verfügbar, Bild ohne Flares: Sichtbarkeit nicht angelegt: ", sdl_get_error()
            self%flare_visibility_failed = .true.
        end if
    end function ensure_flare_visibility

    module subroutine release_flares(self, device)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        if (c_associated(self%flare_visibility)) call sdl_release_gpu_texture(device, self%flare_visibility)
        if (c_associated(self%flare_visibility_pipeline)) &
            call sdl_release_gpu_graphics_pipeline(device, self%flare_visibility_pipeline)
        self%flare_visibility = c_null_ptr
        self%flare_visibility_pipeline = c_null_ptr
        self%flare_visibility_failed = .false.
    end subroutine release_flares

end submodule renderer_flares
