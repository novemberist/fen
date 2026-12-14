! Vorbereiten eines Bildes vor dem Holen der Swapchain-Textur (draw): legt die Pipelines an, die das Bild sonst erst
! beim Zeichnen anlegte, über dieselben Auswahlfunktionen in derselben Reihenfolge wie draw (Oberfläche, Schatten der
! Masken, Nebenansichten, Szene oder Ansichtsrechtecke, Abschluss). draw findet sie danach nur noch; dauert das Anlegen,
! zeichnet dazwischen der Ladehinweis (load_hint.f90). Wo eine Entscheidung erst im Bild fällt (ein Ziel lässt sich
! nicht anlegen, Flares), entsteht höchstens eine Pipeline zu viel oder eine im Bild; die Bilder bleiben gleich.
submodule (renderer) renderer_prepare
    implicit none

contains

    module subroutine prepare_frame(self, camera, scene, overlay, secondary)
        class(scene_renderer), intent(inout) :: self
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        type(text_layer), intent(inout) :: overlay
        type(secondary_ref), intent(in), optional :: secondary(:)

        type(frame_scene) :: view_scene
        logical :: ok, swapped, staged
        integer :: k, i

        ! Wie ensure_depth_texture vor den Nebenansichten: die Pipelines auf die gewünschte Zahl von Abtastungen.
        if (c_associated(self%device)) call prepare_msaa(self)
        ! Eine Bühne mischt ihren Kasten vormultipliziert (draw_views); deren Mischarten schon jetzt, ohne den Zustand
        ! der Textschicht vorzuziehen.
        staged = .false.
        if (present(secondary)) then
            do k = 1, min(size(secondary), MAX_VIEWS)
                if (associated(secondary(k)%request)) staged = staged .or. secondary(k)%request%stage
            end do
        end if
        call overlay%prepare_pipelines(staged)
        call prepare_shadows(self, scene)
        if (present(secondary)) then
            do k = 1, min(size(secondary), MAX_VIEWS)
                if (.not. associated(secondary(k)%request)) cycle
                associate (request => secondary(k)%request)
                    ! Wie draw_views: Wechselt die Größe, löst die Textschicht vorher den alten Zeiger.
                    if (request%width /= self%secondaries(k)%depth_width .or. &
                        request%height /= self%secondaries(k)%depth_height) call overlay%set_view_image(k, c_null_ptr)
                    if (.not. c_associated(self%device)) cycle
                    if (.not. setup_secondary(self, request, k, ok, quiet=.true.)) cycle
                    view_scene = secondary_scene(request)
                    swapped = secondary_swapped(self, view_scene, k)
                    if (swapped) call swap_stage_msaa(self)
                    call prepare_scene(self, request%camera, view_scene, self%secondaries(k))
                    if (swapped) call swap_stage_msaa(self)
                end associate
            end do
        end if
        if (self%viewport_active) then
            if (all(self%viewport_rect(3:4) > 0.0_c_float)) then
                call prepare_scene(self, camera, scene)
                call prepare_post(self, camera, scene)
            end if
            do i = 1, 3
                if (.not. self%viewport_enabled(i)) cycle
                call prepare_shadows(self, self%viewport_scenes(i))
                call prepare_scene(self, self%viewport_cameras(i), self%viewport_scenes(i))
                call prepare_post(self, self%viewport_cameras(i), self%viewport_scenes(i))
            end do
        else
            call prepare_scene(self, camera, scene)
            call prepare_post(self, camera, scene)
        end if
    end subroutine prepare_frame

    ! Schattenpipelines der Materialmasken, wie draw_shadow_map sie verlangt.
    subroutine prepare_shadows(self, scene)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene

        type(c_ptr), allocatable :: specials(:)

        if (.not. scene%shadows .or. .not. associated(scene%shadow_batches)) return
        if (size(scene%order) == 0 .or. size(scene%transforms, 3) == 0) return
        if (.not. any(scene%shadow_batches%uv_program(9) /= 0)) return
        call shadow_mask_pipelines(self, scene, specials)
    end subroutine prepare_shadows

    ! Die Pipelines, die draw_scene für diese Szene beim ersten Gebrauch anlegte; resources wie dort (Nebenansicht).
    subroutine prepare_scene(self, camera, scene, resources)
        class(scene_renderer), intent(inout) :: self
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        type(view_resources), intent(in), optional :: resources

        type(view_resources) :: view
        type(c_ptr) :: pipeline
        logical :: secondary, msaa, stage_msaa, masks, depth_copy, use_air, probes_on, ok
        integer :: i, sample_count, reflect_variant

        secondary = present(resources)
        if (secondary) then
            view = resources
        else
            view = main_resources(self)
        end if
        ! Die Ziele der Mehrfachabtastung des Hauptbildes entstehen erst im Bild (ensure_depth_texture); die Zahl hat
        ! prepare_msaa schon gesetzt.
        msaa = .not. secondary .and. self%target_samples > 1
        masks = scene%stencil_active .and. self%stencil_on .and. self%depth_format == self%stencil_depth_format
        stage_msaa = .false.
        if (secondary) stage_msaa = view%stage .and. view%samples > 1 .and. c_associated(view%msaa_color) .and. .not. masks
        if (stage_msaa) msaa = .true.
        sample_count = 1
        if (msaa) sample_count = self%target_samples
        if (stage_msaa) sample_count = view%samples
        depth_copy = .false.
        do i = 1, size(scene%batches)
            if (scene_depth_active(scene%batches(i)) .and. scene%batches(i)%stencil_mask == 0) then
                depth_copy = .true.
                exit
            end if
        end do
        use_air = .false.
        if (scene%lights%atmosphere .and. .not. camera%ortho) &
            call self%air%prepare_resources(self%device, SCENE_FORMAT, self%depth_format, merge(2, 1, secondary), use_air)

        call prepare_uv_specials(self, scene, use_air, depth_copy)
        do i = 1, size(scene%batches)
            call batch_material_pipeline(self, scene, scene%batches(i), use_air, depth_copy, msaa)
        end do
        if (associated(scene%decal_groups) .and. scene%decal_count > 0 .and. .not. camera%ortho) &
            call prepare_decal_pipelines(self, scene, use_air, .not. view%stage)
        if (msaa) then
            if (use_air .and. scene%lights%sky) then
                pipeline = msaa_sky_of(self, 2)
            else if (scene%lights%sky .and. .not. view%stage .and. c_associated(self%sky_pipeline)) then
                pipeline = msaa_sky_of(self, 1)
            end if
        end if
        if (size(scene%order) > 0 .and. size(scene%transforms, 3) > 0) then
            do i = 1, size(scene%batches)
                associate (batch => scene%batches(i))
                    if (.not. camera_drawable(batch, view%instance_capacity)) cycle
                    ! Volumen und geprüfte Beiträge nur in den Durchgängen der benutzten Masken.
                    if (batch%stencil_volume > 0) then
                        if (mask_drawn(batch%stencil_volume)) then
                            pipeline = stencil_volume_of(self, batch, sample_count, .true.)
                            pipeline = stencil_volume_of(self, batch, sample_count, .false.)
                        end if
                        cycle
                    end if
                    if (batch%stencil_mask > 0) then
                        if (mask_drawn(batch%stencil_mask) .and. .not. batch%view_model .and. .not. batch%sky_model) &
                            pipeline = gate_pipeline(self, batch, use_air, sample_count)
                        cycle
                    end if
                    ! Mehrfachabtastung: Deckendes (Szene und Himmelsmodelle) mit der Fassung dafür.
                    if (msaa .and. .not. batch%transparent .and. .not. batch%view_model) &
                        pipeline = msaa_pipeline_of(self, batch, use_air)
                end associate
            end do
        end if
        if (.not. secondary) call prepare_world_text_pipelines(self, scene, use_air)
        if (.not. secondary .and. scene%ribbon_count > 0 .and. associated(scene%ribbon_data)) ok = ensure_ribbon_resources(self)
        if ((scene%lights%reflection_strength > 0.0_c_float .or. (c_associated(self%probe_array) .and. .not. secondary)) &
            .and. .not. camera%ortho) then
            pipeline = self%reflect_pipeline
            reflect_variant = 0
            if (scene%lights%reflection_refine) reflect_variant = 1
            probes_on = c_associated(self%probe_array) .and. .not. secondary
            if (probes_on) probes_on = c_associated(scene%probe_field_texture)
            if (probes_on) reflect_variant = reflect_variant + 2
            if (reflect_variant > 0) pipeline = reflect_variant_pipeline(self, reflect_variant, 3 + merge(2, 0, probes_on))
            if (c_associated(pipeline) .and. probes_on) call ensure_probe_apply(self)
        end if

    contains

        ! Ob die Maske mask in diesem Bild ihren Durchgang hat.
        logical function mask_drawn(mask) result(drawn)
            integer, intent(in) :: mask

            drawn = .false.
            if (.not. masks .or. mask < 1 .or. mask > MAX_STENCIL_MASKS) return
            drawn = scene%stencil_mask_used(mask)
        end function mask_drawn
    end subroutine prepare_scene

    ! Pipelines des Abschlusses (und der Verdeckung) eines Bildes mit Szene und Kamera, wie draw und draw_scene.
    subroutine prepare_post(self, camera, scene)
        class(scene_renderer), intent(inout) :: self
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene

        logical :: vision_in_window, scaled

        ! Wie draw: Mit Szenenrechteck und Farbfilter samt Oberfläche filtert der Fensterdurchgang.
        vision_in_window = self%viewport_active .and. scene%color_vision > 0 .and. scene%color_vision_ui .and. &
                           scene%color_vision_strength > 0.0_c_float
        ! Kleiner als das Ziel gerechnete Szene (Pixelansicht, Anteil, feste Zeilenzahl): Tiefe in Zielgröße.
        scaled = self%scene_pixels(3) > 0 .or. self%scene_share < 1.0_c_float .or. self%scene_lines > 0
        call self%effects%prepare_pipelines(post_settings_of(self, camera, scene, vision_in_window), vision_in_window, &
                                            scaled)
    end subroutine prepare_post

end submodule renderer_prepare
