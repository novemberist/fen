! Bildschirmfoto: zeichnet die Szene in eine eigene Textur und speichert sie als PNG. Teil des Renderers, nur der
! Übersicht wegen in einer eigenen Datei.
submodule (renderer) renderer_screenshot
    use :: images, only: save_png_atomic
    implicit none

contains

    ! Zeichnet dieselbe Szene in eine Textur der Größe width x height und speichert sie als PNG, als Standbild,
    ! das nichts fortschreibt (siehe die Schnittstelle in renderer.f90).
    module function screenshot(self, window, camera, scene, clear_color, overlay, width, height, path, secondary, &
                               full_frame) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(inout) :: overlay
        integer, intent(in) :: width, height
        character(len=*), intent(in) :: path
        type(secondary_ref), intent(in), optional :: secondary(:)
        logical, intent(in), optional :: full_frame
        logical :: ok

        type(sdl_gpu_texture_create_info) :: texture_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(c_ptr) :: device, color_texture, transfer_buffer, command_buffer, mapped_address, surface
        integer(c_int8_t), pointer :: downloaded(:, :, :)
        integer(c_int8_t), allocatable, target :: pixels(:, :, :)
        character(len=256) :: photo_message
        logical :: whole_photo

        ok = .false.
        photo_message = ""
        ! Ein Foto braucht dieselbe Tiefe wie das Bild; beim ersten Mal mit Maske entsteht sie mit Schablone.
        call self%ensure_stencil(window)
        call self%ensure_point_atlas(window, scene)
        device = window%gpu_device()
        if (.not. any(self%color_format == [BLUE_FIRST_FORMATS, RED_FIRST_FORMATS])) then
            print '(a, i0)', "Bildschirmfoto: nicht unterstütztes Farbformat ", self%color_format
            return
        end if

        ! Gleiches Format wie die Swapchain, damit dieselbe Pipeline passt. SAMPLER zusätzlich, damit draw_viewport
        ! das fertige Bild des Rechtecks hineinkopieren kann.
        texture_info%type = SDL_GPU_TEXTURETYPE_2D
        texture_info%format = self%color_format
        texture_info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
        texture_info%width = int(width, uint32)
        texture_info%height = int(height, uint32)
        texture_info%layer_count_or_depth = 1
        texture_info%num_levels = 1
        color_texture = sdl_create_gpu_texture(device, texture_info)

        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(CHANNELS * width * height, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)

        if (c_associated(color_texture) .and. c_associated(transfer_buffer)) then
            ! Mit Rechteck legt draw_viewport die Zwischenbilder in dessen Größe an. Ein Bild
            ! der Szene allein zeichnet bildfüllend und braucht die Tiefe dieser Größe. Dafür tauscht es eigene
            ! kleine Ziele ein (photo_set): Die Ziele der Hauptansicht bleiben in ihrer Größe und werden nicht je
            ! Kleinbild freigegeben und neu angelegt. Danach tauscht der Weg sie wieder zurück.
            whole_photo = present(full_frame)
            if (whole_photo) whole_photo = full_frame
            ok = .true.
            if (whole_photo) call enter_viewport_targets(self, self%photo_set)
            if (.not. self%viewport_active .or. whole_photo) ok = self%ensure_depth_texture(device, width, height,scene%pixel_scroll)
            if (.not. ok .and. whole_photo) call swap_viewport_targets(self, self%photo_set)
        end if

        if (ok) then
            if (.not. record_photo(self, window, camera, scene, clear_color, overlay, width, height, color_texture, &
                                   transfer_buffer, command_buffer, secondary, full_frame)) then
                if (whole_photo) call swap_viewport_targets(self, self%photo_set)
                call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
                call sdl_release_gpu_texture(device, color_texture)
                ok = .false.
                return
            end if
            ! Die Ziele des Bilds sind gezeichnet und stehen im Befehlspuffer; die Hauptansicht bekommt ihre eigenen
            ! zurück (nur Zeiger, nichts wird freigegeben).
            if (whole_photo) call swap_viewport_targets(self, self%photo_set)

            ok = sdl_submit_gpu_command_buffer(command_buffer)
            ! Die Daten liegen erst im Transfer-Buffer, wenn die GPU den Befehl abgearbeitet hat.
            if (ok) ok = sdl_wait_for_gpu_idle(device)
            if (.not. ok .and. present(secondary)) call drop_views(self, secondary, overlay)
        end if

        mapped_address = c_null_ptr
        if (ok) mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        ok = c_associated(mapped_address)

        if (ok) then
            call c_f_pointer(mapped_address, downloaded, [CHANNELS, width, height])
            ! Kopiert wird in einer eigenen Prozedur (copy_bytes), nicht mit „pixels = downloaded“: pixels ist ein
            ! Ziel (target, für c_loc) und downloaded ein Zeiger, die beiden könnten sich also überlappen, und
            ! gfortran kopiert deshalb über ein Zwischenfeld. In dessen Schleife rechnet er schon den Index in pixels
            ! mit, aus Hilfsgrößen für dessen Grenzen, die er erst danach setzt (das Ergebnis benutzt er dort nicht).
            ! Was zufällig auf dem Stack liegt, läuft dabei in manchen Läufen über, und der Sanitizer meldet „signed
            ! integer overflow“ in dieser Zeile: harmlos, aber jeder Lauf mit Foto im Profil sanitize kann so
            ! scheitern (am Testhaus mit dem Orakel der Verdeckung in 32 von 32 Läufen, mit test_screenshot.fnl in
            ! keinem von 24). Ausdrücklich angelegt war pixels schon; das allein half nicht.
            allocate (pixels(CHANNELS, width, height))
            call copy_bytes(downloaded, pixels)
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)

            ! PNG erwartet rot, grün, blau, alpha; die Swapchain liefert je nach Treiber blau zuerst.
            if (any(self%color_format == BLUE_FIRST_FORMATS)) pixels([1, 3], :, :) = pixels([3, 1], :, :)
            pixels(4, :, :) = -1_c_int8_t

            surface = sdl_create_surface_from(int(width, c_int), int(height, c_int), PIXELFORMAT_RGBA_BYTES, &
                                              c_loc(pixels), int(CHANNELS * width, c_int))
            ok = c_associated(surface)
            if (ok) then
                ok = save_png_atomic(surface, path, photo_message)
                call sdl_destroy_surface(surface)
            end if
        end if

        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
        if (c_associated(color_texture)) call sdl_release_gpu_texture(device, color_texture)
        if (.not. ok) then
            if (len_trim(photo_message) == 0) photo_message = sdl_get_error()
            print '(4a)', "Bildschirmfoto (", path, "): ", trim(photo_message)
        end if
    end function screenshot

    ! Die Befehle eines Fotos: Befehlspuffer holen, Oberfläche, Exemplare, Schatten, gegebenenfalls Nebenbild, das Bild
    ! als Standbild in color_texture (width x height) und den Download in transfer_buffer. Der Befehlspuffer ist danach
    ! aufgezeichnet, aber nicht abgegeben. Falsch nur, wenn das Nebenbild scheitert; dann ist der Puffer schon
    ! verworfen.
    function record_photo(self, window, camera, scene, clear_color, overlay, width, height, color_texture, &
                          transfer_buffer, command_buffer, secondary, full_frame) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(inout) :: overlay
        integer, intent(in) :: width, height
        type(c_ptr), intent(in) :: color_texture, transfer_buffer
        type(c_ptr), intent(out) :: command_buffer
        type(secondary_ref), intent(in), optional :: secondary(:)
        logical, intent(in), optional :: full_frame
        logical :: ok

        type(sdl_gpu_texture_region) :: source
        type(sdl_gpu_texture_transfer_info) :: destination
        type(c_ptr) :: device, copy_pass, canvas
        logical :: drawn, whole

        device = window%gpu_device()
        command_buffer = sdl_acquire_gpu_command_buffer(device)
        whole = present(full_frame)
        if (whole) whole = full_frame
        ! Mit 3D-Rechteck bereitet draw_viewport die Oberfläche erst nach den Bildern der Rechtecke auf (Kästen mit
        ! Ansicht zeigen sie); dort entfällt die vorzeitige Aufbereitung.
        if (.not. present(secondary) .and. .not. (self%viewport_active .and. .not. whole)) &
            call overlay%prepare(command_buffer)
        call self%prepare_instances(command_buffer, scene)
        call self%draw_shadow_map(command_buffer, scene)
        if (present(secondary)) then
            ok = draw_views(self, command_buffer, secondary, overlay)
            ! Mit 3D-Rechteck im Hauptfenster bereitet draw_viewport die Oberfläche auf; eine zweite Aufbereitung
            ! hier setzte die Zähler von box-stat auf null zurück.
            if (.not. (self%viewport_active .and. .not. whole)) call overlay%prepare(command_buffer)
            if (.not. ok) then
                call drop_views(self, secondary, overlay)
                ok = sdl_cancel_gpu_command_buffer(command_buffer)
                ok = .false.
                return
            end if
        end if
        self%still = .true.
        ! Ein Bild der Szene allein zeichnet bildfüllend mit der übergebenen Kamera, ohne Rechteck und ohne die
        ! Oberfläche (draw_overlay false; Text, Kästen und Zeichnungen entfallen).
        if (whole) then
            call self%draw_scene(command_buffer, color_texture, width, height, camera, scene, clear_color, overlay, &
                                 draw_overlay=.false.)
        else if (self%viewport_active) then
            ! Farbfilter samt Oberfläche über Rechteck und Oberfläche wie im Fenster (renderer.f90, draw).
            canvas = color_texture
            self%vision_in_window = .false.
            if (scene%color_vision > 0 .and. scene%color_vision_ui .and. scene%color_vision_strength > 0.0_c_float) then
                canvas = self%effects%window_canvas(width, height)
                self%vision_in_window = c_associated(canvas)
                if (.not. self%vision_in_window) canvas = color_texture
            end if
            drawn = self%draw_viewport(command_buffer, canvas, width, height, camera, scene, clear_color, overlay)
            if (drawn .and. self%vision_in_window) call self%effects%vision_window(command_buffer, color_texture, &
                scene%color_vision, scene%color_vision_mode, scene%color_vision_strength, scene%display_gamma)
            self%vision_in_window = .false.
        else
            call self%draw_scene(command_buffer, color_texture, width, height, camera, scene, clear_color, overlay)
        end if
        self%still = .false.

        source%texture = color_texture
        source%w = int(width, uint32)
        source%h = int(height, uint32)
        source%d = 1
        destination%transfer_buffer = transfer_buffer
        destination%pixels_per_row = int(width, uint32)
        destination%rows_per_layer = int(height, uint32)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        call sdl_download_from_gpu_texture(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
        ok = .true.
    end function record_photo

    ! Kopiert from nach to (gleiche Gestalt). Als eigene Prozedur, weil hier feststeht, dass sich die beiden nicht
    ! überlappen: Es entsteht kein Zwischenfeld (siehe screenshot).
    subroutine copy_bytes(from, to)
        integer(c_int8_t), intent(in) :: from(:, :, :)
        integer(c_int8_t), intent(out) :: to(:, :, :)

        to = from
    end subroutine copy_bytes

end submodule renderer_screenshot
