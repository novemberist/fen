! Eigene Ziele und Uploadbuffer der Ansichten (je Platz ein Satz); Pipelines, Sampler und Schatten bleiben beim
! Renderer.
submodule (renderer) renderer_secondary
    use :: images, only: save_png_atomic
    use :: multisampling, only: DEPTH_BITS_FORMAT, SURFACE_BITS_FORMAT, sample_count_code
    implicit none

    ! Transferpuffer bis zu dieser Größe (512² Bildpunkte) bleiben nach dem Abholen für das nächste Bild.
    integer, parameter :: KEEP_SAVE_BYTES = 4 * 512 * 512

contains

    module function draw_secondary(self, command_buffer, request, place) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(secondary_request), intent(in) :: request
        integer, intent(in) :: place
        logical :: ok

        type(frame_scene) :: scene
        type(text_layer) :: empty_overlay
        logical :: swapped

        ok = .false.
        if (.not. c_associated(self%device) .or. .not. c_associated(command_buffer)) return
        if (.not. setup_secondary(self, request, place, ok)) return
        self%secondaries(place)%valid = .false.
        scene = secondary_scene(request)
        call self%prepare_instances(command_buffer, scene, self%secondaries(place), ok)
        if (.not. ok) then
            print '(2a)', "Nebenansicht hochladen: ", sdl_get_error()
            return
        end if
        swapped = secondary_swapped(self, scene, place)
        if (swapped) call swap_stage_msaa(self)
        call self%draw_scene(command_buffer, self%secondaries(place)%image, request%width, request%height, &
                             request%camera, scene, request%clear_color, empty_overlay, self%secondaries(place))
        if (swapped) call swap_stage_msaa(self)
        self%secondaries(place)%valid = .true.
        ok = .true.
    end function draw_secondary

    ! Ziele, Abtastungen und Pipelines des Abschlusses des Platzes place für request, ohne Befehlspuffer: draw_secondary
    ! und prepare_frame rufen es; ein zweiter Aufruf mit demselben Auftrag ändert nichts. Falsch, wenn die Ansicht in
    ! diesem Bild nicht gezeichnet wird; ok ist dann das Ergebnis von draw_secondary.
    module function setup_secondary(self, request, place, ok, quiet) result(ready)
        class(scene_renderer), intent(inout) :: self
        type(secondary_request), intent(in) :: request
        integer, intent(in) :: place
        logical, intent(out) :: ok
        ! Ohne die Zeilen, die das Zeichnen im selben Bild wiederholt (prepare_frame).
        logical, intent(in), optional :: quiet
        logical :: ready

        integer :: samples
        logical :: speak
        logical, save :: told_set = .false.

        ok = .false.
        ready = .false.
        speak = .true.
        if (present(quiet)) speak = .not. quiet
        if (place < 1 .or. place > MAX_VIEWS) return
        if (request%width < 16 .or. request%width > 2048 .or. request%height < 16 .or. request%height > 2048) then
            if (speak) print '(a)', "Nebenansicht: Größe außerhalb 16..2048 × 16..2048"
            return
        end if
        ! Leere Listen müssen als Arrays mit Länge null übergeben werden, wie beim Hauptweg.
        if (.not. associated(request%scene%transforms) .or. .not. associated(request%scene%order) &
            .or. .not. associated(request%scene%batches)) then
            if (speak) print '(a)', "Nebenansicht: unvollständige Zusammenstellung"
            return
        end if
        ! Keine still gekürzten Uploads: Der Aufrufer muss die Rendererreserve einhalten.
        if (size(request%scene%transforms, 3) > self%capacity .or. size(request%scene%order) > self%instance_capacity) then
            if (speak) print '(a)', "Nebenansicht: Zusammenstellung überschreitet die Rendererreserve"
            return
        end if
        ! Abtastungen nur auf einer Bühne. Die Zahl des Satzes hängt nur an Bühne und Wunsch:
        ! Eine Schablonenmaske zeichnet ohne sie (draw_scene: stage_msaa), lässt die Ziele aber stehen; sonst legte
        ! jedes Ein- und Ausblenden einer Maske den Satz neu an (bei 768 × 720 rund 60 MB).
        samples = 1
        if (request%stage .and. request%samples > 1) samples = stage_samples(self, request%samples)
        if (request%width /= self%secondaries(place)%depth_width .or. &
            request%height /= self%secondaries(place)%depth_height .or. &
            (request%stage .neqv. self%secondaries(place)%stage) .or. &
            (c_associated(self%secondaries(place)%image) .and. samples /= self%secondaries(place)%samples)) then
            call self%release_secondary(place)
        end if
        ! Der schlanke Satz einer Bühne wächst mit ihr (Matrizen und Exemplare, Start 256, Verdoppeln).
        if (request%stage .and. c_associated(self%secondaries(place)%image)) then
            if (size(request%scene%transforms, 3) > self%secondaries(place)%capacity .or. &
                size(request%scene%order) > self%secondaries(place)%instance_capacity) call self%release_secondary(place)
        end if
        if (.not. c_associated(self%secondaries(place)%image)) then
            if (request%stage) then
                ok = create_view_set(self, self%secondaries(place), request%width, request%height, &
                                     stage_room(size(request%scene%transforms, 3)), stage_room(size(request%scene%order)))
            else
                ok = create_view_set(self, self%secondaries(place), request%width, request%height)
            end if
            if (ok) view_sets_made(place) = view_sets_made(place) + 1
            ! Scheitert der Satz selbst, liegt es nicht an der Mehrfachabtastung; die bleibt. Eine Bühne zeigt dann
            ! kein Bild und versucht es im nächsten Bild wieder (eine Zeile je Lauf); das Bild der Welt geht weiter
            ! (im Befehlspuffer steht noch nichts von ihr). Eine Weltansicht meldet es jedes Mal und gibt falsch zurück.
            if (.not. ok) then
                call self%release_secondary(place)
                if (speak .and. (.not. request%stage .or. .not. told_set)) &
                    print '(2a)', "Nebenansicht anlegen: ", sdl_get_error()
                if (request%stage) then
                    if (speak) told_set = .true.
                    ok = .true.
                end if
                return
            end if
            if (samples > 1) then
                ok = create_stage_samples(self, self%secondaries(place), request%width, request%height, samples)
                ! Lassen sich die Ziele der Abtastungen nicht anlegen, bleibt es für Bühnen bei einer (eine Zeile).
                if (.not. ok) then
                    print '(2a)', "Bühne: Ziele mit 4 Abtastungen nicht anlegbar; es bleibt bei einer: ", sdl_get_error()
                    self%stage_msaa%able = .false.
                    call release_stage_targets(self, self%secondaries(place))
                end if
            end if
        end if
        ! Ohne die Pipelines des Abschlusses entstünde kein Bild; dann gilt keines (Kasten leer,
        ! save-view meldet es) statt eines nie beschriebenen. Das Bild der Welt geht weiter (ensure_stage meldet einmal).
        if (request%stage) then
            if (.not. self%effects%ensure_stage()) then
                self%secondaries(place)%valid = .false.
                ok = .true.
                return
            end if
        end if
        ok = .false.
        ready = .true.
    end function setup_secondary

    ! Die Szene der Ansicht: ohne Linien, Spiegelungen, Volumen, Leuchten, Verdeckung, Belichtungsautomatik und
    ! Blickwirkungen.
    module function secondary_scene(request) result(scene)
        type(secondary_request), intent(in) :: request
        type(frame_scene) :: scene

        scene = request%scene
        scene%line_count = 0
        nullify(scene%line_data)
        scene%lights%reflection_strength = 0.0_c_float
        scene%lights%volume_density = 0.0_c_float
        scene%lights%bloom_strength = 0.0_c_float
        scene%lights%occlusion_strength = 0.0_c_float
        scene%lights%auto_exposure = .false.
        scene%view_blur = 0.0_c_float
        scene%afterimage = 0.0_c_float
    end function secondary_scene

    ! Hat das Hauptbild eine andere Zahl von Abtastungen, zeichnet die Bühne mit ihren eigenen Pipelines; mit
    ! Schablonenmasken zeichnet sie mit einer (wie draw_scene entscheidet) und tauscht nichts.
    module function secondary_swapped(self, scene, place) result(swapped)
        class(scene_renderer), intent(in) :: self
        type(frame_scene), intent(in) :: scene
        integer, intent(in) :: place
        logical :: swapped

        logical :: masked

        masked = scene%stencil_active .and. self%stencil_on .and. self%depth_format == self%stencil_depth_format
        swapped = self%secondaries(place)%samples > 1 .and. self%secondaries(place)%samples /= self%target_samples &
                  .and. .not. masked
    end function secondary_swapped

    ! Platz für n Matrizen oder Exemplare eines schlanken Satzes: mindestens 256, sonst die nächste Zweierpotenz.
    pure integer function stage_room(n) result(room)
        integer, intent(in) :: n
        room = 256
        do while (room < n)
            room = 2 * room
        end do
    end function stage_room

    ! Legt Ziele und Uploadbuffer eines Satzes an.
    ! Mit transforms und instances ein schlanker Satz einer Bühne: Matrix- und Exemplarbuffer in dieser Größe, ohne
    ! Volumentextur, Partikel- und Decalbuffer (eine Bühne zeichnet nichts davon).
    function create_view_set(self, view, width, height, transforms, instances) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(view_resources), intent(inout) :: view
        integer, intent(in) :: width, height
        integer, intent(in), optional :: transforms, instances
        logical :: ok
        logical :: slim

        type(sdl_gpu_texture_create_info) :: texture
        type(sdl_gpu_buffer_create_info) :: buffer
        type(sdl_gpu_transfer_buffer_create_info) :: transfer

            view%capacity = self%capacity
            view%instance_capacity = self%instance_capacity
            slim = present(transforms) .and. present(instances)
            view%stage = slim
            if (slim) then
                view%capacity = min(transforms, self%capacity)
                view%instance_capacity = min(instances, self%instance_capacity)
            end if
            view%depth_width = width
            view%depth_height = height
            texture%type = SDL_GPU_TEXTURETYPE_2D
            texture%format = SCENE_FORMAT
            texture%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
            texture%width = int(width, uint32)
            texture%height = int(height, uint32)
            texture%layer_count_or_depth = 1
            texture%num_levels = 1
            view%scene_texture = sdl_create_gpu_texture(self%device, texture)
            view%surface_texture = sdl_create_gpu_texture(self%device, texture)
            texture%format = self%color_format
            view%finished = sdl_create_gpu_texture(self%device, texture)
            view%image = sdl_create_gpu_texture(self%device, texture)
            texture%format = self%depth_format
            texture%usage = ior(SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
            view%depth_texture = sdl_create_gpu_texture(self%device, texture)
            ! Nebelvolumen brauchen ein eigenes Ziel dieser Ansicht; das der Hauptansicht gehört ihr allein (und fehlt
            ! vor dem ersten Rechteck).
            texture%format = SCENE_FORMAT
            texture%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
            texture%width = int(max(width / 2, 1), uint32)
            texture%height = int(max(height / 2, 1), uint32)
            if (.not. slim) view%volume_texture = sdl_create_gpu_texture(self%device, texture)
            transfer%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            buffer%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
            buffer%size = int(view%capacity * MATRIX_BYTES, uint32)
            transfer%size = buffer%size
            view%transform_buffer = sdl_create_gpu_buffer(self%device, buffer)
            view%transform_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer)
            buffer%usage = SDL_GPU_BUFFERUSAGE_VERTEX
            buffer%size = int(view%instance_capacity * INSTANCE_BYTES, uint32)
            transfer%size = buffer%size
            view%instance_buffer = sdl_create_gpu_buffer(self%device, buffer)
            view%instance_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer)
            buffer%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
            buffer%size = int(LIGHT_GPU_WORDS * FLOAT_BYTES, uint32)
            transfer%size = buffer%size
            view%light_buffer = sdl_create_gpu_buffer(self%device, buffer)
            view%light_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer)
            if (.not. slim) then
                buffer%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
                buffer%size = int(MAX_PARTICLES * SPRITE_FLOATS * FLOAT_BYTES, uint32)
                transfer%size = buffer%size
                view%sprite_buffer = sdl_create_gpu_buffer(self%device, buffer)
                view%sprite_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer)
                buffer%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
                buffer%size = int(MAX_SHOWN * DECAL_FLOATS * FLOAT_BYTES, uint32)
                transfer%size = buffer%size
                view%decal_buffer = sdl_create_gpu_buffer(self%device, buffer)
                view%decal_transfer = sdl_create_gpu_transfer_buffer(self%device, transfer)
                ok = c_associated(view%volume_texture) .and. c_associated(view%sprite_buffer) .and. c_associated(view%sprite_transfer) &
                    .and. c_associated(view%decal_buffer) .and. c_associated(view%decal_transfer)
                if (.not. ok) return
            end if
            ok = c_associated(view%scene_texture) &
                .and. c_associated(view%depth_texture) &
                .and. c_associated(view%surface_texture) &
                .and. c_associated(view%finished) &
                .and. c_associated(view%image) &
                .and. c_associated(view%transform_buffer) &
                .and. c_associated(view%transform_transfer) &
                .and. c_associated(view%instance_buffer) &
                .and. c_associated(view%instance_transfer) &
                .and. c_associated(view%light_buffer) &
                .and. c_associated(view%light_transfer)
    end function create_view_set

    ! Ziele der Mehrfachabtastung einer Bühne wie ensure_msaa_targets für das Hauptbild, in der Größe der Ansicht:
    ! Farbe, Oberfläche und Tiefe als Bits, Tiefe, dazu die Auflöseziele der Ganzzahlziele. Die Farbe löst direkt nach
    ! scene_texture auf.
    function create_stage_samples(self, view, width, height, samples) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(view_resources), intent(inout) :: view
        integer, intent(in) :: width, height, samples
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_2D
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        info%sample_count = sample_count_code(samples)
        info%usage = SDL_GPU_TEXTUREUSAGE_COLOR_TARGET
        info%format = SCENE_FORMAT
        view%msaa_color = sdl_create_gpu_texture(self%device, info)
        info%format = SURFACE_BITS_FORMAT
        view%msaa_surface = sdl_create_gpu_texture(self%device, info)
        info%format = DEPTH_BITS_FORMAT
        view%msaa_depth_bits = sdl_create_gpu_texture(self%device, info)
        info%format = self%depth_format
        info%usage = SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET
        view%msaa_depth = sdl_create_gpu_texture(self%device, info)
        info%sample_count = SDL_GPU_SAMPLECOUNT_1
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_GRAPHICS_STORAGE_READ)
        info%format = SURFACE_BITS_FORMAT
        view%settled_surface = sdl_create_gpu_texture(self%device, info)
        info%format = DEPTH_BITS_FORMAT
        view%settled_depth = sdl_create_gpu_texture(self%device, info)
        ok = c_associated(view%msaa_color) .and. c_associated(view%msaa_surface) .and. &
             c_associated(view%msaa_depth_bits) .and. c_associated(view%msaa_depth) .and. &
             c_associated(view%settled_surface) .and. c_associated(view%settled_depth)
        if (ok) view%samples = samples
    end function create_stage_samples

    ! Gibt nur die Ziele der Mehrfachabtastung eines Satzes frei; der Satz zeichnet danach mit einer Abtastung.
    subroutine release_stage_targets(self, view)
        class(scene_renderer), intent(inout) :: self
        type(view_resources), intent(inout) :: view

        call drop(view%msaa_color)
        call drop(view%msaa_surface)
        call drop(view%msaa_depth_bits)
        call drop(view%msaa_depth)
        call drop(view%settled_surface)
        call drop(view%settled_depth)
        view%samples = 1
    contains
        subroutine drop(texture)
            type(c_ptr), intent(inout) :: texture
            if (c_associated(texture)) call sdl_release_gpu_texture(self%device, texture)
            texture = c_null_ptr
        end subroutine drop
    end subroutine release_stage_targets

    module subroutine release_secondary(self, place)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in), optional :: place

        integer :: k

        if (present(place)) then
            if (place >= 1 .and. place <= MAX_VIEWS) call release_view_set(self, self%secondaries(place))
            return
        end if
        do k = 1, MAX_VIEWS
            call release_view_set(self, self%secondaries(k))
        end do
    end subroutine release_secondary

    subroutine release_view_set(self, view)
        class(scene_renderer), intent(inout) :: self
        type(view_resources), intent(inout) :: view


            if (c_associated(view%scene_texture)) call sdl_release_gpu_texture(self%device, view%scene_texture)
            if (c_associated(view%depth_texture)) call sdl_release_gpu_texture(self%device, view%depth_texture)
            if (c_associated(view%volume_texture)) call sdl_release_gpu_texture(self%device, view%volume_texture)
            if (c_associated(view%surface_texture)) call sdl_release_gpu_texture(self%device, view%surface_texture)
            if (c_associated(view%finished)) call sdl_release_gpu_texture(self%device, view%finished)
            if (c_associated(view%image)) call sdl_release_gpu_texture(self%device, view%image)
            if (c_associated(view%transform_buffer)) &
                call sdl_release_gpu_buffer(self%device, view%transform_buffer)
            if (c_associated(view%transform_transfer)) &
                call sdl_release_gpu_transfer_buffer(self%device, view%transform_transfer)
            if (c_associated(view%instance_buffer)) &
                call sdl_release_gpu_buffer(self%device, view%instance_buffer)
            if (c_associated(view%instance_transfer)) &
                call sdl_release_gpu_transfer_buffer(self%device, view%instance_transfer)
            if (c_associated(view%light_buffer)) &
                call sdl_release_gpu_buffer(self%device, view%light_buffer)
            if (c_associated(view%light_transfer)) &
                call sdl_release_gpu_transfer_buffer(self%device, view%light_transfer)
            if (c_associated(view%sprite_buffer)) &
                call sdl_release_gpu_buffer(self%device, view%sprite_buffer)
            if (c_associated(view%sprite_transfer)) &
                call sdl_release_gpu_transfer_buffer(self%device, view%sprite_transfer)
            if (c_associated(view%decal_buffer)) &
                call sdl_release_gpu_buffer(self%device, view%decal_buffer)
            if (c_associated(view%decal_transfer)) &
                call sdl_release_gpu_transfer_buffer(self%device, view%decal_transfer)
            if (c_associated(view%msaa_color)) call sdl_release_gpu_texture(self%device, view%msaa_color)
            if (c_associated(view%msaa_surface)) call sdl_release_gpu_texture(self%device, view%msaa_surface)
            if (c_associated(view%msaa_depth_bits)) call sdl_release_gpu_texture(self%device, view%msaa_depth_bits)
            if (c_associated(view%msaa_depth)) call sdl_release_gpu_texture(self%device, view%msaa_depth)
            if (c_associated(view%settled_surface)) call sdl_release_gpu_texture(self%device, view%settled_surface)
            if (c_associated(view%settled_depth)) call sdl_release_gpu_texture(self%device, view%settled_depth)
            view = view_resources()
    end subroutine release_view_set

    module function save_secondary(self, path, place) result(ok)
        class(scene_renderer), intent(in) :: self
        character(len=*), intent(in) :: path
        integer, intent(in), optional :: place
        logical :: ok
        integer :: width, height, k

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(c_ptr) :: device, transfer_buffer, command_buffer, mapped_address
        character(len=256) :: photo_message

        ok = .false.
        photo_message = ""
        k = 1
        if (present(place)) k = place
        if (.not. view_save_possible(self, k, path)) return
        device = self%device
        width = self%secondaries(k)%depth_width
        height = self%secondaries(k)%depth_height
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(CHANNELS * width * height, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer_buffer)) return
        command_buffer = record_view_download(self, k, transfer_buffer)
        if (c_associated(command_buffer)) then
            ok = sdl_submit_gpu_command_buffer(command_buffer)
            ! Die Daten liegen erst im Transfer-Buffer, wenn die GPU den Befehl abgearbeitet hat.
            if (ok) ok = sdl_wait_for_gpu_idle(device)
        end if

        mapped_address = c_null_ptr
        if (ok) mapped_address = sdl_map_gpu_transfer_buffer(device, transfer_buffer, .false._c_bool)
        ok = c_associated(mapped_address)
        if (ok) then
            ok = write_view_png(self, mapped_address, width, height, self%secondaries(k)%stage, path, photo_message)
            call sdl_unmap_gpu_transfer_buffer(device, transfer_buffer)
        end if

        if (c_associated(transfer_buffer)) call sdl_release_gpu_transfer_buffer(device, transfer_buffer)
        if (.not. ok) then
            if (len_trim(photo_message) == 0) photo_message = sdl_get_error()
            print '(4a)', "Nebenbild (", path, "): ", trim(photo_message)
        end if
    end function save_secondary

    ! Ob der Platz k ein fertiges Bild hat, das sich speichern lässt (sonst eine Zeile mit path).
    function view_save_possible(self, k, path) result(ok)
        class(scene_renderer), intent(in) :: self
        integer, intent(in) :: k
        character(len=*), intent(in) :: path
        logical :: ok

        ok = .false.
        if (k < 1 .or. k > MAX_VIEWS) return
        if (.not. self%secondaries(k)%valid) then
            print '(3a)', "Nebenbild (", path, "): Die Ansicht hat kein fertiges Bild."
            return
        end if
        ok = any(self%color_format == [BLUE_FIRST_FORMATS, RED_FIRST_FORMATS])
    end function view_save_possible

    ! Ein Befehlspuffer mit dem Kopierdurchgang vom fertigen Bild des Platzes k in transfer_buffer (noch nicht
    ! abgegeben); c_null_ptr, wenn keiner zu haben ist.
    function record_view_download(self, k, transfer_buffer) result(command_buffer)
        class(scene_renderer), intent(in) :: self
        integer, intent(in) :: k
        type(c_ptr), intent(in) :: transfer_buffer
        type(c_ptr) :: command_buffer

        type(sdl_gpu_texture_region) :: source
        type(sdl_gpu_texture_transfer_info) :: destination
        type(c_ptr) :: copy_pass

        command_buffer = sdl_acquire_gpu_command_buffer(self%device)
        if (.not. c_associated(command_buffer)) return
        source%texture = self%secondaries(k)%image
        source%w = int(self%secondaries(k)%depth_width, uint32)
        source%h = int(self%secondaries(k)%depth_height, uint32)
        source%d = 1
        destination%transfer_buffer = transfer_buffer
        destination%pixels_per_row = int(self%secondaries(k)%depth_width, uint32)
        destination%rows_per_layer = int(self%secondaries(k)%depth_height, uint32)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        call sdl_download_from_gpu_texture(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
    end function record_view_download

    ! Die heruntergeladenen Bytes (mapped_address, width × height, Format der Swapchain) als PNG nach path: rot zuerst,
    ! eine Bühne mit gerader Deckung, sonst deckend. Derselbe Weg für save_secondary und take_view_save, damit beide
    ! Byte für Byte dieselbe Datei schreiben.
    function write_view_png(self, mapped_address, width, height, stage, path, message) result(ok)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: mapped_address
        integer, intent(in) :: width, height
        logical, intent(in) :: stage
        character(len=*), intent(in) :: path
        character(len=*), intent(inout) :: message
        logical :: ok

        integer(c_int8_t), pointer :: downloaded(:, :, :)
        integer(c_int8_t), allocatable, target :: pixels(:, :, :)
        type(c_ptr) :: surface

        call c_f_pointer(mapped_address, downloaded, [CHANNELS, width, height])
        ! Eigene Kopierprozedur vermeidet gfortrans überlappendes Zwischenfeld (siehe renderer_screenshot).
        allocate (pixels(CHANNELS, width, height))
        call copy_secondary_bytes(downloaded, pixels)

        ! PNG erwartet rot, grün, blau, alpha; die Swapchain liefert je nach Treiber blau zuerst.
        if (any(self%color_format == BLUE_FIRST_FORMATS)) pixels([1, 3], :, :) = pixels([3, 1], :, :)
        ! Das Bild einer Bühne behält seine Deckung; die PNG bekommt gerade (nicht vormultiplizierte) Farben.
        if (stage) then
            call straight_alpha(pixels)
        else
            pixels(4, :, :) = -1_c_int8_t
        end if

        surface = sdl_create_surface_from(int(width, c_int), int(height, c_int), PIXELFORMAT_RGBA_BYTES, &
                                          c_loc(pixels), int(CHANNELS * width, c_int))
        ok = c_associated(surface)
        if (ok) then
            ok = save_png_atomic(surface, path, message)
            call sdl_destroy_surface(surface)
        end if
    end function write_view_png

    module function begin_view_save(self, path, place, ticket, frame) result(ok)
        class(scene_renderer), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: place, ticket
        integer(int64), intent(in) :: frame
        logical :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(c_ptr) :: device, command_buffer
        integer :: slot, bytes, width, height, k

        ok = .false.
        if (.not. view_save_possible(self, place, path)) return
        if (len_trim(path) > len(self%save_paths)) then
            print '(3a)', "Nebenbild (", path, "): Pfad zu lang"
            return
        end if
        slot = 0
        do k = MAX_VIEW_SAVES, 1, -1
            if (.not. c_associated(self%save_fences(k))) slot = k
        end do
        if (slot == 0) return
        device = self%device
        width = self%secondaries(place)%depth_width
        height = self%secondaries(place)%depth_height
        bytes = CHANNELS * width * height
        if (c_associated(self%save_buffers(slot)) .and. self%save_buffer_bytes(slot) /= bytes) then
            call sdl_release_gpu_transfer_buffer(device, self%save_buffers(slot))
            self%save_buffers(slot) = c_null_ptr
            self%save_buffer_bytes(slot) = 0
        end if
        if (.not. c_associated(self%save_buffers(slot))) then
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
            transfer_info%size = int(bytes, uint32)
            self%save_buffers(slot) = sdl_create_gpu_transfer_buffer(device, transfer_info)
            if (.not. c_associated(self%save_buffers(slot))) then
                print '(4a)', "Nebenbild (", path, "): Transferpuffer: ", sdl_get_error()
                return
            end if
            self%save_buffer_bytes(slot) = bytes
        end if
        command_buffer = record_view_download(self, place, self%save_buffers(slot))
        if (.not. c_associated(command_buffer)) then
            print '(4a)', "Nebenbild (", path, "): Befehlspuffer: ", sdl_get_error()
            return
        end if
        self%save_fences(slot) = sdl_submit_gpu_command_buffer_and_acquire_fence(command_buffer)
        ok = c_associated(self%save_fences(slot))
        if (.not. ok) then
            print '(4a)', "Nebenbild (", path, "): Abgabe mit Zaun: ", sdl_get_error()
            return
        end if
        self%save_sequence = self%save_sequence + 1
        self%save_order(slot) = self%save_sequence
        self%save_sizes(:, slot) = [width, height]
        self%save_stage(slot) = self%secondaries(place)%stage
        self%save_tickets(slot) = ticket
        self%save_frames(slot) = frame
        self%save_paths(slot) = path
    end function begin_view_save

    ! Der Platz mit dem ältesten eingereichten Bild (0: keiner).
    function oldest_view_save(self) result(slot)
        class(scene_renderer), intent(in) :: self
        integer :: slot

        integer :: k

        slot = 0
        do k = 1, MAX_VIEW_SAVES
            if (.not. c_associated(self%save_fences(k))) cycle
            if (slot == 0) then
                slot = k
            else if (self%save_order(k) < self%save_order(slot)) then
                slot = k
            end if
        end do
    end function oldest_view_save

    module function take_view_save(self, wait, ticket, frame, path, saved) result(found)
        class(scene_renderer), intent(inout) :: self
        logical, intent(in) :: wait
        integer, intent(out) :: ticket
        integer(int64), intent(out) :: frame
        character(len=:), allocatable, intent(out) :: path
        logical, intent(out) :: saved
        logical :: found

        type(c_ptr) :: device, fences(1), mapped_address
        character(len=256) :: photo_message
        integer :: slot
        logical :: ready

        found = .false.
        saved = .false.
        ticket = 0
        frame = 0
        path = ""
        slot = oldest_view_save(self)
        if (slot == 0) return
        device = self%device
        fences(1) = self%save_fences(slot)
        if (wait) then
            ready = wait_gpu_fences(device, .true._c_bool, fences, 1_uint32)
        else
            ready = sdl_query_gpu_fence(device, self%save_fences(slot))
            ! Erreicht: Das Warten kehrt sofort zurück und lässt SDL die fertigen Befehlspuffer aufräumen (ohne
            ! Swapchain tut es das sonst nie, gpu_reclaim in gpu_helpers.f90).
            if (ready) ready = wait_gpu_fences(device, .true._c_bool, fences, 1_uint32)
            if (.not. ready) return
        end if
        found = .true.
        ticket = self%save_tickets(slot)
        frame = self%save_frames(slot)
        path = trim(self%save_paths(slot))
        photo_message = ""
        if (ready) then
            mapped_address = sdl_map_gpu_transfer_buffer(device, self%save_buffers(slot), .false._c_bool)
            if (c_associated(mapped_address)) then
                saved = write_view_png(self, mapped_address, self%save_sizes(1, slot), self%save_sizes(2, slot), &
                                       self%save_stage(slot), path, photo_message)
                call sdl_unmap_gpu_transfer_buffer(device, self%save_buffers(slot))
            end if
        end if
        if (.not. saved) then
            if (len_trim(photo_message) == 0) photo_message = sdl_get_error()
            print '(4a)', "Nebenbild (", path, "): ", trim(photo_message)
        end if
        call sdl_release_gpu_fence(device, self%save_fences(slot))
        self%save_fences(slot) = c_null_ptr
        self%save_tickets(slot) = 0
        ! Kleine Puffer (Kleinbilder) bleiben für das nächste Bild, große nicht (eine Ansicht von 2048² hielte
        ! sonst 16 MB je Platz bis zum Ende).
        if (self%save_buffer_bytes(slot) > KEEP_SAVE_BYTES) then
            call sdl_release_gpu_transfer_buffer(device, self%save_buffers(slot))
            self%save_buffers(slot) = c_null_ptr
            self%save_buffer_bytes(slot) = 0
        end if
    end function take_view_save

    module function view_saves_pending(self) result(count)
        class(scene_renderer), intent(in) :: self
        integer :: count

        count = count_associated(self%save_fences)
    end function view_saves_pending

    module subroutine release_view_saves(self)
        class(scene_renderer), intent(inout) :: self

        type(c_ptr) :: fences(1)
        integer :: k
        logical :: done

        if (.not. c_associated(self%device)) return
        do k = 1, MAX_VIEW_SAVES
            if (c_associated(self%save_fences(k))) then
                fences(1) = self%save_fences(k)
                done = wait_gpu_fences(self%device, .true._c_bool, fences, 1_uint32)
                call sdl_release_gpu_fence(self%device, self%save_fences(k))
                self%save_fences(k) = c_null_ptr
            end if
            if (c_associated(self%save_buffers(k))) call sdl_release_gpu_transfer_buffer(self%device, self%save_buffers(k))
            self%save_buffers(k) = c_null_ptr
            self%save_buffer_bytes(k) = 0
        end do
    end subroutine release_view_saves

    ! Zahl der gesetzten Zeiger.
    function count_associated(pointers) result(count)
        type(c_ptr), intent(in) :: pointers(:)
        integer :: count

        integer :: k

        count = 0
        do k = 1, size(pointers)
            if (c_associated(pointers(k))) count = count + 1
        end do
    end function count_associated

    ! Teilt die sRGB-kodierten, linear vormultiplizierten Farben durch die Deckung (Werte 0..255 als Bytes).
    subroutine straight_alpha(pixels)
        integer(c_int8_t), intent(inout) :: pixels(:, :, :)
        integer :: x, y, c, alpha, value
        real :: share, linear
        do y = 1, size(pixels, 3)
            do x = 1, size(pixels, 2)
                alpha = iand(int(pixels(4, x, y)), 255)
                if (alpha == 0 .or. alpha == 255) cycle
                share = real(alpha) / 255.0
                do c = 1, 3
                    linear = decoded(real(iand(int(pixels(c, x, y)), 255)) / 255.0) / share
                    value = nint(255.0 * encoded(min(linear, 1.0)))
                    if (value > 127) value = value - 256
                    pixels(c, x, y) = int(value, c_int8_t)
                end do
            end do
        end do
    contains
        pure real function decoded(v)
            real, intent(in) :: v
            if (v <= 0.04045) then
                decoded = v / 12.92
            else
                decoded = ((v + 0.055) / 1.055)**2.4
            end if
        end function decoded
        pure real function encoded(v)
            real, intent(in) :: v
            if (v <= 0.0031308) then
                encoded = 12.92 * v
            else
                encoded = 1.055 * v**(1.0 / 2.4) - 0.055
            end if
        end function encoded
    end subroutine straight_alpha

    subroutine copy_secondary_bytes(from, to)
        integer(c_int8_t), intent(in) :: from(:, :, :)
        integer(c_int8_t), intent(out) :: to(:, :, :)

        to = from
    end subroutine copy_secondary_bytes

end submodule renderer_secondary
