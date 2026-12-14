! Ladehinweis: Solange die Engine vor dem ersten Bild lädt oder vor einem Bild lange Pipelines anlegt, zeigt das
! Fenster ein schlichtes Bild mit dem Titel des Projekts und „Lädt …“, nach 0,5 s Pipelinezeit „Shader werden
! übersetzt (n)“. Das erste Hinweisbild entsteht gleich nach dem Gerät (start), weitere am Wartehaken von
! load_timing, wenn seit dem letzten Hinweis 0,2 s vergangen sind; dabei holt der Hinweis Ereignisse: Schließen merkt
! er sich (closed), Größenänderungen wirken über die Maße der Swapchain, Tasten, Text und Maus verfallen (im Lauf
! bleiben sie für die Schleife stehen). Mit dem ersten
! echten Bild ist der Hinweis fort; im Lauf erscheint er nur, wenn das Vorbereiten eines Bildes (renderer,
! prepare_frame) länger als 0,5 s dauert, dann statt des Bildes. Zwischen dem Holen der Swapchain-Textur eines Bildes und
! seiner Abgabe zeichnet er nie; dort zählt er die angelegten Pipelines (Pipelines im Bild). Die Zeichen rechnet er
! selbst aus der Schrift (eigener kleiner Vorrat je Größe), die Oberfläche und ihre Atlanten bleiben unberührt; er
! kommt in kein Foto und zählt keinen Schritt der Spiellogik.
module load_hint
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int8_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: load_timing, only: load_set_wait, LOAD_TIME_PIPELINES
    use :: platform, only: window_extent
    use :: gpu_helpers, only: begin_render_pass
    use :: sdl3_events, only: sdl_pump_events, sdl_has_event, sdl_flush_event, SDL_EVENT_QUIT, &
                              SDL_EVENT_WINDOW_CLOSE_REQUESTED, SDL_EVENT_KEY_DOWN, SDL_EVENT_TEXT_INPUT, &
                              SDL_EVENT_TEXT_EDITING, SDL_EVENT_MOUSE_MOTION, SDL_EVENT_MOUSE_BUTTON_DOWN, &
                              SDL_EVENT_MOUSE_WHEEL, SDL_EVENT_KEY_UP, SDL_EVENT_MOUSE_BUTTON_UP
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: sdl3_timer, only: sdl_get_ticks_ns
    use :: truetype, only: font_file
    implicit none
    private

    public :: hint_start, hint_stop, hint_prepare_begin, hint_prepare_end, hint_frame_begin, hint_frame_end, &
              hint_closed, hint_report

    ! Abstand zweier Hinweisbilder und Pipelinezeit, ab der der Zähler statt „Lädt …“ erscheint (auch: so lange
    ! muss das Vorbereiten eines Bildes im Lauf dauern, bevor der Hinweis es ersetzt), in Nanosekunden.
    integer(int64), parameter :: PERIOD = 200000000_int64, SHADER_DELAY = 500000000_int64
    integer, parameter :: PHASE_OFF = 0, PHASE_LOADING = 1, PHASE_PREPARE = 2, PHASE_IDLE = 3
    ! Schriftgrößen in Punkten des Fensters (mal Pixeldichte), Farben (sRGB) von Grund und Schrift.
    integer, parameter :: TITLE_POINTS = 22, STATUS_POINTS = 15
    real(c_float), parameter :: BACKGROUND(3) = [0.118_c_float, 0.118_c_float, 0.118_c_float]
    real(c_float), parameter :: TITLE_COLOR(3) = [0.92_c_float, 0.92_c_float, 0.92_c_float]
    real(c_float), parameter :: STATUS_COLOR(3) = [0.62_c_float, 0.62_c_float, 0.62_c_float]
    character(len=*), parameter :: FONT_PATH = "assets/fonts/AdwaitaSans-Regular.ttf"

    ! Ein gerechnetes Zeichen des Vorrats: Nummer, Größe, Deckung und Lage zur Schreibstelle, Vorschub.
    type :: hint_glyph
        integer :: code = 0, pixels = 0, left = 0, top = 0, advance = 0
        real(c_float), allocatable :: coverage(:, :)
    end type hint_glyph

    integer, save :: phase = PHASE_OFF
    type(c_ptr), save :: window = c_null_ptr, device = c_null_ptr, texture = c_null_ptr
    integer, save :: texture_size(2) = 0
    character(len=:), allocatable, save :: title
    logical, save :: busy = .false., closed = .false., in_frame = .false., font_tried = .false.
    logical, save :: texture_format_srgb = .false.
    ! Was die Textur gerade zeigt (Text, Dichte, Größe des Ziels, Kasten): Gleicht es, entfallen Satz und Hochladen.
    character(len=64), save :: shown_status = ""
    real(c_float), save :: shown_density = 0
    integer, save :: shown_target(2) = 0, shown_box(2) = 0
    type(font_file), save :: font
    type(hint_glyph), allocatable, save :: glyphs(:)
    integer, save :: glyph_count = 0
    ! Uhr: letztes Hinweisbild, Beginn der Phase, Beginn der äußersten Pipeline.
    integer(int64), save :: drawn_at = 0, phase_at = 0, pipeline_at = 0
    ! Pipelines dieser Phase: Schachtelung, Zeit und Zahl der äußersten; im Bild angelegte über den ganzen Lauf.
    integer, save :: pipeline_depth = 0, pipeline_count = 0, frame_pipelines = 0, hint_frames = 0
    integer(int64), save :: pipeline_time = 0

contains

    ! Zeigt das erste Hinweisbild und setzt den Wartehaken; gleich nach dem Anlegen von Fenster und Gerät.
    subroutine hint_start(sdl_window, gpu_device, window_title)
        type(c_ptr), intent(in) :: sdl_window, gpu_device
        character(len=*), intent(in) :: window_title

        window = sdl_window
        device = gpu_device
        title = window_title
        call enter_phase(PHASE_LOADING)
        call load_set_wait(wait)
        call draw_hint()
    end subroutine hint_start

    ! Gibt die Textur frei und nimmt den Wartehaken ab; vor dem Freigeben des Geräts.
    subroutine hint_stop()
        call load_set_wait()
        if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
        texture = c_null_ptr
        texture_size = 0
        shown_status = ""
        phase = PHASE_OFF
    end subroutine hint_stop

    ! Klammer um das Vorbereiten eines Bildes vor dem Holen der Swapchain (renderer, prepare_frame). Vor dem ersten
    ! Bild läuft das Laden weiter; danach beginnt eine Phase, in der der Hinweis erst nach SHADER_DELAY erscheint.
    subroutine hint_prepare_begin()
        if (phase == PHASE_IDLE) call enter_phase(PHASE_PREPARE)
    end subroutine hint_prepare_begin

    subroutine hint_prepare_end()
        if (phase == PHASE_PREPARE) phase = PHASE_IDLE
    end subroutine hint_prepare_end

    ! Klammer vom Holen der Swapchain-Textur bis zur Abgabe des Bildes: Dort zeichnet der Hinweis nicht, und jede
    ! angelegte Pipeline zählt als „im Bild“. Das erste echte Bild beendet das Laden.
    subroutine hint_frame_begin()
        if (phase == PHASE_LOADING) phase = PHASE_IDLE
        in_frame = .true.
    end subroutine hint_frame_begin

    subroutine hint_frame_end()
        in_frame = .false.
    end subroutine hint_frame_end

    ! Ob das Fenster während des Ladens (vor dem ersten Bild) geschlossen wurde.
    logical function hint_closed() result(yes)
        yes = closed
    end function hint_closed

    ! Zeile am Laufende: gezeigte Hinweisbilder und Pipelines, die zwischen Holen und Abgabe eines Bildes entstanden.
    subroutine hint_report()
        if (phase == PHASE_OFF) return
        print '(a, i0, a, i0)', "Ladehinweis: ", hint_frames, " Bilder; Pipelines im Bild: ", frame_pipelines
    end subroutine hint_report

    subroutine enter_phase(next)
        integer, intent(in) :: next

        phase = next
        phase_at = now_ns()
        drawn_at = phase_at
        pipeline_depth = 0
        pipeline_count = 0
        pipeline_time = 0
    end subroutine enter_phase

    ! Wartehaken (load_timing): Beginn und Ende eines Ladeabschnitts im Hauptthread.
    subroutine wait(section, leaving)
        integer, intent(in) :: section
        logical, intent(in) :: leaving

        integer(int64) :: now

        if (section == LOAD_TIME_PIPELINES) then
            if (leaving) then
                if (pipeline_depth > 0) then
                    pipeline_depth = pipeline_depth - 1
                    if (pipeline_depth == 0) pipeline_time = pipeline_time + now_ns() - pipeline_at
                end if
                return
            end if
            if (pipeline_depth == 0) then
                pipeline_at = now_ns()
                if (in_frame) then
                    frame_pipelines = frame_pipelines + 1
                else
                    pipeline_count = pipeline_count + 1
                end if
            end if
            pipeline_depth = pipeline_depth + 1
        end if
        if (leaving .or. busy .or. in_frame) return
        if (phase /= PHASE_LOADING .and. phase /= PHASE_PREPARE) return
        now = now_ns()
        if (phase == PHASE_PREPARE) then
            ! Im Lauf erst nach SHADER_DELAY, dann sofort; drawn_at liegt nach dem ersten Hinweis hinter phase_at.
            if (now - phase_at < SHADER_DELAY) return
            if (drawn_at > phase_at .and. now - drawn_at < PERIOD) return
        else
            if (now - drawn_at < PERIOD) return
        end if
        call draw_hint()
    end subroutine wait

    integer(int64) function now_ns() result(now)
        now = int(sdl_get_ticks_ns(), int64)
    end function now_ns

    ! Holt Ereignisse und zeichnet ein Hinweisbild.
    subroutine draw_hint()
        type(c_ptr) :: commands, swapchain, transfer, mapped_address, copy_pass
        integer(uint32) :: width, height
        integer :: size_points(2), pixels(2), format, box(2)
        integer(c_int8_t), allocatable :: image(:, :, :)
        integer(c_int8_t), pointer :: mapped(:)
        real(c_float) :: density
        logical :: ok, srgb, ignored, drawn
        character(len=64) :: status
        type(sdl_gpu_texture_create_info) :: info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: region

        if (busy .or. .not. c_associated(device)) return
        busy = .true.
        drawn_at = now_ns()
        call take_events()
        commands = sdl_acquire_gpu_command_buffer(device)
        if (.not. c_associated(commands)) then
            busy = .false.
            return
        end if
        swapchain = c_null_ptr
        ok = sdl_wait_and_acquire_gpu_swapchain_texture(commands, window, swapchain, width, height)
        ! Minimiert: keine Textur, nichts zu zeigen.
        if (.not. ok .or. .not. c_associated(swapchain) .or. width == 0 .or. height == 0) then
            ignored = sdl_submit_gpu_command_buffer(commands)
            busy = .false.
            return
        end if
        ! Pixeldichte aus den Maßen des Fensters (high-density: mehr Bildpunkte als Punkte).
        call window_extent(window, size_points, pixels)
        density = 1.0_c_float
        if (size_points(2) > 0 .and. pixels(2) > 0) density = real(pixels(2), c_float) / real(size_points(2), c_float)
        format = sdl_get_gpu_swapchain_texture_format(device, window)
        srgb = format == SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM_SRGB .or. format == SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB
        if (pipeline_time >= SHADER_DELAY) then
            write (status, '(a, i0, a)') "Shader werden übersetzt (", pipeline_count, ")"
        else
            status = "Lädt …"
        end if
        if (c_associated(texture) .and. status == shown_status .and. density == shown_density .and. &
            all(shown_target == [int(width), int(height)]) .and. (texture_format_srgb .eqv. srgb)) then
            box = shown_box
            call blit_hint(commands, swapchain, box, int(width), int(height), srgb)
            call finish_hint(commands, c_null_ptr, .true.)
            return
        end if
        shown_status = ""
        call compose(trim(status), density, int(width), int(height), image)
        box = [size(image, 2), size(image, 3)]
        if (.not. c_associated(texture) .or. any(texture_size < box) .or. (texture_format_srgb .neqv. srgb)) then
            if (c_associated(texture)) call sdl_release_gpu_texture(device, texture)
            info%type = SDL_GPU_TEXTURETYPE_2D
            info%format = merge(SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM, srgb)
            info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
            texture_size = max(texture_size, box)
            info%width = int(texture_size(1), uint32)
            info%height = int(texture_size(2), uint32)
            info%layer_count_or_depth = 1
            info%num_levels = 1
            texture = sdl_create_gpu_texture(device, info)
            texture_format_srgb = srgb
        end if
        transfer = c_null_ptr
        drawn = .false.
        if (c_associated(texture)) then
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            transfer_info%size = int(size(image), uint32)
            transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        end if
        if (c_associated(transfer)) then
            mapped_address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
            if (c_associated(mapped_address)) then
                call c_f_pointer(mapped_address, mapped, [size(image)])
                mapped = reshape(image, [size(image)])
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                copy_pass = sdl_begin_gpu_copy_pass(commands)
                source%transfer_buffer = transfer
                source%pixels_per_row = int(box(1), uint32)
                source%rows_per_layer = int(box(2), uint32)
                region%texture = texture
                region%w = int(box(1), uint32)
                region%h = int(box(2), uint32)
                region%d = 1
                call sdl_upload_to_gpu_texture(copy_pass, source, region, .false._c_bool)
                call sdl_end_gpu_copy_pass(copy_pass)
                shown_status = status
                shown_density = density
                shown_target = [int(width), int(height)]
                shown_box = box
                call blit_hint(commands, swapchain, box, int(width), int(height), srgb)
                drawn = .true.
            end if
        end if
        ! Ohne Textur oder Hochladen wenigstens die Grundfarbe statt eines nie beschriebenen Bildes; es zählt nicht.
        if (.not. drawn) call clear_hint(commands, swapchain, srgb)
        call finish_hint(commands, transfer, drawn)
    end subroutine draw_hint

    ! Die ganze Fläche in der Farbe des Grundes, der Text (box Bildpunkte der Textur) 1:1 in der Mitte.
    subroutine blit_hint(commands, swapchain, box, width, height, srgb)
        type(c_ptr), intent(in) :: commands, swapchain
        integer, intent(in) :: box(2), width, height
        logical, intent(in) :: srgb

        type(sdl_gpu_blit_info) :: blit

        blit%source%texture = texture
        blit%destination%texture = swapchain
        blit%destination%x = int(max(0, (width - box(1)) / 2), uint32)
        blit%destination%y = int(max(0, (height - box(2)) / 2), uint32)
        blit%destination%w = int(min(box(1), width), uint32)
        blit%destination%h = int(min(box(2), height), uint32)
        blit%source%w = blit%destination%w
        blit%source%h = blit%destination%h
        blit%load_op = SDL_GPU_LOADOP_CLEAR
        blit%clear_color%r = channel(BACKGROUND(1), srgb)
        blit%clear_color%g = channel(BACKGROUND(2), srgb)
        blit%clear_color%b = channel(BACKGROUND(3), srgb)
        blit%clear_color%a = 1.0_c_float
        blit%filter = SDL_GPU_FILTER_NEAREST
        call sdl_blit_gpu_texture(commands, blit)
    end subroutine blit_hint

    ! Löscht das ganze Ziel in der Grundfarbe.
    subroutine clear_hint(commands, swapchain, srgb)
        type(c_ptr), intent(in) :: commands, swapchain
        logical, intent(in) :: srgb

        type(sdl_gpu_color_target_info) :: target
        type(c_ptr) :: pass

        target%texture = swapchain
        target%load_op = SDL_GPU_LOADOP_CLEAR
        target%store_op = SDL_GPU_STOREOP_STORE
        target%clear_color%r = channel(BACKGROUND(1), srgb)
        target%clear_color%g = channel(BACKGROUND(2), srgb)
        target%clear_color%b = channel(BACKGROUND(3), srgb)
        target%clear_color%a = 1.0_c_float
        pass = begin_render_pass(commands, target, 1_uint32, c_null_ptr)
        if (c_associated(pass)) call sdl_end_gpu_render_pass(pass)
    end subroutine clear_hint

    ! Gibt das Hinweisbild ab; es zählt nur, wenn der Text darin steht (drawn).
    subroutine finish_hint(commands, transfer, drawn)
        type(c_ptr), intent(in) :: commands, transfer
        logical, intent(in) :: drawn

        logical :: ok

        ok = sdl_submit_gpu_command_buffer(commands)
        if (c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device, transfer)
        if (ok .and. drawn) hint_frames = hint_frames + 1
        drawn_at = now_ns()
        busy = .false.
    end subroutine finish_hint

    ! Ein Kanal der Grundfarbe für das Löschen: in eine sRGB-Swapchain linear (die Karte kodiert beim Schreiben).
    pure real(c_float) function channel(value, srgb) result(linear)
        real(c_float), intent(in) :: value
        logical, intent(in) :: srgb

        linear = value
        if (.not. srgb) return
        if (value <= 0.04045_c_float) then
            linear = value / 12.92_c_float
        else
            linear = ((value + 0.055_c_float) / 1.055_c_float)**2.4_c_float
        end if
    end function channel

    ! Ereignisse holen. Beim Laden: Schließen merken und Eingaben verwerfen, Tasten und Knöpfe samt Loslassen (kein
    ! verwaistes Loslassen erreicht die Oberfläche). Im Lauf bleibt alles in der Warteschlange für die Schleife, wie
    ! nach jedem langen Bild. Größenänderungen bleiben stehen; die Schleife fragt die Maße ohnehin selbst ab.
    subroutine take_events()
        call sdl_pump_events()
        if (phase /= PHASE_LOADING) return
        if (sdl_has_event(int(SDL_EVENT_QUIT, uint32)) .or. &
            sdl_has_event(int(SDL_EVENT_WINDOW_CLOSE_REQUESTED, uint32))) closed = .true.
        call sdl_flush_event(int(SDL_EVENT_KEY_DOWN, uint32))
        call sdl_flush_event(int(SDL_EVENT_KEY_UP, uint32))
        call sdl_flush_event(int(SDL_EVENT_TEXT_INPUT, uint32))
        call sdl_flush_event(int(SDL_EVENT_TEXT_EDITING, uint32))
        call sdl_flush_event(int(SDL_EVENT_MOUSE_MOTION, uint32))
        call sdl_flush_event(int(SDL_EVENT_MOUSE_BUTTON_DOWN, uint32))
        call sdl_flush_event(int(SDL_EVENT_MOUSE_BUTTON_UP, uint32))
        call sdl_flush_event(int(SDL_EVENT_MOUSE_WHEEL, uint32))
    end subroutine take_events

    ! Rechnet das Bild des Hinweises (RGBA, Kanal, Spalte, Zeile): Titel und Zustand untereinander, mittig, auf dem
    ! Grund; höchstens so groß wie das Fenster.
    subroutine compose(status, density, limit_width, limit_height, image)
        character(len=*), intent(in) :: status
        real(c_float), intent(in) :: density
        integer, intent(in) :: limit_width, limit_height
        integer(c_int8_t), allocatable, intent(out) :: image(:, :, :)

        real(c_float), allocatable :: light(:, :, :)
        integer :: title_pixels, status_pixels, width, height, x, y, gap, c

        title_pixels = max(8, nint(TITLE_POINTS * density))
        status_pixels = max(8, nint(STATUS_POINTS * density))
        gap = nint(0.6_c_float * real(status_pixels, c_float))
        width = max(text_width(title, title_pixels), text_width(status, status_pixels)) + 2 * gap
        height = 2 * gap + title_pixels + gap + status_pixels
        width = max(1, min(width, limit_width))
        height = max(1, min(height, limit_height))
        allocate (light(3, width, height))
        do c = 1, 3
            light(c, :, :) = BACKGROUND(c)
        end do
        x = (width - text_width(title, title_pixels)) / 2
        y = gap + nint(0.8_c_float * real(title_pixels, c_float))
        call print_text(title, title_pixels, x, y, TITLE_COLOR, light)
        x = (width - text_width(status, status_pixels)) / 2
        y = gap + title_pixels + gap + nint(0.8_c_float * real(status_pixels, c_float))
        call print_text(status, status_pixels, x, y, STATUS_COLOR, light)
        allocate (image(4, width, height))
        image(1:3, :, :) = int(transfer_byte(light), c_int8_t)
        image(4, :, :) = -1_c_int8_t
    end subroutine compose

    elemental integer function transfer_byte(value) result(byte)
        real(c_float), intent(in) :: value

        byte = nint(255.0_c_float * min(max(value, 0.0_c_float), 1.0_c_float))
        if (byte > 127) byte = byte - 256
    end function transfer_byte

    integer function text_width(text, pixels) result(width)
        character(len=*), intent(in) :: text
        integer, intent(in) :: pixels

        integer :: position, code, slot

        width = 0
        position = 1
        do while (position <= len(text))
            code = next_code(text, position)
            slot = glyph_slot(code, pixels)
            if (slot > 0) width = width + glyphs(slot)%advance
        end do
    end function text_width

    ! Setzt text mit der Grundlinie bei y ab Spalte x in light (Deckung mischt Schrift- und Grundfarbe).
    subroutine print_text(text, pixels, x, y, color, light)
        character(len=*), intent(in) :: text
        integer, intent(in) :: pixels, x, y
        real(c_float), intent(in) :: color(3)
        real(c_float), intent(inout) :: light(:, :, :)

        integer :: position, code, slot, pen, row, column, px, py

        pen = x
        position = 1
        do while (position <= len(text))
            code = next_code(text, position)
            slot = glyph_slot(code, pixels)
            if (slot == 0) cycle
            associate (glyph => glyphs(slot))
                if (allocated(glyph%coverage)) then
                    do row = 1, size(glyph%coverage, 2)
                        py = y - glyph%top + row
                        if (py < 1 .or. py > size(light, 3)) cycle
                        do column = 1, size(glyph%coverage, 1)
                            px = pen + glyph%left + column
                            if (px < 1 .or. px > size(light, 2)) cycle
                            light(:, px, py) = light(:, px, py) + glyph%coverage(column, row) * (color - light(:, px, py))
                        end do
                    end do
                end if
                pen = pen + glyph%advance
            end associate
        end do
    end subroutine print_text

    ! Nächstes Zeichen aus UTF-8 ab position (rückt vor); Ungültiges zählt als Fragezeichen.
    integer function next_code(text, position) result(code)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: position

        integer :: first, extra, k

        first = iachar(text(position:position))
        position = position + 1
        if (first < 128) then
            code = first
            return
        end if
        if (first >= 240) then
            extra = 3
            code = iand(first, 7)
        else if (first >= 224) then
            extra = 2
            code = iand(first, 15)
        else if (first >= 192) then
            extra = 1
            code = iand(first, 31)
        else
            code = 63
            return
        end if
        do k = 1, extra
            if (position > len(text)) then
                code = 63
                return
            end if
            code = ior(ishft(code, 6), iand(iachar(text(position:position)), 63))
            position = position + 1
        end do
    end function next_code

    ! Platz des Zeichens code in der Größe pixels im Vorrat; rechnet es beim ersten Gebrauch. 0 ohne Schrift.
    integer function glyph_slot(code, pixels) result(slot)
        integer, intent(in) :: code, pixels

        type(hint_glyph), allocatable :: grown(:)
        character(len=:), allocatable :: error
        integer :: glyph, k
        real(c_float) :: scale

        slot = 0
        if (.not. font_tried) then
            font_tried = .true.
            call font%load(FONT_PATH, error)
            if (len(error) > 0) print '(4a)', "Ladehinweis: Schrift ", FONT_PATH, " nicht lesbar: ", error
            allocate (glyphs(32))
        end if
        if (.not. font%ready) return
        do k = 1, glyph_count
            if (glyphs(k)%code == code .and. glyphs(k)%pixels == pixels) then
                slot = k
                return
            end if
        end do
        if (glyph_count == size(glyphs)) then
            allocate (grown(2 * size(glyphs)))
            grown(:glyph_count) = glyphs(:glyph_count)
            call move_alloc(grown, glyphs)
        end if
        glyph_count = glyph_count + 1
        slot = glyph_count
        glyph = font%glyph_of(code)
        if (glyph == 0) glyph = font%glyph_of(63)
        scale = real(pixels, c_float) / real(font%ascent - font%descent, c_float)
        glyphs(slot)%code = code
        glyphs(slot)%pixels = pixels
        glyphs(slot)%advance = nint(real(font%advance_of(glyph), c_float) * scale)
        call font%render(glyph, scale, glyphs(slot)%coverage, glyphs(slot)%left, glyphs(slot)%top)
    end function glyph_slot

end module load_hint
