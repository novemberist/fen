! Was nach dem Zeichnen der Szene mit dem Bild geschieht: Umgebungsverdeckung aus der Tiefe, Leuchten heller
! Stellen, Belichtung und Tonwertkurve, Kantenglättung, zuletzt der Text. Jede Stufe ist abschaltbar und kostet
! dann nichts. Die Szene kommt als Zwischenbild mit großem Wertebereich und ihrer Tiefe herein.
! Auflösung der Szene: Das Zwischenbild darf kleiner sein als das Ziel. Alles bis einschließlich der Tonwertkurve
! läuft dann in seiner Größe; der letzte Durchgang über das ganze Bild (die Kantenglättung, ohne sie die
! Tonwertkurve) liest es weich vergrößert und schreibt in der Größe des Ziels, und Linien und Text kommen danach in
! der Auflösung des Ziels darüber. Sind beide gleich groß, läuft jede Zeile wie ohne diese Möglichkeit.
module post
    use :: view_effects, only: view_border_settings
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_int32_t, c_loc, c_null_ptr, c_ptr, c_sizeof
    use :: color_lut, only: lut_binding
    use :: color_grade, only: color_settings
    use :: edge_filters, only: EDGE_FXAA, EDGE_OFF, EDGE_SMAA
    use :: exposure_control, only: exposure_settings, automatic_limits, METER_PERCENTILE
    use :: flares, only: MAX_FLARE_DRAWS, MAX_FLARES
    use :: gpu_helpers, only: begin_depth_pass, begin_render_pass, bind_fragment_samplers
    use :: pipelines, only: create_screen_pipeline
    use :: sdl3_error, only: sdl_get_error
    use :: smaa, only: smaa_lookup
    use :: sdl3_gpu
    use :: sdl3_pixels, only: sdl_fcolor
    use :: sdl3_stdinc, only: uint32
    use :: pixel_canvas, only: pixel_rectangle
    use :: line_overlay, only: line_layer
    use :: occlusion_cortao, only: cortao_occlusion, cortao_targets
    use :: ui_draw, only: UI_LAYERS
    use :: text_overlay, only: text_layer
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: post_chain, post_settings, post_targets

    ! Stufen des Leuchtens: jede halb so groß wie die vorige; mehr Stufen geben einen weiteren Schein.
    integer, parameter :: BLOOM_LEVELS = 5
    integer(c_int), parameter :: BRIGHT_FORMAT = SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT
    integer(c_int), parameter :: MASK_FORMAT = SDL_GPU_TEXTUREFORMAT_R8_UNORM
    ! Ziel des Schleiers der Dauerblendung: volle Genauigkeit, damit nur das Addieren ins Optikziel in Halbzahlen rundet
    ! (zweimal gerundet weichen sehr kleine Werte bei doppelter Belichtung um eine Stufe ab).
    integer(c_int), parameter :: GLARE_FORMAT = SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT
    ! SMAA 1x: Kanten (zwei Richtungen) und Mischgewichte (vier Seiten), beide in der Größe der Szene.
    integer(c_int), parameter :: EDGES_FORMAT = SDL_GPU_TEXTUREFORMAT_R8G8_UNORM
    integer(c_int), parameter :: WEIGHTS_FORMAT = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM
    ! Kantenlänge des Rasters der Belichtungsmessung; entspricht den 32 × 32 Proben mal zwei in shaders/exposure_meter.glsl.
    integer, parameter :: METER_SIZE = 64
    ! Klassen der Messung mit Ausreißergrenze; entspricht EXPOSURE_BINS in shaders/exposure_percentile.glsl.
    integer, parameter :: HISTOGRAM_BINS = 64
    ! Zeitkonstante der Belichtung, solange set_exposure_adaptation nie gerufen wurde: 1/1,5 s in beide Richtungen.
    real(c_float), parameter :: ADAPT_SECONDS = 1.0_c_float / 1.5_c_float

    ! Einstellungen eines Frames. Stärken von 0 schalten die jeweilige Stufe ab.
    type :: post_settings
        integer :: pixel_mode = 0, pixel_pad=0
        real(c_float) :: pixel_rest(2)=0
        real(c_float) :: pixel_border(3) = 0
        type(view_border_settings) :: border
        real(c_float) :: view_blur = 0.0_c_float, afterimage = 0.0_c_float
        integer(int64) :: afterimage_stamp = 0_int64
        integer(int64) :: simulation_step = 0_int64
        real(c_float) :: exposure = 1.0_c_float
        integer :: tone_mapping = 1
        integer :: tone_look = 0
        type(color_settings) :: color
        real(c_float) :: dither_origin(2) = 0
        type(lut_binding) :: looks
        type(exposure_settings) :: exposure_adaptation
        ! Kantenfilter (edge_filters.f90): aus, FXAA oder SMAA 1x.
        integer :: edge_filter = EDGE_FXAA
        ! Kontrastadaptives Nachschärfen (cas.frag): Stärke 0 (aus) bis 1, nach Kantenglättung und Vergrößern.
        real(c_float) :: sharpening = 0.0_c_float
        real(c_float) :: bloom_strength = 0.6_c_float
        real(c_float) :: bloom_threshold = 1.0_c_float     ! Helligkeit nach der Belichtung, ab der etwas leuchtet
        ! Linsendreck (lens_dirt.f90): Stärke k (0: aus) und die geliehene Maske samt Sampler; wirkt nur mit Leuchten.
        real(c_float) :: lens_dirt = 0.0_c_float
        type(c_ptr) :: lens_dirt_mask = c_null_ptr, lens_dirt_sampler = c_null_ptr
        ! Gezielte Flares (flares.f90, renderer_flares.f90): Zahl der Elemente dieses Bildes (0: aus), je Element zwei
        ! Vierer (Mitte und halbe Größe im Bild; Helligkeit nach manueller Belichtung, Art + 8 · Quelle) und das
        ! geliehene Bild der Sichtbarkeit (32 × 1, je Quelle 0 bis 1) samt Sampler.
        integer :: flare_count = 0
        real(c_float) :: flare_elements(4, 2, MAX_FLARE_DRAWS) = 0.0_c_float
        type(c_ptr) :: flare_visibility = c_null_ptr, flare_sampler = c_null_ptr
        ! Dauerblendung (renderer_flares.f90): Zahl der Quellen mit Schleier (0: aus), je Quelle zwei Vierer (Richtung im
        ! Raum der Kamera und Nummer im Bild der Sichtbarkeit; Energie nach manueller Belichtung) und tan der halben
        ! Öffnung waagrecht und senkrecht. Sie liest dieselbe Sichtbarkeit wie die Flares.
        integer :: glare_count = 0
        real(c_float) :: glare_sources(4, 2, MAX_FLARES) = 0.0_c_float
        real(c_float) :: glare_tangents(2) = 0.0_c_float
        ! Ausgabegamma nach Tonwertkurve und sRGB-Kodierung (1: aus, Vorgabe) und ob die Oberfläche mitgeht.
        real(c_float) :: display_gamma = 1.0_c_float
        logical :: display_gamma_ui = .true.
        ! Farbfilter bei Farbsehschwäche (0 aus, 1 Protanopie, 2 Deuteranopie, 3 Tritanopie), Weg (0 Korrektur,
        ! 1 Simulation), Stärke und ob die Oberfläche mitgeht. Er läuft im Durchgang des Ausgabegammas.
        integer :: color_vision = 0
        integer :: color_vision_mode = 0
        real(c_float) :: color_vision_strength = 1.0_c_float
        logical :: color_vision_ui = .true.
        ! Stärke der Bildraumverdeckung (occlusion_cortao.f90), wie sie tonemap.frag anwendet; 0 lässt sie weg.
        real(c_float) :: occlusion_strength = 0.8_c_float
        ! Anpassende Belichtung: Die mittlere Helligkeit des Bildes bestimmt einen Faktor zwischen exposure_least und
        ! exposure_most, der sich über etwa eine Sekunde einstellt; frame_seconds ist die Dauer dieses Bildes. Mit
        ! exposure_adaptation%enabled gelten stattdessen dessen Zeiten, EV-Grenzen und Messart.
        logical :: auto_exposure = .false.
        real(c_float) :: exposure_least = 0.3_c_float
        real(c_float) :: exposure_most = 8.0_c_float
        real(c_float) :: frame_seconds = 1.0_c_float / 60.0_c_float
        ! Standbild (ein Bildschirmfoto): zeigt das Bild noch einmal, ohne etwas fortzuschreiben, das
        ! von Bild zu Bild stehen bleibt. Die anpassende Belichtung nimmt dann den gemerkten Wert, wie er ist.
        logical :: still = .false.
    end type post_settings

    ! Zwei vec4, wie sie jeder der Shader hier als Uniform-Block erwartet.
    type, bind(C) :: pass_uniforms
        real(c_float) :: first(4)
        real(c_float) :: second(4)
    end type pass_uniforms

    ! Neun vec4, ausschließlich für die neue Tonvariante (std140).
    type, bind(C) :: color_uniforms
        type(pass_uniforms) :: tone
        real(c_float) :: balance(4, 3), basic(4), lift(4), gamma(4), gain(4)
    end type color_uniforms

    type, bind(C) :: lut_uniforms
        type(color_uniforms) :: color
        real(c_float) :: looks(4), dither(4), dither_origin(4)
    end type

    ! Elemente der gezielten Flares (Block Elements in shaders/flare.vert, std140).
    type, bind(C) :: flare_uniforms
        real(c_float) :: element(4, 2, MAX_FLARE_DRAWS)
    end type flare_uniforms

    ! Quellen der Dauerblendung (Block Glare in shaders/glare.frag, std140).
    type, bind(C) :: glare_uniforms
        real(c_float) :: settings(4)
        real(c_float) :: source(4, 2, MAX_FLARES)
    end type glare_uniforms

    type, bind(C) :: lens_uniforms
        real(c_float) :: strength(4), detail(4)
        integer(c_int32_t) :: phase(4)
        real(c_float) :: border(4), border_color(4)
    end type lens_uniforms

    type :: post_chain
        private
        ! Blickwirkungen werden erst auf Auftrag angelegt. Das gehaltene Bild überlebt resize (auch für Fotos).
        type(c_ptr) :: device = c_null_ptr
        type(c_ptr) :: view_base = c_null_ptr, soft_first = c_null_ptr, soft_second = c_null_ptr
        type(c_ptr) :: held_image = c_null_ptr
        type(c_ptr) :: blur_pipeline = c_null_ptr, view_pipeline = c_null_ptr, view_plain_pipeline = c_null_ptr
        type(c_ptr) :: smooth_plain_pipeline = c_null_ptr
        integer(int64) :: held_stamp = -1_int64
        ! Verdeckung im Bildraum (occlusion_cortao.f90): gerechnet am Ende des Weltdurchgangs (occlude), bis zum
        ! nächsten Lauf oder destroy; das Ergebnis liest tonemap.frag im Abschluss.
        type(cortao_occlusion) :: cortao
        type(c_ptr) :: occlusion = c_null_ptr
        ! Ein Bildpunkt, an der Stelle der Verdeckung gebunden, solange sie nicht läuft: tonemap.frag braucht
        ! dort eine gültige Textur, gelesen wird sie ohne Verdeckung nicht (Inhalt deshalb unerheblich).
        type(c_ptr) :: occlusion_placeholder = c_null_ptr
        type(c_ptr) :: bloom_down_pipeline = c_null_ptr
        type(c_ptr) :: bloom_up_pipeline = c_null_ptr
        ! Linsendreck, erst auf Auftrag (ensure_dirt): Pipeline bis destroy, das modulierte Leuchten in der Größe der
        ! ersten Leuchtstufe bis resize. Die erste Leuchtstufe selbst bleibt unverändert B.
        type(c_ptr) :: dirt_pipeline = c_null_ptr, dirt_glow = c_null_ptr
        logical :: dirt_failed = .false.
        ! Gezielte Flares, erst auf Auftrag (ensure_flares): zwei Pipelines bis destroy, das Optikziel (Leuchten mit
        ! seiner Stärke plus Elemente, Größe der ersten Leuchtstufe) bis resize.
        type(c_ptr) :: flare_base_pipeline = c_null_ptr, flare_pipeline = c_null_ptr, flare_glow = c_null_ptr
        logical :: flares_failed = .false.
        ! Dauerblendung, erst auf Auftrag (ensure_glare): zwei Pipelines bis destroy, der Schleier in einem eigenen Ziel
        ! der halben Größe des Optikziels (Viertel der Szene; er ist glatt) bis resize, weich vergrößert ins Optikziel.
        type(c_ptr) :: glare_pipeline = c_null_ptr, glare_add_pipeline = c_null_ptr, glare_glow = c_null_ptr
        logical :: glare_failed = .false.
        ! Die Tonwertkurve gibt es zweimal: direkt ins Ziel (mit dessen Tiefe, für den Text danach) und in das
        ! Zwischenbild, das die Kantenglättung liest.
        type(c_ptr) :: color_pipeline = c_null_ptr, color_plain_pipeline = c_null_ptr
        type(c_ptr) :: lut_pipeline = c_null_ptr, lut_plain_pipeline = c_null_ptr
        logical :: color_failed = .false.
        type(c_ptr) :: lens_pipeline = c_null_ptr, lens_base = c_null_ptr
        type(c_ptr) :: lens_smooth = c_null_ptr
        type(c_ptr) :: tone_pipeline = c_null_ptr
        type(c_ptr) :: tone_plain_pipeline = c_null_ptr
        type(c_ptr) :: smooth_pipeline = c_null_ptr
        ! Abschluss einer Bühnenansicht mit Deckung im Alpha (STAGE_ALPHA), erst beim ersten Bühnenbild angelegt.
        type(c_ptr) :: tone_stage_pipeline = c_null_ptr, tone_stage_plain_pipeline = c_null_ptr
        type(c_ptr) :: smooth_stage_pipeline = c_null_ptr
        logical :: stage_failed = .false.
        ! SMAA 1x, erst auf Auftrag (ensure_smaa): Pipelines und Nachschlagetexturen bis destroy, Kanten-, Gewichts- und
        ! Arbeitsbild (dieses nur, wenn die Szene kleiner ist als das Ziel) in der Größe der Szene bis resize.
        type(smaa_lookup) :: smaa_tables
        type(c_ptr) :: smaa_edges_pipeline = c_null_ptr, smaa_weights_pipeline = c_null_ptr
        type(c_ptr) :: smaa_blend_pipeline = c_null_ptr, smaa_blend_plain_pipeline = c_null_ptr
        type(c_ptr) :: smaa_scale_pipeline = c_null_ptr, smaa_scale_plain_pipeline = c_null_ptr
        type(c_ptr) :: smaa_edges = c_null_ptr, smaa_weights = c_null_ptr, smaa_work = c_null_ptr
        logical :: smaa_failed = .false.
        ! Nachschärfen, erst auf Auftrag (ensure_sharp): zwei Pipelines bis destroy und eine glättende Pipeline ohne
        ! Tiefe für die Szene, die vorher in ein Zwischenbild geschrieben wird; das Zwischenbild bis resize in
        ! Zielgröße (mit Blickwirkungen in der Größe der Szene).
        type(c_ptr) :: sharp_pipeline = c_null_ptr, sharp_plain_pipeline = c_null_ptr
        type(c_ptr) :: sharp_smooth_pipeline = c_null_ptr, sharp_image = c_null_ptr
        logical :: sharp_failed = .false.
        integer :: sharp_width = 0, sharp_height = 0
        ! Belichtungsmessung: das Bild als grobes Raster von Helligkeiten, daraus eine Zahl, die sich über die Zeit
        ! einstellt (ein Bildpunkt, der von Bild zu Bild stehen bleibt).
        type(c_ptr) :: meter_pipeline = c_null_ptr
        type(c_ptr) :: raster = c_null_ptr
        type(c_ptr) :: exposure_pipeline=c_null_ptr, exposure_history(2)=c_null_ptr
        ! Messung mit Ausreißergrenze, erst bei Wahl angelegt: Histogramm (EXPOSURE_BINS × 1, je Klasse Zahl und
        ! Summe) und eine eigene Variante des Adaptionsshaders, die es liest.
        type(c_ptr) :: histogram_pipeline=c_null_ptr, percentile_pipeline=c_null_ptr, histogram=c_null_ptr
        integer :: exposure_current=1
        logical :: history_valid = .false.
        logical :: exposure_failed=.false., percentile_failed=.false.
        type(c_ptr) :: linear_sampler = c_null_ptr
        type(c_ptr) :: upscale_pipeline = c_null_ptr, upscale_hud_pipeline = c_null_ptr
        type(c_ptr) :: nearest_sampler = c_null_ptr
        type(c_ptr) :: bloom(BLOOM_LEVELS) = c_null_ptr
        integer :: photo_pad = 0
        type(c_ptr) :: pixel_world = c_null_ptr, pixel_hud = c_null_ptr
        type(c_ptr) :: finished = c_null_ptr               ! Bild nach der Tonwertkurve, vor der Kantenglättung
        ! Nur wenn die Szene kleiner gerechnet wird als das Ziel: eine Tiefe in der Größe des Ziels für den letzten
        ! Durchgang (dessen Pipelines alle ein Tiefenziel erwarten) und der Durchgang, der die Tiefe der Szene für
        ! die Linien der Debug-Ansichten hineinbringt.
        type(c_ptr) :: target_depth = c_null_ptr
        type(c_ptr) :: depth_fill_pipeline = c_null_ptr
        ! Zwischenbild und Durchgang des Ausgabegammas. Beides entsteht erst, wenn ein Gamma ungleich 1 gilt;
        ! ohne Angabe kostet es weder Textur noch Durchgang.
        type(c_ptr) :: gamma_source = c_null_ptr
        type(c_ptr) :: gamma_pipeline = c_null_ptr
        ! Pipeline des Farbfilters (rechnet auch das Ausgabegamma); entsteht erst beim ersten Gebrauch.
        type(c_ptr) :: vision_pipeline = c_null_ptr
        ! Zwischenbild in Fenstergröße für den Farbfilter über Rechteck und Oberfläche (vision_window).
        type(c_ptr) :: window_source = c_null_ptr
        integer :: window_size(2) = 0
        integer :: gamma_width = 0
        integer :: gamma_height = 0
        integer(c_int) :: color_format = 0
        integer(c_int) :: depth_format = 0
        integer :: width = 0
        integer :: height = 0
        integer :: target_width = 0
        integer :: target_height = 0
    contains
        procedure :: init
        procedure :: resize
        procedure :: occlude
        procedure :: take_occlusion
        procedure :: finish
        procedure :: window_canvas
        procedure :: vision_window
        procedure :: drop_canvas
        procedure :: finished_texture
        procedure :: finish_secondary
        procedure :: ensure_stage
        procedure :: prepare_pipelines
        procedure :: destroy
        procedure :: swap_targets
        procedure :: release_targets
    end type post_chain

    ! Die Zwischenbilder einer Größe (genau das, was release_textures freigibt), getrennt gehalten für ein
    ! weiteres Ansichtsrechteck. swap_targets tauscht sie mit denen der Kette; Pipelines bleiben gemeinsam.
    type :: post_targets
        private
        type(c_ptr) :: lens_base = c_null_ptr, sharp_image = c_null_ptr
        type(c_ptr) :: dirt_glow = c_null_ptr, flare_glow = c_null_ptr, glare_glow = c_null_ptr
        type(c_ptr) :: view_base = c_null_ptr, soft_first = c_null_ptr, soft_second = c_null_ptr
        type(c_ptr) :: smaa_edges = c_null_ptr, smaa_weights = c_null_ptr, smaa_work = c_null_ptr
        integer :: photo_pad = 0
        type(c_ptr) :: pixel_world = c_null_ptr, pixel_hud = c_null_ptr
        type(c_ptr) :: finished = c_null_ptr
        type(c_ptr) :: target_depth = c_null_ptr
        type(c_ptr) :: bloom(BLOOM_LEVELS) = c_null_ptr
        integer :: sharp_width = 0, sharp_height = 0
        integer :: width = 0, height = 0, target_width = 0, target_height = 0
        ! Zwischenbilder der Bildraumverdeckung in der Größe dieses Rechtecks (occlusion_cortao.f90).
        type(cortao_targets) :: cortao
    end type post_targets

contains

    ! Nur die interne Aufnahme braucht Szene und HUD gemeinsam ohne Kamerarest.
    function finished_texture(self, depth_texture) result(texture)
        class(post_chain), intent(in) :: self
        type(c_ptr), intent(in) :: depth_texture
        type(c_ptr) :: texture, command, pass
        type(sdl_gpu_texture_sampler_binding) :: bindings(2)
        type(sdl_gpu_color_target_info) :: color
        type(sdl_gpu_depth_stencil_target_info) :: depth
        real(c_float), target :: canvas(4,3)
        integer :: pad

        texture = self%finished
        pad = self%photo_pad
        if (pad == 0 .or. .not. c_associated(texture)) return
        command = sdl_acquire_gpu_command_buffer(self%device)
        if (.not. c_associated(command)) then
            texture = c_null_ptr
            return
        end if
        color%texture = texture
        color%load_op = SDL_GPU_LOADOP_DONT_CARE
        color%store_op = SDL_GPU_STOREOP_STORE
        depth%texture = depth_texture
        depth%load_op = SDL_GPU_LOADOP_LOAD
        depth%store_op = SDL_GPU_STOREOP_STORE
        depth%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        pass = sdl_begin_gpu_render_pass(command,color,1_uint32,depth)
        call sdl_bind_gpu_graphics_pipeline(pass,self%upscale_hud_pipeline)
        bindings(1)%texture = self%pixel_world
        bindings(2)%texture = self%pixel_hud
        bindings%sampler = self%linear_sampler
        call bind_fragment_samplers(pass,0_uint32,bindings,2_uint32)
        canvas = 0
        canvas(:,1) = real([pad,pad,self%width-2*pad,self%height-2*pad],c_float)
        canvas(3,3) = real(pad,c_float)
        call sdl_push_gpu_fragment_uniform_data(command,0_uint32,c_loc(canvas),int(c_sizeof(canvas),uint32))
        call sdl_draw_gpu_primitives(pass,3_uint32,1_uint32,0_uint32,0_uint32)
        call sdl_end_gpu_render_pass(pass)
        if (.not. sdl_submit_gpu_command_buffer(command)) texture = c_null_ptr
    end function finished_texture

    ! Legt Pipelines und Sampler an. color_format ist das Format des Ziels, depth_format das seiner Tiefe.
    function init(self, device, color_format, depth_format) result(ok)
        class(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format
        logical :: ok

        type(sdl_gpu_sampler_create_info) :: info

        self%color_format = color_format
        self%depth_format = depth_format
        self%device = device
        call self%cortao%configure(device)
        self%occlusion = c_null_ptr
        self%occlusion_placeholder = target_texture(device, MASK_FORMAT, 1, 1)
        self%bloom_down_pipeline = create_screen_pipeline(device, "build/shaders/bloom_down.frag.spv", BRIGHT_FORMAT, &
                                                          depth_format, samplers=1, with_depth=.false.)
        self%bloom_up_pipeline = create_screen_pipeline(device, "build/shaders/bloom_up.frag.spv", BRIGHT_FORMAT, &
                                                        depth_format, samplers=1, with_depth=.false., additive=.true.)
        self%tone_pipeline = create_screen_pipeline(device, "build/shaders/tonemap.frag.spv", color_format, depth_format, &
                                                    samplers=4)
        self%tone_plain_pipeline = create_screen_pipeline(device, "build/shaders/tonemap.frag.spv", color_format, &
                                                          depth_format, samplers=4, with_depth=.false.)
        self%meter_pipeline = create_screen_pipeline(device, "build/shaders/meter.frag.spv", BRIGHT_FORMAT, depth_format, &
                                                     samplers=1, with_depth=.false.)
        ! Das Raster hängt nicht von der Größe des Ziels ab.
        self%raster = target_texture(device, BRIGHT_FORMAT, METER_SIZE, METER_SIZE)
        self%smooth_pipeline = create_screen_pipeline(device, "build/shaders/fxaa.frag.spv", color_format, depth_format, &
                                                      samplers=1)

        info%min_filter = SDL_GPU_FILTER_LINEAR
        info%mag_filter = SDL_GPU_FILTER_LINEAR
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        self%linear_sampler = sdl_create_gpu_sampler(device, info)
        info%min_filter = SDL_GPU_FILTER_NEAREST
        info%mag_filter = SDL_GPU_FILTER_NEAREST
        self%nearest_sampler = sdl_create_gpu_sampler(device, info)

        ok = c_associated(self%occlusion_placeholder) &
             .and. c_associated(self%bloom_down_pipeline) .and. c_associated(self%bloom_up_pipeline) &
             .and. c_associated(self%tone_pipeline) .and. c_associated(self%tone_plain_pipeline) &
             .and. c_associated(self%smooth_pipeline) .and. c_associated(self%linear_sampler) &
             .and. c_associated(self%nearest_sampler) .and. c_associated(self%meter_pipeline) &
             .and. c_associated(self%raster)
    end function init

    ! Sorgt für Zwischenbilder in der Größe der Szene (width x height); bei Größenänderung werden sie neu angelegt.
    ! Ist das Ziel (target_width x target_height) größer oder kleiner als die Szene, kommt eine Tiefe in seiner
    ! Größe dazu.
    function resize(self, device, width, height, target_width, target_height) result(ok)
        class(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: width, height, target_width, target_height
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info
        integer :: level
        logical :: scaled

        scaled = target_width /= width .or. target_height /= height
        ok = c_associated(self%finished) .and. width == self%width .and. height == self%height &
             .and. target_width == self%target_width .and. target_height == self%target_height &
             .and. (c_associated(self%target_depth) .eqv. scaled)
        if (ok) return
        call release_textures(self, device)
        self%target_width = target_width
        self%target_height = target_height
        if (scaled) then
            info%type = SDL_GPU_TEXTURETYPE_2D
            info%format = self%depth_format
            info%usage = SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET
            info%width = int(target_width, uint32)
            info%height = int(target_height, uint32)
            info%layer_count_or_depth = 1
            info%num_levels = 1
            self%target_depth = sdl_create_gpu_texture(device, info)
            if (.not. c_associated(self%depth_fill_pipeline)) then
                self%depth_fill_pipeline = create_screen_pipeline(device, "build/shaders/depth_fill.frag.spv", &
                                                                  self%color_format, self%depth_format, samplers=1, &
                                                                  uniform_buffers=0, depth_only=.true.)
            end if
        end if
        self%finished = target_texture(device, self%color_format, width, height)
        do level = 1, BLOOM_LEVELS
            self%bloom(level) = target_texture(device, BRIGHT_FORMAT, max(width / 2**level, 1), max(height / 2**level, 1))
        end do
        self%width = width
        self%height = height
        ok = c_associated(self%finished) .and. all(c_associated_all(self%bloom))
        if (scaled) ok = ok .and. c_associated(self%target_depth) .and. c_associated(self%depth_fill_pipeline)
        if (.not. ok) print '(2a)', "Nachbearbeitung, Zwischenbilder: ", sdl_get_error()
    end function resize

    pure function c_associated_all(pointers) result(set)
        type(c_ptr), intent(in) :: pointers(:)
        logical :: set(size(pointers))

        integer :: i

        do i = 1, size(pointers)
            set(i) = c_associated(pointers(i))
        end do
    end function c_associated_all

    ! Eine Textur, in die gezeichnet und aus der gelesen wird.
    function target_texture(device, format, width, height) result(texture)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: format
        integer, intent(in) :: width, height
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = format
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        texture = sdl_create_gpu_texture(device, info)
    end function target_texture

    ! Rechnet die Umgebungsverdeckung im Bildraum (occlusion_cortao.f90) in den Befehlspuffer und merkt sich ihr
    ! Ergebnis für den Abschluss dieses Bildes. Der Zeichenweg ruft das am Ende des Weltdurchgangs, solange
    ! Tiefe und Oberfläche der Welt unberührt sind: Die POV-Modelle schreiben eine eigene Tiefe und darüber ihre
    ! Normalen, beides passt nicht zusammen. width x height ist die Größe der Szene, target_width x target_height die
    ! des Ziels (Seitenverhältnis des Sichtkegels); axes(:, 1..3): Rechts, Oben und Blickrichtung der Kamera in der
    ! Welt. strength 0 (auch orthografische Kamera) lässt die Verdeckung aus und kostet nichts.
    subroutine occlude(self, command_buffer, depth_texture, surface_texture, width, height, target_width, &
                       target_height, fov_y, near, far, strength, radius, axes)
        class(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, depth_texture, surface_texture
        integer, intent(in) :: width, height, target_width, target_height
        real(c_float), intent(in) :: fov_y, near, far, strength, radius, axes(3, 3)

        self%occlusion = c_null_ptr
        if (strength <= 0.0_c_float) return
        self%occlusion = self%cortao%run(command_buffer, depth_texture, surface_texture, width, height, target_width, &
                                         target_height, fov_y, near, far, radius, axes)
    end subroutine occlude

    ! Gibt das Ergebnis der Verdeckung dieses Bildes an den Aufrufer ab (c_null_ptr ohne): Er legt es selbst in die
    ! Szene (POV-Modelle, renderer.f90 bake_occlusion), und der Abschluss wendet es danach nicht noch einmal an.
    function take_occlusion(self) result(texture)
        class(post_chain), intent(inout) :: self
        type(c_ptr) :: texture

        texture = self%occlusion
        self%occlusion = c_null_ptr
    end function take_occlusion

    ! Bringt das Zwischenbild scene_texture (mit seiner Tiefe depth_texture, beide width x height) fertig ins Ziel
    ! target (target_width x target_height, wie zuletzt bei resize genannt) und zeichnet Linien und Text in dessen
    ! Auflösung darüber.
    subroutine finish(self, command_buffer, scene_texture, depth_texture, target, width, height, target_width, &
                      target_height, settings, overlay, lines, line_count, view_projection, eye, draw_overlay)
        class(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, scene_texture, depth_texture, target
        integer, intent(in) :: width, height, target_width, target_height
        type(post_settings), intent(in) :: settings
        type(text_layer), intent(in) :: overlay
        ! Linien der Debug-Ansichten: über das fertige Bild, mit der Tiefe der Szene, unter dem Text.
        type(line_layer), intent(in) :: lines
        integer, intent(in) :: line_count
        real(c_float), intent(in) :: view_projection(4, 4), eye(3)
        ! False lässt die Oberfläche weg (der Aufrufer zeichnet sie selbst über das ganze Fenster); Vorgabe true.
        logical, intent(in), optional :: draw_overlay

        type(sdl_gpu_color_target_info) :: color_target
        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(sdl_gpu_texture_sampler_binding) :: bindings(6)
        real(c_float), target :: canvas(4,3)
        type(pass_uniforms), target :: uniforms
        type(color_uniforms), target :: grading
        type(lut_uniforms), target :: lut_grading
        type(lens_uniforms), target :: lens
        type(flare_uniforms), target :: flare_block
        type(glare_uniforms), target :: glare_block
        type(c_ptr) :: render_pass, tone_pipeline, tone_plain_pipeline, adaptation_texture, measure_pipeline, sdr_texture
        logical :: with_color, with_lens, with_lut, with_adaptation, history_valid, with_percentile
        integer :: tone_samplers, i, fallback
        real(c_float) :: pixel(2), target_pixel(2), adaptation(4), effective_exposure
        integer :: level, source_width, source_height
        logical :: with_occlusion, with_bloom, scaled, with_view, smoothing, with_smaa, with_dirt, with_flares, with_glare
        logical :: with_sharp, sdr_plain
        type(sdl_gpu_viewport) :: pixel_view, full_view
        integer :: rectangle(4), first_window_layer
        logical :: separate_hud, shown(0:UI_LAYERS-1)
        logical :: want_overlay
        ! Ausgabegamma: Wohin das fertige Bild zunächst geht (destination) und ob es ein eigener Durchgang ist.
        type(c_ptr) :: destination
        real(c_float), target :: gamma_word(4)
        logical :: gamma_active, gamma_ui, vision_active
        real(c_float) :: held_share, radius, bright_seconds, dark_seconds

        with_lens = settings%color%grain_strength > 0 .or. settings%color%aberration > 0 &
            .or. settings%border%strength > 0 .or. settings%border%distortion /= 0
        if (settings%pixel_mode > 0) then
            rectangle = pixel_rectangle([width,height]-2*settings%pixel_pad,[target_width,target_height],settings%pixel_mode)
            pixel_view = sdl_gpu_viewport(real(rectangle(1),c_float), real(rectangle(2),c_float), &
                real(rectangle(3),c_float), real(rectangle(4),c_float), 0.0_c_float, 1.0_c_float)
            full_view = sdl_gpu_viewport(0.0_c_float, 0.0_c_float, real(target_width,c_float), &
                real(target_height,c_float), 0.0_c_float, 1.0_c_float)
        end if
        want_overlay = .true.
        if (present(draw_overlay)) want_overlay = draw_overlay
        first_window_layer=0
        if (want_overlay .and. settings%pixel_mode > 0 .and. overlay%scene_layer >= 0) then
            shown = overlay%boxes%shown_layers()
            if (any(shown(0:overlay%scene_layer))) first_window_layer = overlay%scene_layer + 1
        end if
        separate_hud = first_window_layer > 0 .and. settings%pixel_pad > 0
        self%photo_pad = merge(settings%pixel_pad, 0, separate_hud)
        ! Ausgabegamma nach Tonwertkurve und sRGB-Kodierung. Ohne Angabe (1) kein Zwischenbild, kein Durchgang. Sonst
        ! entsteht das Bild zuerst in gamma_source und der Durchgang schreibt es mit der Potenz ins Ziel; die
        ! Oberfläche zeichnet dabei mit (ui) oder erst danach ins Ziel (nicht ui).
        gamma_active = settings%display_gamma > 0.0_c_float .and. settings%display_gamma /= 1.0_c_float
        gamma_ui = settings%display_gamma_ui
        ! Der Farbfilter bei Farbsehschwäche teilt Zwischenbild und Durchgang mit dem Gamma (seine Pipeline rechnet
        ! das Gamma mit). Ist er an, entscheidet er, ob die Oberfläche mitgeht; ohne ihn gilt das zum Gamma Gesagte.
        vision_active = settings%color_vision > 0 .and. settings%color_vision_strength > 0.0_c_float
        if (vision_active) then
            vision_active = ensure_vision(self)
            if (vision_active) then
                gamma_active = .true.
                gamma_ui = settings%color_vision_ui
            end if
        end if
        destination = target
        if (gamma_active) then
            gamma_active = ensure_gamma(self, target_width, target_height)
            if (gamma_active) then
                destination = self%gamma_source
            else
                gamma_ui = .true.
            end if
        end if

        effective_exposure=settings%exposure
        history_valid=self%history_valid
        adaptation_texture=self%raster    ! Platzhalter, gelesen wird er nur mit gültigem Verlauf
        if(history_valid) adaptation_texture=self%exposure_history(self%exposure_current)
        with_adaptation=.false.
        with_percentile=.false.
        if(settings%auto_exposure) then
            if(settings%still .and. history_valid) then
                with_adaptation=.true.
            else
                with_adaptation=ensure_exposure(self)
                if(with_adaptation .and. settings%exposure_adaptation%enabled .and. &
                    settings%exposure_adaptation%metering==METER_PERCENTILE) &
                    with_percentile=ensure_percentile(self)
            end if
        end if
        with_lut = settings%color%lut_strength > 0 .and. any(settings%looks%sizes > 0)
        tone_samplers = 4
        if (with_lut) then
            call ensure_lut(self)
            tone_samplers = 6
            ! Fehlender Endpunkt bindet die andere 3D-Textur, wird aber analytisch berechnet.
            fallback = 1
            if (settings%looks%sizes(1) == 0) fallback = 2
            do i = 1,2
                level = i
                if (settings%looks%sizes(i) == 0) level = fallback
                bindings(4+i)%texture = settings%looks%textures(level)
                bindings(4+i)%sampler = settings%looks%samplers(level)
                if (.not. c_associated(bindings(4+i)%texture)) error stop "Farblook: GPU-Bindung fehlt"
            end do
        end if
        with_color = settings%color%active() .or. with_lut
        if (with_color .and. .not. with_lut) with_color = ensure_color(self)
        tone_pipeline = self%tone_pipeline
        tone_plain_pipeline = self%tone_plain_pipeline
        if (with_color) then
            tone_pipeline = self%color_pipeline
            tone_plain_pipeline = self%color_plain_pipeline
            if (with_lut) then
                tone_pipeline = self%lut_pipeline
                tone_plain_pipeline = self%lut_plain_pipeline
            end if
            grading%balance = 0.0_c_float
            grading%balance(1:3, :) = settings%color%balance
            grading%basic = [settings%color%contrast, settings%color%saturation, &
                             2.0_c_float**settings%color%exposure_ev, 0.0_c_float]
            grading%lift = [settings%color%lift, 0.0_c_float]
            grading%gamma = [settings%color%gamma, 1.0_c_float]
            grading%gain = [settings%color%gain, 1.0_c_float]
        end if

        ! Die Szene ist kleiner (oder größer) gerechnet als das Ziel: Der letzte Durchgang vergrößert sie.
        scaled = c_associated(self%target_depth)
        with_view = settings%view_blur > 0.0_c_float .or. settings%afterimage > 0.0_c_float
        if (with_view) with_view = ensure_view(self, width, height)
        if (with_lens) call ensure_lens(self, target_width, target_height, .not. with_view)
        ! Nachschärfen nach Kantenglättung und Vergrößern. Mit Blickwirkungen wird das Bild in der Größe der Szene
        ! gehalten und weichgezeichnet, dort greift es also vorher; sonst in Zielgröße, also nach dem Vergrößern.
        with_sharp = settings%sharpening > 0.0_c_float
        if (with_sharp) then
            if (with_view) then
                with_sharp = ensure_sharp(self, width, height)
            else
                with_sharp = ensure_sharp(self, target_width, target_height)
            end if
        end if
        ! Ein Bildpunkt, das ohne Tiefenziel geschrieben wird, braucht die glättende Pipeline ohne Tiefe.
        sdr_plain = settings%pixel_mode == 0 .and. with_sharp .and. .not. with_view .and. .not. with_lens
        sdr_texture = destination
        if (sdr_plain) sdr_texture = self%sharp_image
        ! Kantenglättung: FXAA; SMAA, wenn gewählt und angelegt (sonst mit einer Zeile FXAA).
        smoothing = settings%edge_filter /= EDGE_OFF
        with_smaa = settings%edge_filter == EDGE_SMAA
        if (with_smaa) with_smaa = ensure_smaa(self, width, height, scaled)
        ! Die Verdeckung hat der Aufrufer in diesem Bild schon gerechnet (occlude, am Ende des Weltdurchgangs);
        ! fehlt sie (aus, gescheitert, orthografische Kamera), läuft der Abschluss ohne sie.
        with_occlusion = settings%occlusion_strength > 0.0_c_float .and. c_associated(self%occlusion)
        with_bloom = settings%bloom_strength > 0.0_c_float
        ! Linsendreck nur mit Leuchten und Maske; allein erzwingt er keine Leuchtstufen.
        with_dirt = with_bloom .and. settings%lens_dirt > 0.0_c_float .and. c_associated(settings%lens_dirt_mask)
        if (with_dirt) with_dirt = ensure_dirt(self, max(width / 2, 1), max(height / 2, 1))
        ! Dauerblendung, wenn eine Quelle mit Schleier im Bild sein kann; sie zeichnet ins Optikziel der Flares.
        with_glare = settings%glare_count > 0 .and. c_associated(settings%flare_visibility)
        if (with_glare) with_glare = ensure_glare(self, max(width / 4, 1), max(height / 4, 1))
        ! Gezielte Flares, wenn ein Element (oder ein Schleier) im Bild sein kann; sie brauchen kein Leuchten.
        with_flares = (settings%flare_count > 0 .or. with_glare) .and. c_associated(settings%flare_visibility)
        if (with_flares) with_flares = ensure_flares(self, max(width / 2, 1), max(height / 2, 1))
        pixel = [1.0_c_float / real(width, c_float), 1.0_c_float / real(height, c_float)]
        target_pixel = [1.0_c_float / real(target_width, c_float), 1.0_c_float / real(target_height, c_float)]
        color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        color_target%store_op = SDL_GPU_STOREOP_STORE

        ! Ein Standbild misst nicht neu: Der gemerkte Wert gehört den folgenden Bildern. (Gibt es noch keinen, weil
        ! vor dem Foto nie ein Bild mit anpassender Belichtung entstand, misst auch das Standbild.)
        if (with_adaptation .and. .not. (settings%still .and. history_valid)) then
            ! Erst das Bild als Raster von Helligkeiten, dann dessen Mittel (oder Fenster) in den gemerkten Wert
            ! gemischt; beim ersten Mal ganz, damit das Bild nicht aus dem Dunkeln aufblendet.
            uniforms%first = [1.0_c_float / real(METER_SIZE, c_float), 1.0_c_float / real(METER_SIZE, c_float), &
                              1.0_c_float, 0.0_c_float]
            bindings(1)%texture = scene_texture
            bindings(1)%sampler = self%linear_sampler
            call screen_pass(self%meter_pipeline, self%raster, 1)
            bright_seconds = ADAPT_SECONDS
            dark_seconds = ADAPT_SECONDS
            if (settings%exposure_adaptation%enabled) then
                bright_seconds = settings%exposure_adaptation%bright_seconds
                dark_seconds = settings%exposure_adaptation%dark_seconds
            end if
            uniforms%first=[settings%frame_seconds,bright_seconds,dark_seconds,merge(1.0_c_float,0.0_c_float,history_valid)]
            measure_pipeline=self%exposure_pipeline
            bindings(1)%texture=self%raster
            if(with_percentile) then
                call screen_pass(self%histogram_pipeline,self%histogram,1)
                uniforms%second=[settings%exposure_adaptation%low_share,settings%exposure_adaptation%high_share, &
                                 0.0_c_float,0.0_c_float]
                measure_pipeline=self%percentile_pipeline
                bindings(1)%texture=self%histogram
            end if
            if(.not.history_valid) adaptation_texture=self%raster
            bindings(2)%texture=adaptation_texture
            bindings(2)%sampler=self%nearest_sampler
            call screen_pass(measure_pipeline,self%exposure_history(3-self%exposure_current),2)
            self%exposure_current=3-self%exposure_current
            self%history_valid=.true.
            history_valid=.true.
            adaptation_texture=self%exposure_history(self%exposure_current)
        end if
        ! Ohne Verlauf (die Anlage scheiterte) bleibt die Automatik aus.
        adaptation = [merge(1.0_c_float, 0.0_c_float, with_adaptation .and. history_valid), &
                      automatic_limits(settings%exposure_adaptation, settings%exposure_least, settings%exposure_most), &
                      0.0_c_float]

        if (with_bloom) then
            ! Hinab: jede Stufe aus der vorigen, die erste aus der Szene und nur das Helle.
            source_width = width
            source_height = height
            do level = 1, BLOOM_LEVELS
                uniforms%first = [1.0_c_float / real(source_width, c_float), 1.0_c_float / real(source_height, c_float), &
                                  merge(settings%bloom_threshold, 0.0_c_float, level == 1), effective_exposure]
                bindings(1)%texture = scene_texture
                if (level > 1) bindings(1)%texture = self%bloom(level - 1)
                bindings(1)%sampler = self%linear_sampler
                call screen_pass(self%bloom_down_pipeline, self%bloom(level), 1)
                source_width = max(width / 2**level, 1)
                source_height = max(height / 2**level, 1)
            end do
            ! Hinauf: jede Stufe weich vergrößert auf die nächstgrößere addiert.
            color_target%load_op = SDL_GPU_LOADOP_LOAD
            do level = BLOOM_LEVELS - 1, 1, -1
                uniforms%first = [1.0_c_float / real(max(width / 2**(level + 1), 1), c_float), &
                                  1.0_c_float / real(max(height / 2**(level + 1), 1), c_float), 0.0_c_float, 0.0_c_float]
                bindings(1)%texture = self%bloom(level + 1)
                call screen_pass(self%bloom_up_pipeline, self%bloom(level), 1)
            end do
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        end if
        if (with_dirt) then
            ! B·(1 + k·D) in ein eigenes Ziel: Die erste Leuchtstufe bleibt B, die Tonwertkurve liest das Ergebnis an
            ! ihrer Stelle und wendet Automatik und EV wie beim Leuchten genau einmal an.
            uniforms%first = [settings%lens_dirt, 0.0_c_float, 0.0_c_float, 0.0_c_float]
            bindings(1)%texture = self%bloom(1)
            bindings(1)%sampler = self%linear_sampler
            bindings(2)%texture = settings%lens_dirt_mask
            bindings(2)%sampler = settings%lens_dirt_sampler
            call screen_pass(self%dirt_pipeline, self%dirt_glow, 2)
        end if
        if (with_flares) then
            call draw_flares()
        end if

        ! Belichtung und Tonwertkurve; ohne Kantenglättung gleich ins Ziel.
        uniforms%first = [effective_exposure, real(settings%tone_mapping, c_float), &
                          merge(settings%bloom_strength / real(BLOOM_LEVELS, c_float), 0.0_c_float, with_bloom), &
                          merge(settings%occlusion_strength, 0.0_c_float, with_occlusion)]
        ! Mit Flares trägt das Optikziel das Leuchten schon mit seiner Stärke: Die Kurve liest es mit Faktor 1 und
        ! wendet Automatik (und in den Farbvarianten EV) wie beim Leuchten genau einmal an.
        if (with_flares) uniforms%first(3) = 1.0_c_float
        ! Negative Verdeckungsstärke kennzeichnet eine Pixelansicht ohne Quantisierungsrauschen.
        if (settings%pixel_mode > 0) uniforms%first(4) = -1

        bindings(1)%texture = scene_texture
        bindings(1)%sampler = self%linear_sampler
        ! Abgeschaltete Stufen brauchen trotzdem eine gültige Textur an ihrem Platz; gelesen wird sie nicht.
        bindings(2)%texture = self%bloom(1)
        if (with_dirt) bindings(2)%texture = self%dirt_glow
        if (with_flares) bindings(2)%texture = self%flare_glow
        bindings(2)%sampler = self%linear_sampler
        bindings(3)%texture = self%occlusion_placeholder
        if (with_occlusion) bindings(3)%texture = self%occlusion
        bindings(3)%sampler = self%linear_sampler
        bindings(4)%texture = adaptation_texture
        bindings(4)%sampler = self%linear_sampler
        uniforms%second = adaptation
        if (settings%tone_mapping == 3) uniforms%second(4) = real(settings%tone_look, c_float)

        depth_target%texture = depth_texture
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        if (scaled) then
            ! Der letzte Durchgang braucht eine Tiefe in der Größe des Ziels. Mit Linien kommt die Tiefe der Szene
            ! vorher hinein, je Bildpunkt des Ziels die des Bildpunkts der Szene, in dem er liegt.
            depth_target%texture = self%target_depth
            if (line_count > 0) then
                depth_target%load_op = SDL_GPU_LOADOP_DONT_CARE
                depth_target%store_op = SDL_GPU_STOREOP_STORE
                bindings(1)%texture = depth_texture
                bindings(1)%sampler = self%nearest_sampler
                render_pass = begin_depth_pass(command_buffer, c_null_ptr, 0_uint32, depth_target)
                if (settings%pixel_mode > 0) call sdl_set_gpu_viewport(render_pass,pixel_view)
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%depth_fill_pipeline)
                call bind_fragment_samplers(render_pass, 0_uint32, bindings, 1_uint32)
                call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
                call sdl_end_gpu_render_pass(render_pass)
                bindings(1)%texture = scene_texture
                bindings(1)%sampler = self%linear_sampler
            end if
        end if
        ! Die Tiefe der Szene braucht hier nur, wer Linien zeichnet.
        depth_target%load_op = merge(SDL_GPU_LOADOP_LOAD, SDL_GPU_LOADOP_DONT_CARE, line_count > 0)
        depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
        color_target%texture = destination
        if (settings%pixel_mode > 0) then
            if (.not. c_associated(self%upscale_pipeline)) self%upscale_pipeline = create_screen_pipeline( &
                self%device, "build/shaders/upscale.frag.spv", self%color_format, self%depth_format, samplers=1)
            if (.not. c_associated(self%upscale_pipeline)) error stop "Pixelansicht: Pipeline fehlt"
            if (separate_hud) then
                if (.not. c_associated(self%pixel_world)) self%pixel_world = target_texture(self%device,self%color_format,width,height)
                if (.not. c_associated(self%pixel_hud)) self%pixel_hud = target_texture(self%device,self%color_format,width,height)
                if (.not. c_associated(self%upscale_hud_pipeline)) self%upscale_hud_pipeline = create_screen_pipeline( &
                    self%device,"build/shaders/upscale_hud.frag.spv",self%color_format,self%depth_format,samplers=2)
                if (.not. all(c_associated_all([self%pixel_world,self%pixel_hud,self%upscale_hud_pipeline]))) &
                    error stop "Pixelansicht: Ziele oder Pipeline für die Pixelebenen fehlen"
                call screen_pass(tone_plain_pipeline,self%pixel_world,tone_samplers)
                call draw_internal_ui()
                bindings(1)%texture = self%pixel_world
                bindings(2)%texture = self%pixel_hud
                bindings(2)%sampler = self%linear_sampler
            else
                call screen_pass(tone_plain_pipeline,self%finished,tone_samplers)
                if (first_window_layer>0) call draw_internal_ui()
                bindings(1)%texture = self%finished
            end if
            bindings(1)%sampler = self%linear_sampler
            canvas(:,1)=real(rectangle,c_float)
            canvas(:,2)=[settings%pixel_border,real(settings%pixel_mode,c_float)]
            canvas(:,3)=[settings%pixel_rest,real(settings%pixel_pad,c_float),0.0_c_float]
            render_pass = sdl_begin_gpu_render_pass(command_buffer,color_target,1_uint32,depth_target)
            if (separate_hud) then
                call sdl_bind_gpu_graphics_pipeline(render_pass,self%upscale_hud_pipeline)
                call bind_fragment_samplers(render_pass,0_uint32,bindings,2_uint32)
            else
                call sdl_bind_gpu_graphics_pipeline(render_pass,self%upscale_pipeline)
                call bind_fragment_samplers(render_pass,0_uint32,bindings,1_uint32)
            end if
        else if (with_view) then
            ! Fertige Szene ohne Text und Linien, vor den Blickwirkungen.
            if (smoothing) then
                call screen_pass(tone_plain_pipeline, self%finished, tone_samplers)
                if (with_smaa) then
                    ! Die Arbeitsbilder der Blickwirkungen haben die Größe der Szene: kein Vergrößern hier.
                    call smaa_weigh()
                    call screen_pass(self%smaa_blend_plain_pipeline, self%view_base, 2)
                else
                    uniforms%first = [pixel, 0.0_c_float, 0.0_c_float]
                    bindings(1)%texture = self%finished
                    call screen_pass(self%smooth_plain_pipeline, self%view_base, 1)
                end if
            else
                call screen_pass(tone_plain_pipeline, self%view_base, tone_samplers)
            end if
            ! Nachschärfen vor dem Halten und den Blickwirkungen: Das gehaltene Bild trägt es mit.
            if (with_sharp) call sharpen_pass(self%view_base, self%sharp_image, .false., pixel)
            bindings(1)%texture = self%view_base
            bindings(2)%texture = self%view_base
            bindings(3)%texture = self%view_base
            if (with_sharp) bindings(1:3)%texture = self%sharp_image
            bindings(1:3)%sampler = self%linear_sampler
            if (settings%afterimage > 0.0_c_float .and. self%held_stamp /= settings%afterimage_stamp &
                .and. .not. settings%still) then
                ! Ein Auftrag friert das Bild dieses Augenblicks ein, nie das vorige Nachbild und nie ein Foto.
                if (c_associated(self%held_image)) call sdl_release_gpu_texture(self%device, self%held_image)
                self%held_image = target_texture(self%device, self%color_format, width, height)
                if (.not. c_associated(self%held_image)) error stop "Nachbild: Zwischenbild fehlt"
                uniforms%first = 0.0_c_float
                call screen_pass(self%view_plain_pipeline, self%held_image, 3)
                self%held_stamp = settings%afterimage_stamp
            end if
            if (settings%view_blur > 0.0_c_float) then
                radius = max(1.0_c_float, 12.0_c_float * settings%view_blur) * real(height, c_float) / 720.0_c_float
                uniforms%first = [radius * pixel(1), 0.0_c_float, 0.0_c_float, 0.0_c_float]
                call screen_pass(self%blur_pipeline, self%soft_first, 1)
                bindings(1)%texture = self%soft_first
                uniforms%first = [0.0_c_float, radius * pixel(2), 0.0_c_float, 0.0_c_float]
                call screen_pass(self%blur_pipeline, self%soft_second, 1)
            end if
            held_share = 0.0_c_float
            bindings(1)%texture = self%view_base
            bindings(2)%texture = self%view_base
            bindings(3)%texture = self%view_base
            if (with_sharp) bindings(1:3)%texture = self%sharp_image
            if (settings%view_blur > 0.0_c_float) bindings(2)%texture = self%soft_second
            if (self%held_stamp == settings%afterimage_stamp .and. c_associated(self%held_image)) then
                bindings(3)%texture = self%held_image
                held_share = settings%afterimage
            end if
            uniforms%first = [settings%view_blur, held_share, 0.0_c_float, 0.0_c_float]
            render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
            if (with_lens) then
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%lens_pipeline)
            else
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%view_pipeline)
            end if
            call bind_fragment_samplers(render_pass, 0_uint32, bindings, 3_uint32)
        else if (with_lens) then
            ! Nur ohne vorhandenen Blickabschluss ist ein zusätzliches Vollbild nötig.
            if (smoothing) then
                call screen_pass(tone_plain_pipeline, self%finished, tone_samplers)
                if (with_smaa) then
                    ! lens_base hat die Größe des Ziels: bei kleinerer Szene über das Arbeitsbild vergrößert.
                    call smaa_weigh()
                    if (scaled) then
                        call screen_pass(self%smaa_blend_plain_pipeline, self%smaa_work, 2)
                        bindings(1)%texture = self%smaa_work
                        call screen_pass(self%smaa_scale_plain_pipeline, self%lens_base, 1)
                    else
                        call screen_pass(self%smaa_blend_plain_pipeline, self%lens_base, 2)
                    end if
                else
                    uniforms%first = [pixel, 0.0_c_float, 0.0_c_float]
                    bindings(1)%texture = self%finished
                    call screen_pass(self%lens_smooth, self%lens_base, 1)
                end if
            else
                call screen_pass(tone_plain_pipeline, self%lens_base, tone_samplers)
            end if
            bindings(1:3)%texture = self%lens_base
            ! Nachschärfen vor Korn, Aberration, Rand und Verzerrung: die bleiben danach scharf beziehungsweise
            ! unverändert.
            if (with_sharp) then
                call sharpen_pass(self%lens_base, self%sharp_image, .false., target_pixel)
                bindings(1:3)%texture = self%sharp_image
            end if
            bindings(1:3)%sampler = self%linear_sampler
            uniforms%first = 0
            render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
            call sdl_bind_gpu_graphics_pipeline(render_pass, self%lens_pipeline)
            call bind_fragment_samplers(render_pass, 0_uint32, bindings, 3_uint32)
        else if (with_smaa) then
            ! SMAA mischt an Bildpunkten der Szene; ist sie kleiner als das Ziel, vergrößert ein eigener Durchgang
            ! danach (FXAA tut beides in einem).
            call screen_pass(tone_plain_pipeline, self%finished, tone_samplers)
            call smaa_weigh()
            if (scaled) then
                call screen_pass(self%smaa_blend_plain_pipeline, self%smaa_work, 2)
                bindings(1)%texture = self%smaa_work
                color_target%texture = sdr_texture
                if (sdr_plain) then
                    render_pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
                    call sdl_bind_gpu_graphics_pipeline(render_pass, self%smaa_scale_plain_pipeline)
                else
                    render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
                    call sdl_bind_gpu_graphics_pipeline(render_pass, self%smaa_scale_pipeline)
                end if
                call bind_fragment_samplers(render_pass, 0_uint32, bindings, 1_uint32)
            else if (sdr_plain) then
                color_target%texture = self%sharp_image
                render_pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%smaa_blend_plain_pipeline)
                call bind_fragment_samplers(render_pass, 0_uint32, bindings, 2_uint32)
            else
                render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%smaa_blend_pipeline)
                call bind_fragment_samplers(render_pass, 0_uint32, bindings, 2_uint32)
            end if
        else if (smoothing) then
            call screen_pass(tone_plain_pipeline, self%finished, tone_samplers)
            uniforms%first = [pixel, 0.0_c_float, 0.0_c_float]
            bindings(1)%texture = self%finished
            color_target%texture = sdr_texture
            if (sdr_plain) then
                render_pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%sharp_smooth_pipeline)
            else
                render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%smooth_pipeline)
            end if
            call bind_fragment_samplers(render_pass, 0_uint32, bindings, 1_uint32)
        else
            color_target%texture = sdr_texture
            if (sdr_plain) then
                render_pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
                call sdl_bind_gpu_graphics_pipeline(render_pass, tone_plain_pipeline)
            else
                render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
                call sdl_bind_gpu_graphics_pipeline(render_pass, tone_pipeline)
            end if
            call bind_fragment_samplers(render_pass, 0_uint32, bindings, int(tone_samplers,uint32))
        end if
        if (settings%pixel_mode > 0) then
            call sdl_push_gpu_fragment_uniform_data(command_buffer,0_uint32,c_loc(canvas),int(c_sizeof(canvas),uint32))
        else if (with_lens) then
            lens%strength = [uniforms%first(1:2), settings%color%grain_strength, settings%color%aberration]
            lens%detail = [settings%color%grain_size, settings%color%grain_color, &
                real(target_width,c_float)/real(target_height,c_float), 1.0_c_float/real(target_height,c_float)]
            ! Bitübertragung statt überlaufender signed-Konvertierung; keine Float-Zeit und kein Draw-Zähler.
            do level = 1,2
                lens%phase(level) = int(ibits(settings%simulation_step,(level-1)*32,31),c_int32_t)
                if (btest(settings%simulation_step,level*32-1)) lens%phase(level) = ibset(lens%phase(level),31)
            end do
            lens%phase(3:4) = [173_c_int32_t, 0_c_int32_t]
            lens%border = [settings%border%strength, settings%border%inner, settings%border%outer, &
                settings%border%distortion]
            lens%border_color = [settings%border%color, 0.0_c_float]
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lens), &
                                                    int(c_sizeof(lens), uint32))
        else if (with_color .and. .not. with_view .and. .not. smoothing) then
            call push_grading()
        else
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), &
                                                    int(c_sizeof(uniforms), uint32))
        end if
        call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
        if (sdr_plain) then
            ! Das fertige Bild steht in sharp_image; das Nachschärfen schreibt es ins Ziel. Linien und Text kommen
            ! danach in denselben Durchgang, mit der Tiefe der Szene für die Linien.
            call sdl_end_gpu_render_pass(render_pass)
            ! Die Tiefe muss der Durchgang der Linien danach noch vorfinden.
            depth_target%store_op = merge(SDL_GPU_STOREOP_STORE, SDL_GPU_STOREOP_DONT_CARE, line_count > 0)
            call sharpen_pass(self%sharp_image, destination, .true., target_pixel)
            depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
            color_target%texture = destination
            color_target%load_op = SDL_GPU_LOADOP_LOAD
            render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        end if
        if (settings%pixel_mode > 0 .and. line_count > 0) call sdl_set_gpu_viewport(render_pass,pixel_view)
        call lines%draw(command_buffer, render_pass, line_count, view_projection, eye)
        if (settings%pixel_mode > 0 .and. line_count > 0) call sdl_set_gpu_viewport(render_pass,full_view)
        ! Der Text kommt zuletzt und bleibt unverändert scharf: in der Auflösung des Ziels, nicht der Szene. Ohne
        ! Oberfläche (Rechteck der Szene) übernimmt sie der Aufrufer über dem ganzen Fenster.
        if (want_overlay .and. gamma_ui) call overlay%draw_window(command_buffer, render_pass, &
            target_width,target_height,first_layer=first_window_layer)
        call sdl_end_gpu_render_pass(render_pass)
        ! Jetzt das Ausgabegamma ins Ziel (Bildschirmwert^g), danach gegebenenfalls die unveränderte Oberfläche.
        if (gamma_active) then
            gamma_word = [settings%display_gamma, 0.0_c_float, 0.0_c_float, 0.0_c_float]
            if (vision_active) gamma_word = [settings%display_gamma, real(settings%color_vision, c_float), &
                real(settings%color_vision_mode, c_float), settings%color_vision_strength]
            color_target%texture = target
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
            color_target%store_op = SDL_GPU_STOREOP_STORE
            render_pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(render_pass, merge(self%vision_pipeline, self%gamma_pipeline, &
                                                vision_active))
            bindings(1)%texture = self%gamma_source
            bindings(1)%sampler = self%linear_sampler
            call bind_fragment_samplers(render_pass, 0_uint32, bindings, 1_uint32)
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(gamma_word), 4_uint32 * 4_uint32)
            call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(render_pass)
            if (want_overlay .and. .not. gamma_ui) then
                color_target%load_op = SDL_GPU_LOADOP_LOAD
                depth_target%load_op = SDL_GPU_LOADOP_DONT_CARE
                depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
                render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
                call overlay%draw_window(command_buffer,render_pass,target_width,target_height,first_layer=first_window_layer)
                call sdl_end_gpu_render_pass(render_pass)
            end if
        end if

    contains

        ! Optikziel: das Leuchten mit seiner Stärke (ohne Leuchten schwarz), darüber die Elemente der Flares und der
        ! Schleier der Dauerblendung additiv. Belichtung: Elemente und Schleier tragen schon die manuelle (wie die
        ! Auswahl des Leuchtens), Automatik und EV kommen in der Tonwertkurve genau einmal dazu.
        subroutine draw_flares()
            type(c_ptr) :: pass
            type(sdl_gpu_texture_sampler_binding) :: seen

            if (with_glare) then
                ! Dauerblendung: der Schleier aller sichtbaren Quellen in sein eigenes Ziel (Viertel der Szene), wie die
                ! Elemente nach manueller Belichtung.
                color_target%texture = self%glare_glow
                color_target%load_op = SDL_GPU_LOADOP_CLEAR
                color_target%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
                pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
                glare_block%settings = [real(settings%glare_count, c_float), settings%glare_tangents, 0.0_c_float]
                glare_block%source = settings%glare_sources
                bindings(1)%texture = settings%flare_visibility
                bindings(1)%sampler = settings%flare_sampler
                call sdl_bind_gpu_graphics_pipeline(pass, self%glare_pipeline)
                call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(glare_block), &
                                                        int(c_sizeof(glare_block), uint32))
                call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
                call sdl_end_gpu_render_pass(pass)
            end if
            color_target%texture = self%flare_glow
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
            if (.not. with_bloom) then
                color_target%load_op = SDL_GPU_LOADOP_CLEAR
                color_target%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
            end if
            pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
            if (with_bloom) then
                bindings(1)%texture = self%bloom(1)
                if (with_dirt) bindings(1)%texture = self%dirt_glow
                bindings(1)%sampler = self%nearest_sampler
                uniforms%first = [settings%bloom_strength / real(BLOOM_LEVELS, c_float), 0.0_c_float, 0.0_c_float, &
                                  0.0_c_float]
                call sdl_bind_gpu_graphics_pipeline(pass, self%flare_base_pipeline)
                call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), &
                                                        int(c_sizeof(uniforms), uint32))
                call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            end if
            seen%texture = settings%flare_visibility
            seen%sampler = settings%flare_sampler
            if (settings%flare_count > 0) then
                flare_block%element = settings%flare_elements
                call sdl_bind_gpu_graphics_pipeline(pass, self%flare_pipeline)
                call sdl_bind_gpu_vertex_samplers(pass, 0_uint32, seen, 1_uint32)
                call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(flare_block), &
                                                      int(c_sizeof(flare_block), uint32))
                call sdl_draw_gpu_primitives(pass, 6_uint32, int(settings%flare_count, uint32), 0_uint32, 0_uint32)
            end if
            if (with_glare) then
                ! Der Schleier weich vergrößert dazu.
                bindings(1)%texture = self%glare_glow
                bindings(1)%sampler = self%nearest_sampler
                call sdl_bind_gpu_graphics_pipeline(pass, self%glare_add_pipeline)
                call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
                call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            end if
            call sdl_end_gpu_render_pass(pass)
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        end subroutine draw_flares

        subroutine push_grading()
            grading%tone = uniforms
            if (with_lut) then
                lut_grading%dither = [real(settings%color%dither_size,c_float), settings%color%dither_strength, &
                    merge(1.0_c_float,0.0_c_float,settings%looks%indexed)]
                lut_grading%dither_origin = [settings%dither_origin,0.0_c_float,0.0_c_float]
                lut_grading%color = grading
                lut_grading%looks = [real(settings%looks%sizes,c_float), &
                    settings%color%lut_weight,settings%color%lut_strength]
                if (settings%looks%handles(1) /= -1 .and. &
                    settings%looks%handles(1) == settings%looks%handles(2)) lut_grading%looks(2) = -1
                call sdl_push_gpu_fragment_uniform_data(command_buffer,0_uint32,c_loc(lut_grading), &
                    int(c_sizeof(lut_grading),uint32))
            else
                call sdl_push_gpu_fragment_uniform_data(command_buffer,0_uint32,c_loc(grading), &
                    int(c_sizeof(grading),uint32))
            end if
        end subroutine

        ! SMAA 1x bis vor das Mischen: Kanten aus finished nach smaa_edges (Löschen vorher, der Shader verwirft Bildpunkte
        ! ohne Kante), Mischgewichte nach smaa_weights. Danach liegen finished und die Gewichte auf den ersten beiden
        ! Plätzen, und uniforms trägt die Maße der Szene, wie das Mischen sie erwartet.
        subroutine smaa_weigh()
            uniforms%first = [pixel, real(width, c_float), real(height, c_float)]
            bindings(1)%texture = self%finished
            bindings(1)%sampler = self%linear_sampler
            color_target%load_op = SDL_GPU_LOADOP_CLEAR
            color_target%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
            call screen_pass(self%smaa_edges_pipeline, self%smaa_edges, 1)
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
            bindings(1)%texture = self%smaa_edges
            bindings(2)%texture = self%smaa_tables%area
            bindings(2)%sampler = self%linear_sampler
            ! Wie in der Referenz alle drei linear: Die Suche nutzt das bilineare Lesen der Kanten, die Tabellen
            ! werden an den Mitten ihrer Texel gelesen.
            bindings(3)%texture = self%smaa_tables%search
            bindings(3)%sampler = self%linear_sampler
            call screen_pass(self%smaa_weights_pipeline, self%smaa_weights, 3)
            bindings(1)%texture = self%finished
            bindings(2)%texture = self%smaa_weights
            bindings(2)%sampler = self%linear_sampler
        end subroutine smaa_weigh

        ! Ein Durchgang des Nachschärfens: liest source und schreibt into. attach_depth bindet die Tiefe des Ziels,
        ! damit Linien und Text danach im selben Durchgang kommen; sonst entsteht ein reines Farbzwischenbild.
        subroutine sharpen_pass(source, into, attach_depth, texel)
            type(c_ptr), intent(in) :: source, into
            logical, intent(in) :: attach_depth
            ! Größe eines Bildpunkts des Durchgangs in Texturkoordinaten (Zielgröße, mit Blickwirkungen Szenengröße).
            real(c_float), intent(in) :: texel(2)

            type(c_ptr) :: pass
            type(sdl_gpu_texture_sampler_binding) :: tap

            color_target%texture = into
            color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
            color_target%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
            if (attach_depth) then
                pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
                call sdl_bind_gpu_graphics_pipeline(pass, self%sharp_pipeline)
            else
                pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
                call sdl_bind_gpu_graphics_pipeline(pass, self%sharp_plain_pipeline)
            end if
            uniforms%first = [settings%sharpening, texel, 0.0_c_float]
            uniforms%second = 0.0_c_float
            tap%texture = source
            tap%sampler = self%linear_sampler
            call sdl_bind_gpu_fragment_samplers(pass, 0_uint32, tap, 1_uint32)
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), &
                                                    int(c_sizeof(uniforms), uint32))
            call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(pass)
            ! Zurück auf das Ziel dieses Abschlusses: mit Ausgabegamma das Zwischenbild, nie das Ziel selbst.
            color_target%texture = destination
        end subroutine sharpen_pass

        ! Untere Ebenen liegen direkt auf dem fertig tonwertkorrigierten Szenenbild.
        subroutine draw_internal_ui()
            type(sdl_gpu_color_target_info) :: color
            type(sdl_gpu_depth_stencil_target_info) :: depth
            type(c_ptr) :: pass
            color%texture=self%finished
            color%load_op=SDL_GPU_LOADOP_LOAD
            color%store_op=SDL_GPU_STOREOP_STORE
            if (separate_hud) then
                color%texture = self%pixel_hud
                color%load_op = SDL_GPU_LOADOP_CLEAR
                color%clear_color = sdl_fcolor(0.,0.,0.,0.)
            end if
            depth%texture=depth_texture
            depth%load_op=SDL_GPU_LOADOP_LOAD
            depth%store_op=SDL_GPU_STOREOP_STORE
            depth%stencil_load_op=SDL_GPU_LOADOP_DONT_CARE
            depth%stencil_store_op=SDL_GPU_STOREOP_DONT_CARE
            pass=sdl_begin_gpu_render_pass(command_buffer,color,1_uint32,depth)
            call overlay%draw_window(command_buffer,pass,width,height,last_layer=overlay%scene_layer,scene_pixels=.true.)
            call sdl_end_gpu_render_pass(pass)
        end subroutine

        ! Ein Durchgang über das ganze Bild in die Textur into, ohne Tiefe, mit den ersten count Texturen aus
        ! bindings und den Zahlen aus uniforms.
        subroutine screen_pass(pipeline, into, count)
            type(c_ptr), intent(in) :: pipeline, into
            integer, intent(in) :: count

            type(c_ptr) :: pass

            color_target%texture = into
            pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(pass, pipeline)
            call bind_fragment_samplers(pass, 0_uint32, bindings, int(count, uint32))
            if (with_color .and. c_associated(pipeline, tone_plain_pipeline)) then
                call push_grading()
            else
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), &
                                                        int(c_sizeof(uniforms), uint32))
            end if
            call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(pass)
            ! Wie in sharpen_pass: Die Wege danach (SMAA, Blickwirkungen, Linse) zeichnen in dieses Ziel; mit
            ! Ausgabegamma ist es das Zwischenbild (sonst bliebe es schwarz, die Welt mit).
            color_target%texture = destination
        end subroutine screen_pass

    end subroutine finish

    ! Kleiner Abschluss ohne zeitlichen Stand und Overlay, mit denselben Ton-/FXAA-Pipelines wie im Hauptbild.
    ! Pipelines des Abschlusses einer Bühnenansicht (tonemap_stage, fxaa_stage); scheitert es, meldet es einmal
    ! und bleibt falsch bis destroy.
    logical function ensure_stage(self) result(ok)
        class(post_chain), intent(inout) :: self

        ok = c_associated(self%tone_stage_pipeline) .and. c_associated(self%tone_stage_plain_pipeline) &
             .and. c_associated(self%smooth_stage_pipeline)
        if (ok .or. self%stage_failed) return
        self%tone_stage_pipeline = create_screen_pipeline(self%device, "build/shaders/tonemap_stage.frag.spv", &
                                                          self%color_format, self%depth_format, samplers=4)
        self%tone_stage_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/tonemap_stage.frag.spv", &
                                                                self%color_format, self%depth_format, samplers=4, &
                                                                with_depth=.false.)
        self%smooth_stage_pipeline = create_screen_pipeline(self%device, "build/shaders/fxaa_stage.frag.spv", &
                                                            self%color_format, self%depth_format, samplers=1)
        ok = c_associated(self%tone_stage_pipeline) .and. c_associated(self%tone_stage_plain_pipeline) &
             .and. c_associated(self%smooth_stage_pipeline)
        if (.not. ok) then
            self%stage_failed = .true.
            print '(a)', "Bühnenansicht: Pipelines des Abschlusses fehlen; die Bühne bleibt leer."
        end if
    end function ensure_stage

    ! stage: Abschluss einer Bühnenansicht; das Bild trägt die Deckung im Alpha, vormultipliziert.
    subroutine finish_secondary(self, commands, scene, depth, finished, image, width, height, exposure, tone, aa, look, stage)
        class(post_chain), intent(in) :: self
        type(c_ptr), intent(in) :: commands, scene, depth, finished, image
        integer, intent(in) :: width, height, tone
        real(c_float), intent(in) :: exposure
        logical, intent(in) :: aa
        integer, intent(in), optional :: look
        logical, intent(in), optional :: stage
        type(c_ptr) :: tone_with_depth, tone_plain, smooth
        logical :: staged

        type(sdl_gpu_color_target_info) :: target
        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(sdl_gpu_texture_sampler_binding) :: bindings(4)
        type(pass_uniforms), target :: uniforms
        type(c_ptr) :: pass

        target%load_op = SDL_GPU_LOADOP_DONT_CARE
        target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%texture = depth
        depth_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        bindings%texture = scene
        bindings%sampler = self%linear_sampler
        uniforms%first = [exposure, real(tone, c_float), 0.0_c_float, 0.0_c_float]
        uniforms%second = [0.0_c_float, 0.3_c_float, 8.0_c_float, 0.0_c_float]
        if (tone == 3) then
            if (present(look)) uniforms%second(4) = real(look, c_float)
        end if
        staged = .false.
        if (present(stage)) staged = stage
        tone_with_depth = self%tone_pipeline
        tone_plain = self%tone_plain_pipeline
        smooth = self%smooth_pipeline
        if (staged) then
            tone_with_depth = self%tone_stage_pipeline
            tone_plain = self%tone_stage_plain_pipeline
            smooth = self%smooth_stage_pipeline
        end if
        if (aa) then
            target%texture = finished
            pass = begin_render_pass(commands, target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(pass, tone_plain)
            call bind_fragment_samplers(pass, 0_uint32, bindings, 4_uint32)
            call sdl_push_gpu_fragment_uniform_data(commands, 0_uint32, c_loc(uniforms), int(c_sizeof(uniforms), uint32))
            call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(pass)
            bindings(1)%texture = finished
            uniforms%first = [1.0_c_float / real(width, c_float), 1.0_c_float / real(height, c_float), &
                              0.0_c_float, 0.0_c_float]
        end if
        target%texture = image
        pass = sdl_begin_gpu_render_pass(commands, target, 1_uint32, depth_target)
        if (aa) then
            call sdl_bind_gpu_graphics_pipeline(pass, smooth)
            call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
        else
            call sdl_bind_gpu_graphics_pipeline(pass, tone_with_depth)
            call bind_fragment_samplers(pass, 0_uint32, bindings, 4_uint32)
        end if
        call sdl_push_gpu_fragment_uniform_data(commands, 0_uint32, c_loc(uniforms), int(c_sizeof(uniforms), uint32))
        call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
        call sdl_end_gpu_render_pass(pass)
    end subroutine finish_secondary

    ! SMAA 1x auf Auftrag: Pipelines und Nachschlagetexturen beim ersten Mal, Kanten- und Gewichtsbild in der Größe
    ! der Szene (width x height), mit need_work dazu das Arbeitsbild zum Vergrößern. Scheitert etwas, meldet es eine
    ! Zeile und bleibt bis destroy bei FXAA.
    function ensure_smaa(self, width, height, need_work) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical, intent(in) :: need_work
        logical :: ok

        ok = .false.
        if (self%smaa_failed) return
        call smaa_pipelines(self)
        if (.not. c_associated(self%smaa_edges)) then
            self%smaa_edges = target_texture(self%device, EDGES_FORMAT, width, height)
            self%smaa_weights = target_texture(self%device, WEIGHTS_FORMAT, width, height)
        end if
        if (need_work .and. .not. c_associated(self%smaa_work)) &
            self%smaa_work = target_texture(self%device, self%color_format, width, height)
        ok = c_associated(self%smaa_edges_pipeline) .and. c_associated(self%smaa_weights_pipeline) &
             .and. c_associated(self%smaa_blend_pipeline) .and. c_associated(self%smaa_blend_plain_pipeline) &
             .and. c_associated(self%smaa_scale_pipeline) .and. c_associated(self%smaa_scale_plain_pipeline) &
             .and. c_associated(self%smaa_edges) .and. c_associated(self%smaa_weights)
        if (need_work) ok = ok .and. c_associated(self%smaa_work)
        if (.not. ok) then
            print '(2a)', "SMAA nicht verfügbar, Kanten bleiben bei FXAA: Pipeline oder Zwischenbild fehlt: ", sdl_get_error()
        else
            ok = self%smaa_tables%load(self%device)
        end if
        self%smaa_failed = .not. ok
    end function ensure_smaa

    ! Pipelines von SMAA beim ersten Mal (ensure_smaa, prepare_pipelines).
    subroutine smaa_pipelines(self)
        class(post_chain), intent(inout) :: self

        if (.not. c_associated(self%smaa_edges_pipeline)) then
            self%smaa_edges_pipeline = create_screen_pipeline(self%device, "build/shaders/smaa_edges.frag.spv", &
                EDGES_FORMAT, self%depth_format, samplers=1, with_depth=.false.)
            self%smaa_weights_pipeline = create_screen_pipeline(self%device, "build/shaders/smaa_weights.frag.spv", &
                WEIGHTS_FORMAT, self%depth_format, samplers=3, with_depth=.false.)
            self%smaa_blend_pipeline = create_screen_pipeline(self%device, "build/shaders/smaa_blend.frag.spv", &
                self%color_format, self%depth_format, samplers=2)
            self%smaa_blend_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/smaa_blend.frag.spv", &
                self%color_format, self%depth_format, samplers=2, with_depth=.false.)
            self%smaa_scale_pipeline = create_screen_pipeline(self%device, "build/shaders/smaa_scale.frag.spv", &
                self%color_format, self%depth_format, samplers=1)
            self%smaa_scale_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/smaa_scale.frag.spv", &
                self%color_format, self%depth_format, samplers=1, with_depth=.false.)
        end if
    end subroutine smaa_pipelines

    ! Nachschärfen auf Auftrag: Pipelines beim ersten Mal, das Zwischenbild in der Größe width x height. Mit
    ! Blickwirkungen ist das die Größe der Szene, sonst die des Ziels; ändert sich das, wird es neu angelegt.
    ! Scheitert etwas, meldet es eine Zeile und zeichnet bis destroy ohne Nachschärfen weiter.
    function ensure_sharp(self, width, height) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical :: ok

        ok = .false.
        if (self%sharp_failed) return
        call sharp_pipelines(self)
        if (.not. c_associated(self%sharp_image) .or. self%sharp_width /= width .or. self%sharp_height /= height) then
            if (c_associated(self%sharp_image)) call sdl_release_gpu_texture(self%device, self%sharp_image)
            self%sharp_image = target_texture(self%device, self%color_format, width, height)
            self%sharp_width = width
            self%sharp_height = height
        end if
        ok = c_associated(self%sharp_pipeline) .and. c_associated(self%sharp_plain_pipeline) &
             .and. c_associated(self%sharp_smooth_pipeline) .and. c_associated(self%sharp_image)
        if (.not. ok) then
            print '(2a)', "Nachschärfen nicht verfügbar, Bild ohne CAS: Pipeline oder Zwischenbild fehlt: ", sdl_get_error()
            self%sharp_failed = .true.
        end if
    end function ensure_sharp

    subroutine sharp_pipelines(self)
        class(post_chain), intent(inout) :: self

        if (.not. c_associated(self%sharp_pipeline)) then
            self%sharp_pipeline = create_screen_pipeline(self%device, "build/shaders/cas.frag.spv", self%color_format, &
                                                         self%depth_format, samplers=1)
            self%sharp_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/cas.frag.spv", &
                                                               self%color_format, self%depth_format, samplers=1, &
                                                               with_depth=.false.)
            self%sharp_smooth_pipeline = create_screen_pipeline(self%device, "build/shaders/fxaa.frag.spv", &
                                                                self%color_format, self%depth_format, samplers=1, &
                                                                with_depth=.false.)
        end if
    end subroutine sharp_pipelines

    ! Linsendreck auf Auftrag: Pipeline beim ersten Mal, das Ziel in der Größe der ersten Leuchtstufe (width x height).
    ! Scheitert etwas, meldet es eine Zeile und zeichnet bis destroy ohne Dreck weiter.
    function ensure_dirt(self, width, height) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical :: ok

        ok = .false.
        if (self%dirt_failed) return
        call dirt_pipeline(self)
        if (.not. c_associated(self%dirt_glow)) self%dirt_glow = target_texture(self%device, BRIGHT_FORMAT, width, height)
        ok = c_associated(self%dirt_pipeline) .and. c_associated(self%dirt_glow)
        if (.not. ok) then
            print '(2a)', "Linsendreck nicht verfügbar, Bild ohne Dreck: Pipeline oder Zwischenbild fehlt: ", sdl_get_error()
            self%dirt_failed = .true.
        end if
    end function ensure_dirt

    subroutine dirt_pipeline(self)
        class(post_chain), intent(inout) :: self

        if (.not. c_associated(self%dirt_pipeline)) &
            self%dirt_pipeline = create_screen_pipeline(self%device, "build/shaders/lens_dirt.frag.spv", BRIGHT_FORMAT, &
                                                        self%depth_format, samplers=2, with_depth=.false.)
    end subroutine dirt_pipeline

    ! Gezielte Flares auf Auftrag: zwei Pipelines beim ersten Mal, das Optikziel in der Größe der ersten Leuchtstufe
    ! (width x height). Scheitert etwas, meldet es eine Zeile und zeichnet bis destroy ohne Flares weiter.
    function ensure_flares(self, width, height) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical :: ok

        ok = .false.
        if (self%flares_failed) return
        if (.not. c_associated(self%flare_pipeline)) then
            self%flare_base_pipeline = create_screen_pipeline(self%device, "build/shaders/flare_base.frag.spv", &
                                                              BRIGHT_FORMAT, self%depth_format, samplers=1, with_depth=.false.)
            self%flare_pipeline = create_screen_pipeline(self%device, "build/shaders/flare.frag.spv", BRIGHT_FORMAT, &
                                                         self%depth_format, samplers=0, with_depth=.false., &
                                                         additive=.true., uniform_buffers=0, &
                                                         vertex_path="build/shaders/flare.vert.spv", vertex_samplers=1, &
                                                         vertex_uniform_buffers=1)
        end if
        if (.not. c_associated(self%flare_glow)) self%flare_glow = target_texture(self%device, BRIGHT_FORMAT, width, height)
        ok = c_associated(self%flare_base_pipeline) .and. c_associated(self%flare_pipeline) .and. c_associated(self%flare_glow)
        if (.not. ok) then
            print '(2a)', "Gezielte Flares nicht verfügbar, Bild ohne Flares: Pipeline oder Zwischenbild fehlt: ", &
                sdl_get_error()
            self%flares_failed = .true.
        end if
    end function ensure_flares

    ! Dauerblendung auf Auftrag: zwei Pipelines beim ersten Mal (Schleier in sein Ziel, Ziel additiv ins Optikziel der
    ! Flares), das Ziel in der Größe width x height (Viertel der Szene). Scheitert etwas, meldet es eine Zeile und
    ! zeichnet bis destroy ohne Schleier weiter.
    function ensure_glare(self, width, height) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical :: ok

        ok = .false.
        if (self%glare_failed) return
        if (.not. c_associated(self%glare_pipeline)) then
            self%glare_pipeline = create_screen_pipeline(self%device, "build/shaders/glare.frag.spv", GLARE_FORMAT, &
                                                         self%depth_format, samplers=1, with_depth=.false.)
            self%glare_add_pipeline = create_screen_pipeline(self%device, "build/shaders/glare_add.frag.spv", &
                                                             BRIGHT_FORMAT, self%depth_format, samplers=1, &
                                                             with_depth=.false., additive=.true., uniform_buffers=0)
        end if
        if (.not. c_associated(self%glare_glow)) self%glare_glow = target_texture(self%device, GLARE_FORMAT, width, height)
        ok = c_associated(self%glare_pipeline) .and. c_associated(self%glare_add_pipeline) .and. &
            c_associated(self%glare_glow)
        if (.not. ok) then
            print '(2a)', "Dauerblendung nicht verfügbar, Bild ohne Schleier: Pipeline oder Zwischenbild fehlt: ", &
                sdl_get_error()
            self%glare_failed = .true.
        end if
    end function ensure_glare

    ! Mit Szenenrechteck (set-viewport) zeichnet der Renderer Rechteck und Oberfläche erst in dieses Bild in
    ! Fenstergröße, vision_window filtert es dann ins Ziel. So geht die Oberfläche bei :ui true mit, wie im Vollbild.
    ! Liefert das Bild oder null (dann bleibt es beim Weg ohne Filter der Oberfläche).
    function window_canvas(self, width, height) result(texture)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        type(c_ptr) :: texture

        texture = c_null_ptr
        if (width <= 0 .or. height <= 0) return
        if (.not. ensure_vision(self)) return
        if (.not. c_associated(self%window_source) .or. any(self%window_size /= [width, height])) then
            call self%drop_canvas()
            self%window_source = target_texture(self%device, self%color_format, width, height)
            self%window_size = [width, height]
        end if
        texture = self%window_source
        if (.not. c_associated(texture)) print '(a)', "Farbfilter: Zwischenbild des Fensters fehlt."
    end function window_canvas

    subroutine drop_canvas(self)
        class(post_chain), intent(inout) :: self

        if (c_associated(self%window_source)) call sdl_release_gpu_texture(self%device, self%window_source)
        self%window_source = c_null_ptr
        self%window_size = 0
    end subroutine drop_canvas

    ! Farbfilter, danach Ausgabegamma, von window_canvas ins Ziel: dieselbe Folge wie im Vollbild.
    ! kind, mode, strength und gamma wie in post_settings.
    subroutine vision_window(self, command_buffer, target, kind, mode, strength, gamma)
        class(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, target
        integer, intent(in) :: kind, mode
        real(c_float), intent(in) :: strength, gamma

        type(sdl_gpu_color_target_info) :: color_target
        type(sdl_gpu_texture_sampler_binding) :: bindings(1)
        real(c_float), target :: word(4)
        type(c_ptr) :: pass

        if (.not. (c_associated(self%window_source) .and. c_associated(self%vision_pipeline))) return
        word = [gamma, real(kind, c_float), real(mode, c_float), strength]
        color_target%texture = target
        color_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        color_target%store_op = SDL_GPU_STOREOP_STORE
        pass = begin_render_pass(command_buffer, color_target, 1_uint32, c_null_ptr)
        if (.not. c_associated(pass)) return
        call sdl_bind_gpu_graphics_pipeline(pass, self%vision_pipeline)
        bindings(1)%texture = self%window_source
        bindings(1)%sampler = self%linear_sampler
        call bind_fragment_samplers(pass, 0_uint32, bindings, 1_uint32)
        call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(word), 4_uint32 * 4_uint32)
        call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
        call sdl_end_gpu_render_pass(pass)
    end subroutine vision_window

    ! Pipeline des Farbfilters bei Farbsehschwäche (shaders/color_vision.frag, gleicher Vertrag wie das Gamma: ein
    ! Sampler, ein Uniformblock aus vier Zahlen). Entsteht beim ersten Gebrauch; scheitert sie, bleibt das Bild ohne
    ! Filter (eine Zeile) und der nächste Aufruf versucht es erneut.
    function ensure_vision(self) result(ok)
        class(post_chain), intent(inout) :: self
        logical :: ok

        ok = c_associated(self%vision_pipeline)
        if (ok) return
        self%vision_pipeline = create_screen_pipeline(self%device, "build/shaders/color_vision.frag.spv", &
            self%color_format, self%depth_format, 1, .false., uniform_buffers=1)
        ok = c_associated(self%vision_pipeline)
        if (.not. ok) print '(a)', "Farbfilter: Pipeline fehlt; das Bild bleibt ohne Filter."
    end function ensure_vision

    ! Eigener später Abschluss, nur auf Auftrag. Bei Blickwirkungen ersetzt er deren letzten Pass.
    ! Zwischenbild und Pipeline des Ausgabegammas in Zielgröße; entsteht beim ersten Gebrauch und je Größe neu.
    ! Scheitert etwas, bleibt das Bild ohne Gamma (eine Zeile) und der nächste Aufruf versucht es erneut.
    function ensure_gamma(self, width, height) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical :: ok

        if (width <= 0 .or. height <= 0) then
            ok = .false.
            return
        end if
        if (.not. c_associated(self%gamma_pipeline)) then
            call gamma_pipeline(self)
            if (.not. c_associated(self%gamma_pipeline)) then
                print '(a)', "Ausgabegamma: Pipeline fehlt; das Bild bleibt ohne Gamma."
                ok = .false.
                return
            end if
        end if
        if (c_associated(self%gamma_source) .and. self%gamma_width == width .and. self%gamma_height == height) then
            ok = .true.
            return
        end if
        if (c_associated(self%gamma_source)) call sdl_release_gpu_texture(self%device, self%gamma_source)
        self%gamma_source = target_texture(self%device, self%color_format, width, height)
        self%gamma_width = width
        self%gamma_height = height
        ok = c_associated(self%gamma_source)
        if (.not. ok) print '(a)', "Ausgabegamma: Zwischenbild fehlt; das Bild bleibt ohne Gamma."
    end function ensure_gamma

    subroutine gamma_pipeline(self)
        class(post_chain), intent(inout) :: self

        if (.not. c_associated(self%gamma_pipeline)) &
            self%gamma_pipeline = create_screen_pipeline(self%device, "build/shaders/display_gamma.frag.spv", &
                self%color_format, self%depth_format, 1, .false., uniform_buffers=1)
    end subroutine gamma_pipeline

    subroutine ensure_lens(self, width, height, need_base)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical, intent(in) :: need_base
        call lens_pipelines(self)
        if (need_base) then
            if (.not. c_associated(self%lens_base)) &
                self%lens_base = target_texture(self%device, self%color_format, width, height)
            if (.not. c_associated(self%lens_base)) error stop "Linsenbild: Zwischenbild fehlt"
        end if
        if (.not. c_associated(self%lens_pipeline) .or. .not. c_associated(self%lens_smooth)) &
            error stop "Linsenbild: Pipeline oder Zwischenbild fehlt"
    end subroutine ensure_lens

    subroutine lens_pipelines(self)
        class(post_chain), intent(inout) :: self

        if (.not. c_associated(self%lens_pipeline)) then
            self%lens_pipeline = create_screen_pipeline(self%device, "build/shaders/lens_finish.frag.spv", &
                self%color_format, self%depth_format, samplers=3)
            self%lens_smooth = create_screen_pipeline(self%device, "build/shaders/fxaa.frag.spv", &
                self%color_format, self%depth_format, samplers=1, with_depth=.false.)
        end if
    end subroutine lens_pipelines

    subroutine ensure_lut(self)
        class(post_chain), intent(inout) :: self
        if (.not. c_associated(self%lut_pipeline)) &
            self%lut_pipeline = create_screen_pipeline(self%device,"build/shaders/tonemap_lut.frag.spv", &
                self%color_format,self%depth_format,samplers=6)
        if (.not. c_associated(self%lut_plain_pipeline)) &
            self%lut_plain_pipeline = create_screen_pipeline(self%device,"build/shaders/tonemap_lut.frag.spv", &
                self%color_format,self%depth_format,samplers=6,with_depth=.false.)
        if (.not. c_associated(self%lut_pipeline) .or. .not. c_associated(self%lut_plain_pipeline)) &
            error stop "Farblook: Tonpipeline fehlt"
    end subroutine
    ! Legt vor dem Bild die Pipelines an, die occlude und finish mit diesen Einstellungen beim ersten Gebrauch anlegten
    ! (dieselben Bedingungen; ohne die Zwischenbilder, deren Größe erst das Bild kennt). Flares und Dauerblendung
    ! entscheiden sich erst im Bild und bleiben dort.
    ! window_vision: Der Fensterdurchgang filtert (window_canvas); scaled: Die Szene ist kleiner als das Ziel (Tiefe
    ! in Zielgröße, resize).
    subroutine prepare_pipelines(self, settings, window_vision, scaled)
        class(post_chain), intent(inout) :: self
        type(post_settings), intent(in) :: settings
        logical, intent(in) :: window_vision, scaled

        logical :: gamma_active, with_lut, ok

        if (settings%occlusion_strength > 0.0_c_float) call self%cortao%prepare()
        if (window_vision) ok = ensure_vision(self)
        if (scaled .and. .not. c_associated(self%depth_fill_pipeline)) &
            self%depth_fill_pipeline = create_screen_pipeline(self%device, "build/shaders/depth_fill.frag.spv", &
                                                              self%color_format, self%depth_format, samplers=1, &
                                                              uniform_buffers=0, depth_only=.true.)
        ! Pixelansicht: beide Fassungen des Hochskalierens (die mit eigener Ebene der Oberfläche entscheidet das Bild).
        if (settings%pixel_mode > 0) then
            if (.not. c_associated(self%upscale_pipeline)) self%upscale_pipeline = create_screen_pipeline( &
                self%device, "build/shaders/upscale.frag.spv", self%color_format, self%depth_format, samplers=1)
            if (.not. c_associated(self%upscale_hud_pipeline)) self%upscale_hud_pipeline = create_screen_pipeline( &
                self%device, "build/shaders/upscale_hud.frag.spv", self%color_format, self%depth_format, samplers=2)
        end if
        gamma_active = settings%display_gamma > 0.0_c_float .and. settings%display_gamma /= 1.0_c_float
        if (settings%color_vision > 0 .and. settings%color_vision_strength > 0.0_c_float) then
            if (ensure_vision(self)) gamma_active = .true.
        end if
        if (gamma_active) call gamma_pipeline(self)
        if (settings%auto_exposure .and. .not. (settings%still .and. self%history_valid)) then
            ok = ensure_exposure(self)
            if (ok .and. settings%exposure_adaptation%enabled .and. &
                settings%exposure_adaptation%metering == METER_PERCENTILE) ok = ensure_percentile(self)
        end if
        with_lut = settings%color%lut_strength > 0 .and. any(settings%looks%sizes > 0)
        if (with_lut) call ensure_lut(self)
        if (settings%color%active() .and. .not. with_lut) ok = ensure_color(self)
        if (settings%view_blur > 0.0_c_float .or. settings%afterimage > 0.0_c_float) call view_pipelines(self)
        if (settings%color%grain_strength > 0 .or. settings%color%aberration > 0 .or. settings%border%strength > 0 &
            .or. settings%border%distortion /= 0) call lens_pipelines(self)
        if (settings%sharpening > 0.0_c_float .and. .not. self%sharp_failed) call sharp_pipelines(self)
        if (settings%edge_filter == EDGE_SMAA .and. .not. self%smaa_failed) call smaa_pipelines(self)
        if (settings%bloom_strength > 0.0_c_float .and. settings%lens_dirt > 0.0_c_float .and. &
            c_associated(settings%lens_dirt_mask) .and. .not. self%dirt_failed) call dirt_pipeline(self)
    end subroutine prepare_pipelines

    ! Eigener 32-Bit-Verlauf nur für die ausdrücklich gewählte Adaption, auch über Resize hinweg.
    function ensure_exposure(self) result(ok)
        class(post_chain), intent(inout) :: self
        logical :: ok
        integer :: i
        ok=.false.
        if(self%exposure_failed) return
        if(.not.c_associated(self%exposure_pipeline)) then
            self%exposure_pipeline=create_screen_pipeline(self%device,'build/shaders/adapt_exposure.frag.spv', &
                SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT,self%depth_format,samplers=2,with_depth=.false.)
        end if
        do i=1,2
            if(.not.c_associated(self%exposure_history(i))) self%exposure_history(i)= &
                target_texture(self%device,SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT,1,1)
        end do
        ok=c_associated(self%exposure_pipeline) .and. c_associated(self%exposure_history(1)) &
            .and. c_associated(self%exposure_history(2))
        if(.not.ok) then
            self%exposure_failed=.true.
            print '(2a)', 'Belichtungsadaption nicht verfügbar: ',sdl_get_error()
        end if
    end function

    ! Messung mit Ausreißergrenze, erst bei Wahl; scheitert die Anlage, misst der neue Weg weiter das Mittel.
    function ensure_percentile(self) result(ok)
        class(post_chain), intent(inout) :: self
        logical :: ok
        ok=.false.
        if(self%percentile_failed) return
        if(.not.c_associated(self%histogram_pipeline)) self%histogram_pipeline=create_screen_pipeline(self%device, &
            'build/shaders/exposure_histogram.frag.spv',SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT, &
            self%depth_format,samplers=1,with_depth=.false.)
        if(.not.c_associated(self%percentile_pipeline)) self%percentile_pipeline=create_screen_pipeline(self%device, &
            'build/shaders/adapt_exposure_percentile.frag.spv',SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT, &
            self%depth_format,samplers=2,with_depth=.false.)
        if(.not.c_associated(self%histogram)) self%histogram= &
            target_texture(self%device,SDL_GPU_TEXTUREFORMAT_R32G32B32A32_FLOAT,HISTOGRAM_BINS,1)
        ok=c_associated(self%histogram_pipeline) .and. c_associated(self%percentile_pipeline) &
            .and. c_associated(self%histogram)
        if(.not.ok) then
            self%percentile_failed=.true.
            print '(2a)', 'Belichtungsmessung mit Ausreißergrenze nicht verfügbar, Mittel aller Felder: ',sdl_get_error()
        end if
    end function

    ! Erst bei neuer Farbangabe: keine neuen GPU-Objekte im alten Neutralweg.
    function ensure_color(self) result(ok)
        class(post_chain), intent(inout) :: self
        logical :: ok
        ok = .false.
        if (self%color_failed) return
        if (.not. c_associated(self%color_pipeline)) then
            self%color_pipeline = create_screen_pipeline(self%device, "build/shaders/tonemap_color.frag.spv", &
                self%color_format, self%depth_format, samplers=4)
        end if
        if (.not. c_associated(self%color_plain_pipeline)) then
            self%color_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/tonemap_color.frag.spv", &
                self%color_format, self%depth_format, samplers=4, with_depth=.false.)
        end if
        ok = c_associated(self%color_pipeline) .and. c_associated(self%color_plain_pipeline)
        if (.not. ok) then
            self%color_failed = .true.
            print '(2a)', "Farbkorrektur, Pipeline fehlt: ", sdl_get_error()
        end if
    end function ensure_color

    ! Keine zusätzlichen Objekte im abgeschalteten Weg. Pipelines bleiben bis destroy, Arbeitsbilder bis resize.
    function ensure_view(self, width, height) result(ok)
        class(post_chain), intent(inout) :: self
        integer, intent(in) :: width, height
        logical :: ok

        call view_pipelines(self)
        if (.not. c_associated(self%view_base)) then
            self%view_base = target_texture(self%device, self%color_format, width, height)
            self%soft_first = target_texture(self%device, self%color_format, width, height)
            self%soft_second = target_texture(self%device, self%color_format, width, height)
        end if
        ok = c_associated(self%view_pipeline) .and. c_associated(self%view_plain_pipeline) &
             .and. c_associated(self%blur_pipeline) .and. c_associated(self%smooth_plain_pipeline) &
             .and. c_associated(self%view_base) .and. c_associated(self%soft_first) .and. c_associated(self%soft_second)
        if (.not. ok) error stop "Blickwirkungen: Pipeline oder Zwischenbild fehlt"
    end function ensure_view

    subroutine view_pipelines(self)
        class(post_chain), intent(inout) :: self

        if (.not. c_associated(self%view_pipeline)) then
            self%view_pipeline = create_screen_pipeline(self%device, "build/shaders/view_mix.frag.spv", &
                                                       self%color_format, self%depth_format, samplers=3)
            self%view_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/view_mix.frag.spv", &
                                                             self%color_format, self%depth_format, samplers=3, &
                                                             with_depth=.false.)
            self%blur_pipeline = create_screen_pipeline(self%device, "build/shaders/view_blur.frag.spv", &
                                                       self%color_format, self%depth_format, samplers=1, &
                                                       with_depth=.false.)
            self%smooth_plain_pipeline = create_screen_pipeline(self%device, "build/shaders/fxaa.frag.spv", &
                                                               self%color_format, self%depth_format, samplers=1, &
                                                               with_depth=.false.)
        end if
    end subroutine view_pipelines

    ! Tauscht die Zwischenbilder der Kette mit einem gehaltenen Satz (zweimal gerufen ist alles wie vorher).
    subroutine swap_targets(self, store)
        class(post_chain), intent(inout) :: self
        type(post_targets), intent(inout) :: store

        type(post_targets) :: held

        held%lens_base = self%lens_base
        held%sharp_image = self%sharp_image
        held%dirt_glow = self%dirt_glow
        held%flare_glow = self%flare_glow
        held%glare_glow = self%glare_glow
        held%view_base = self%view_base
        held%soft_first = self%soft_first
        held%soft_second = self%soft_second
        held%smaa_edges = self%smaa_edges
        held%smaa_weights = self%smaa_weights
        held%smaa_work = self%smaa_work
        held%photo_pad = self%photo_pad
        held%finished = self%finished
        held%pixel_hud = self%pixel_hud
        held%pixel_world = self%pixel_world
        held%target_depth = self%target_depth
        held%bloom = self%bloom
        held%sharp_width = self%sharp_width
        held%sharp_height = self%sharp_height
        held%width = self%width
        held%height = self%height
        held%target_width = self%target_width
        held%target_height = self%target_height
        self%lens_base = store%lens_base
        self%sharp_image = store%sharp_image
        self%dirt_glow = store%dirt_glow
        self%flare_glow = store%flare_glow
        self%glare_glow = store%glare_glow
        self%view_base = store%view_base
        self%soft_first = store%soft_first
        self%soft_second = store%soft_second
        self%smaa_edges = store%smaa_edges
        self%smaa_weights = store%smaa_weights
        self%smaa_work = store%smaa_work
        self%photo_pad = store%photo_pad
        self%finished = store%finished
        self%pixel_hud = store%pixel_hud
        self%pixel_world = store%pixel_world
        self%target_depth = store%target_depth
        self%bloom = store%bloom
        self%sharp_width = store%sharp_width
        self%sharp_height = store%sharp_height
        self%width = store%width
        self%height = store%height
        self%target_width = store%target_width
        self%target_height = store%target_height
        ! Die Verdeckung tauscht ihre eigenen Zwischenbilder; der Satz der Kette geht mit held in store.
        call self%cortao%swap_targets(store%cortao)
        held%cortao = store%cortao
        store = held
    end subroutine swap_targets

    ! Gibt einen gehaltenen Satz frei (die eigenen Zwischenbilder der Kette bleiben).
    subroutine release_targets(self, store, device)
        class(post_chain), intent(inout) :: self
        type(post_targets), intent(inout) :: store
        type(c_ptr), intent(in) :: device

        call self%swap_targets(store)
        call release_textures(self, device)
        self%width = 0
        self%height = 0
        self%target_width = 0
        self%target_height = 0
        call self%swap_targets(store)
    end subroutine release_targets

    subroutine release_textures(self, device)
        type(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        integer :: level

        call self%cortao%release_targets()
        if (c_associated(self%lens_base)) call sdl_release_gpu_texture(device, self%lens_base)
        self%lens_base = c_null_ptr
        if (c_associated(self%sharp_image)) call sdl_release_gpu_texture(device, self%sharp_image)
        self%sharp_image = c_null_ptr
        self%sharp_width = 0
        self%sharp_height = 0
        if (c_associated(self%dirt_glow)) call sdl_release_gpu_texture(device, self%dirt_glow)
        self%dirt_glow = c_null_ptr
        if (c_associated(self%flare_glow)) call sdl_release_gpu_texture(device, self%flare_glow)
        self%flare_glow = c_null_ptr
        if (c_associated(self%glare_glow)) call sdl_release_gpu_texture(device, self%glare_glow)
        self%glare_glow = c_null_ptr
        if (c_associated(self%view_base)) call sdl_release_gpu_texture(device, self%view_base)
        if (c_associated(self%soft_first)) call sdl_release_gpu_texture(device, self%soft_first)
        if (c_associated(self%soft_second)) call sdl_release_gpu_texture(device, self%soft_second)
        self%view_base = c_null_ptr
        self%soft_first = c_null_ptr
        self%soft_second = c_null_ptr
        if (c_associated(self%smaa_edges)) call sdl_release_gpu_texture(device, self%smaa_edges)
        if (c_associated(self%smaa_weights)) call sdl_release_gpu_texture(device, self%smaa_weights)
        if (c_associated(self%smaa_work)) call sdl_release_gpu_texture(device, self%smaa_work)
        self%smaa_edges = c_null_ptr
        self%smaa_weights = c_null_ptr
        self%smaa_work = c_null_ptr
        if (c_associated(self%finished)) call sdl_release_gpu_texture(device, self%finished)
        if (c_associated(self%target_depth)) call sdl_release_gpu_texture(device, self%target_depth)
        self%target_depth = c_null_ptr
        do level = 1, BLOOM_LEVELS
            if (c_associated(self%bloom(level))) call sdl_release_gpu_texture(device, self%bloom(level))
        end do
        if (c_associated(self%pixel_world)) call sdl_release_gpu_texture(device,self%pixel_world)
        self%pixel_world = c_null_ptr
        if (c_associated(self%pixel_hud)) call sdl_release_gpu_texture(device,self%pixel_hud)
        self%pixel_hud = c_null_ptr
        self%photo_pad = 0
        self%finished = c_null_ptr
        self%bloom = c_null_ptr
    end subroutine release_textures

    subroutine destroy(self, device)
        class(post_chain), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        call release_textures(self, device)
        call drop(self%lens_pipeline)
        call drop(self%lens_smooth)
        call drop(self%view_pipeline)
        call drop(self%view_plain_pipeline)
        call drop(self%blur_pipeline)
        call drop(self%smooth_plain_pipeline)
        if (c_associated(self%held_image)) call sdl_release_gpu_texture(device, self%held_image)
        self%held_image = c_null_ptr
        self%held_stamp = -1_int64
        call self%drop_canvas()
        self%device = c_null_ptr
        call self%cortao%release()
        if (c_associated(self%occlusion_placeholder)) call sdl_release_gpu_texture(device, self%occlusion_placeholder)
        self%occlusion_placeholder = c_null_ptr
        self%occlusion = c_null_ptr
        call drop(self%bloom_down_pipeline)
        call drop(self%bloom_up_pipeline)
        call drop(self%dirt_pipeline)
        self%dirt_failed = .false.
        call drop(self%flare_base_pipeline)
        call drop(self%flare_pipeline)
        self%flares_failed = .false.
        call drop(self%glare_pipeline)
        call drop(self%glare_add_pipeline)
        self%glare_failed = .false.
        self%color_failed = .false.
        call drop(self%lut_pipeline)
        call drop(self%lut_plain_pipeline)
        call drop(self%color_pipeline)
        call drop(self%color_plain_pipeline)
        call drop(self%tone_pipeline)
        call drop(self%tone_plain_pipeline)
        call drop(self%smooth_pipeline)
        call drop(self%tone_stage_pipeline)
        call drop(self%tone_stage_plain_pipeline)
        call drop(self%smooth_stage_pipeline)
        self%stage_failed = .false.
        call drop(self%smaa_edges_pipeline)
        call drop(self%smaa_weights_pipeline)
        call drop(self%smaa_blend_pipeline)
        call drop(self%smaa_blend_plain_pipeline)
        call drop(self%smaa_scale_pipeline)
        call drop(self%upscale_hud_pipeline)
        call drop(self%upscale_pipeline)
        call drop(self%smaa_scale_plain_pipeline)
        call self%smaa_tables%release(device)
        self%smaa_failed = .false.
        call drop(self%sharp_pipeline)
        call drop(self%sharp_plain_pipeline)
        call drop(self%sharp_smooth_pipeline)
        self%sharp_failed = .false.
        call drop(self%meter_pipeline)
        call drop(self%exposure_pipeline)
        call drop(self%percentile_pipeline)
        call drop(self%histogram_pipeline)
        if(c_associated(self%histogram)) call sdl_release_gpu_texture(device,self%histogram)
        self%histogram=c_null_ptr
        self%percentile_failed=.false.
        if(c_associated(self%exposure_history(1))) call sdl_release_gpu_texture(device,self%exposure_history(1))
        if(c_associated(self%exposure_history(2))) call sdl_release_gpu_texture(device,self%exposure_history(2))
        self%exposure_history=c_null_ptr
        self%exposure_current=1
        self%history_valid=.false.
        self%exposure_failed=.false.
        call drop(self%depth_fill_pipeline)
        call drop(self%gamma_pipeline)
        call drop(self%vision_pipeline)
        if (c_associated(self%gamma_source)) call sdl_release_gpu_texture(device, self%gamma_source)
        self%gamma_source = c_null_ptr
        self%gamma_width = 0
        self%gamma_height = 0
        if (c_associated(self%raster)) call sdl_release_gpu_texture(device, self%raster)
        self%raster = c_null_ptr
        if (c_associated(self%linear_sampler)) call sdl_release_gpu_sampler(device, self%linear_sampler)
        if (c_associated(self%nearest_sampler)) call sdl_release_gpu_sampler(device, self%nearest_sampler)
        self%linear_sampler = c_null_ptr
        self%nearest_sampler = c_null_ptr

    contains

        subroutine drop(pipeline)
            type(c_ptr), intent(inout) :: pipeline

            if (c_associated(pipeline)) call sdl_release_gpu_graphics_pipeline(device, pipeline)
            pipeline = c_null_ptr
        end subroutine drop

    end subroutine destroy

end module post
