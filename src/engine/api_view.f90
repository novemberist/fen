! Skript-API: alles ums Bild: Kamera, Sonne, Schatten, Himmel, Tonwertkurve, Punktlichter, Schriften, Fenstertitel.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_view
    use :: engine_world, only: world_clock, legacy_sun_direction, display_scale, ui_scale
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: load_messages, only: note_file_load, load_stamp, LOAD_NOTE_BITMAP, LOAD_NOTE_FONT
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_double, c_float, c_int, c_int8_t, c_loc, c_ptr
    use :: project, only: asset_path
    use :: font_atlas, only: DEFAULT_RANGES, bake_face
    use :: text_overlay, only: MAX_FONTS, REPLACEMENT_CHARACTER, type_face, pair_key
    use :: images, only: decode_file, decoded_image
    use :: truetype, only: font_file
    use :: light_cells, only: light_set_stage
    use :: light_cells, only: MAX_LIGHTS, light_set_incidence, light_set_falloff, light_set_baked, light_set_near, &
        light_set_tube, light_set_tube_off, light_set_wave, light_set_layers, ALL_LIGHT_LAYERS
    use :: sdl3_stdinc, only: f_c_str
    use :: sdl3_video, only: sdl_set_window_title
    use :: pixel_canvas, only: pixel_extent, pixel_rectangle, pixel_size_allowed, PIXEL_INTEGER, PIXEL_FIT_HEIGHT
    use :: engine_world, only: scene_pixels, scene_border, pixel_bloom_requested, smooth_scroll, step_blend
    use :: engine_world, only: air, cloud_wind_fixed, scene_lines, scene_share, window_format
    use :: platform, only: display_extent, display_heights, window_extent, window_is_fullscreen, window_resize, &
        window_set_minimum, window_minimum, &
        window_set_fullscreen
    use :: renderer, only: SCENE_LINES_LEAST, SCENE_SHARE_LEAST, camera_matrix, scene_extent, viewport_pixels
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: wind, only: aim, wind_at
    use :: engine_display_gamma, only: display_gamma_value, display_gamma_ui, set_display_gamma
    use :: engine_color_vision, only: set_color_vision, color_vision_kind, color_vision_mode, color_vision_strength, &
                                      color_vision_ui
    use :: engine_world, only: camera, canvas_width, window_pixels, fixed_steps, clear_color, escape_quits, hud, &
        paused, quit_requested, texture_files, light_color, light_cone, light_count, light_direction, light_on, &
        light_position, light_shadow, light_used, light_range, lights, shadow_reach, shadow_softness, &
        shadow_strength, shadows_on, window_handle
    use :: engine_world, only: gpu_device, view_effect, shared_text
    use :: engine_world, only: viewport_active, viewport_camera, viewport_rect, view_camera
    use :: engine_scene, only: scene_set_camera_look_per_frame, scene_camera_look_per_frame, &
        scene_set_camera_look_sensitivity
    use :: math3d, only: normalize
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: diffuse_models, only: diffuse_model_code, diffuse_model_name
    use :: edge_filters, only: EDGE_DEFAULT, EDGE_OFF, edge_filter_code, edge_filter_name
    use :: multisampling, only: multisampling_allowed, multisampling_refusal, multisampling_samples
    use :: pipelines, only: supported_depth_format
    use :: runtime_limits, only: limit_miss
    use :: api_flares, only: flares_light_removed
    use :: entity_lights, only: entity_light_forget
    implicit none
    private

    public :: api_set_camera_ortho, api_camera_ortho
    public :: api_set_smooth_scroll,api_set_step_blend
    public :: api_set_camera_look_per_frame, api_camera_look_per_frame, api_camera_image_values, api_camera_image_basis
    public :: api_set_camera_look_sensitivity
    public :: api_ui_pixel
    public :: api_light_identity
    public :: api_set_vignette, api_set_view_distortion
    public :: api_set_diffuse_model, api_diffuse_model, api_set_edge_filter, api_edge_filter
    public :: api_set_display_gamma, api_display_gamma, api_display_gamma_ui
    public :: api_set_color_vision, api_color_vision_value
    public :: api_set_sharpening, api_sharpening
    public :: api_set_multisampling, api_multisampling
    public :: api_set_view_blur, api_hold_afterimage, api_set_tone_look
    public :: api_font_bitmap_set_clamp
    public :: api_font_bitmap_begin, api_font_bitmap_glyph, api_font_bitmap_finish, api_font_bitmap_kern
    public :: api_font, api_font_with_ranges, api_font_size, api_font_size_stem, &
              api_font_size_dosed, api_font_size_varied, api_text_width, api_text_width_rotated, &
              api_wrap_text
    public :: api_font_sdf, api_font_sdf_prepare
    public :: api_light_create, api_light_remove, api_light_set_color, api_light_set_cone, api_light_set_shadow, api_light_set_position, api_light_set_range, &
        api_light_set_near, api_light_set_incidence, api_light_set_falloff, api_light_set_baked, api_light_set_tube, api_light_set_tube_off, api_light_set_wave, &
        api_light_set_visible, api_set_ambient, api_set_camera, api_set_camera_up, api_camera_values, api_set_camera_lens, api_set_camera_roll, api_set_clear_color, &
        api_set_exposure, api_set_shadows, api_set_sky, api_set_sky_colors, api_set_sky_sun_size, api_set_sun, &
        api_set_clouds, api_set_cloud_wind, api_set_cloud_follow_wind, api_set_wind, api_wind_at, api_set_shadow_softness, &
        api_set_tone_mapping, api_set_window_title, api_canvas_width, &
        api_window_height, api_fixed_steps, &
        api_set_scene_resolution, api_set_scene_pixels, api_set_scene_border, api_set_scene_height, api_set_fullscreen, api_set_window_size, api_set_window_min_size, api_sky_light_values, api_occlusion_values, api_window_values, &
        api_display_height, &
        api_set_escape_quits, api_quit, api_set_paused, api_paused, api_set_auto_exposure, api_set_fog, api_set_fog_range, api_set_fog_color, api_set_bloom, api_set_reflections, api_set_reflection_refine, api_set_wetness, api_set_volumetric_fog, api_set_occlusion, api_set_antialiasing
    public :: api_set_viewport_at, api_set_viewport_camera_at, api_set_viewport_lens_at, api_viewport_camera_values_at
    public :: api_set_viewport_ortho, api_viewport_at, api_viewport_under_pointer
    public :: api_set_viewport_up_at, api_viewport_up_values_at
    public :: api_set_viewport, api_set_viewport_camera, api_set_viewport_lens, api_viewport_camera_values

    ! Die geladenen Schriften nach Datei und Größe; die Stelle ist ihre Nummer im Text-Overlay.
    type :: font_key
        character(len=:), allocatable :: text
    end type font_key
    type(font_key) :: font_keys(MAX_FONTS)
    integer :: font_count = 0
    ! Identitäten bleiben auch beim Weltleeren vergeben. An die Skriptschicht gehen exakt darstellbare doubles.
    integer(int64) :: light_identity(MAX_LIGHTS) = 0_int64, last_light_identity = 0_int64
    ! Die Bitmapschrift, die gerade entsteht (font_bitmap_begin bis font_bitmap_finish).
    integer, parameter :: MAX_BITMAP_GLYPHS = 2048
    character(len=:), allocatable :: bitmap_path
    real(c_float) :: bitmap_line = 1.0_c_float
    logical :: bitmap_colored = .false., bitmap_clamped = .false.
    integer :: bitmap_count = 0
    integer :: bitmap_codes(MAX_BITMAP_GLYPHS) = 0
    real(c_float) :: bitmap_boxes(7, MAX_BITMAP_GLYPHS) = 0.0_c_float
    ! Unterschneidungen der entstehenden Bitmapschrift (font_bitmap_kern): Paare und Versatz in Bildpunkten des Bilds.
    integer, parameter :: MAX_BITMAP_KERNS = 4096
    integer :: bitmap_kern_count = 0
    integer(int64) :: bitmap_kern_pairs(MAX_BITMAP_KERNS) = 0
    real(c_float) :: bitmap_kern_shifts(MAX_BITMAP_KERNS) = 0.0_c_float
    ! Vorschläge für die Höhe der Szene (window_values füllt sie, display_height liest): die Höhen, die der Bildschirm
    ! selbst anbietet, und die üblichen, soweit sie nicht höher sind als er; absteigend.
    integer, parameter :: MAX_HEIGHTS = 48
    integer, parameter :: USUAL_HEIGHTS(12) = [2160, 1800, 1600, 1440, 1200, 1080, 900, 768, 720, 600, 540, 480]
    integer :: offered_heights(MAX_HEIGHTS) = 0
    integer :: offered_count = 0

contains

    function api_set_vignette(strength, inner, outer, red, green, blue) result(ok)
        real(c_float), intent(in) :: strength, inner, outer, red, green, blue
        logical(c_bool) :: ok

        ok = view_effect%border%set_vignette(strength, inner, outer, red, green, blue)
    end function api_set_vignette

    function api_set_view_distortion(amount) result(ok)
        real(c_float), intent(in) :: amount
        logical(c_bool) :: ok

        ok = view_effect%border%set_distortion(amount)
    end function api_set_view_distortion

    subroutine api_set_view_blur(strength, seconds)
        real(c_float), intent(in) :: strength, seconds

        if (c_associated(gpu_device)) call view_effect%set_blur(strength, seconds)
    end subroutine api_set_view_blur

    subroutine api_hold_afterimage(strength, seconds)
        real(c_float), intent(in) :: strength, seconds

        if (c_associated(gpu_device)) call view_effect%hold(strength, seconds)
    end subroutine api_hold_afterimage

    subroutine api_set_clear_color(red, green, blue)
        real(c_float), intent(in) :: red, green, blue

        clear_color = [red, green, blue]
    end subroutine api_set_clear_color

    subroutine api_set_sun(direction_x, direction_y, direction_z, red, green, blue)
        real(c_float), intent(in) :: direction_x, direction_y, direction_z, red, green, blue

        ! Eine Richtung der Länge null hätte keine Bedeutung und bleibt ohne Wirkung.
        if (direction_x**2 + direction_y**2 + direction_z**2 > 0.0_c_float) then
            if (world_clock%enabled) then
                legacy_sun_direction = [direction_x, direction_y, direction_z]
            else
                lights%sun_direction = [direction_x, direction_y, direction_z]
            end if
        end if
        lights%sun_color = [red, green, blue]
    end subroutine api_set_sun

    subroutine api_set_shadows(on, reach, strength)
        logical(c_bool), intent(in) :: on
        real(c_float), intent(in) :: reach, strength

        shadows_on = logical(on)
        if (reach > 0.0_c_float) shadow_reach = reach
        shadow_strength = min(max(strength, 0.0_c_float), 1.0_c_float)
    end subroutine api_set_shadows

    subroutine api_set_exposure(exposure)
        real(c_float), intent(in) :: exposure

        lights%exposure = max(exposure, 0.0_c_float)
    end subroutine api_set_exposure

    subroutine api_set_fog(visibility)
        real(c_float), intent(in) :: visibility

        lights%fog_visibility = max(visibility, 0.0_c_float)
    end subroutine api_set_fog

    ! Linearer Nebel wie in Direct3D (D3DFOG_LINEAR): bis start ist alles klar, bei finish ist nichts mehr zu sehen,
    ! dazwischen nimmt der Dunst gleichmäßig zu. Hat Vorrang vor set_fog; finish <= start schaltet ab.
    subroutine api_set_fog_range(start, finish)
        real(c_float), intent(in) :: start, finish

        lights%fog_start = max(start, 0.0_c_float)
        lights%fog_end = finish
        if (lights%fog_end <= lights%fog_start) then
            lights%fog_start = 0.0_c_float
            lights%fog_end = 0.0_c_float
        end if
    end subroutine api_set_fog_range

    ! Eigene Farbe des Dunsts (linear). Eine negative (oder nicht endliche) Zahl nimmt sie zurück: Dann gilt der
    ! Horizont mit Himmel, sonst die Hintergrundfarbe.
    subroutine api_set_fog_color(red, green, blue)
        real(c_float), intent(in) :: red, green, blue

        if (red >= 0.0_c_float) then
            if (green >= 0.0_c_float) then
                if (blue >= 0.0_c_float) then
                    lights%fog_color = [red, green, blue]
                    lights%fog_color_on = .true.
                    return
                end if
            end if
        end if
        lights%fog_color = 0.0_c_float
        lights%fog_color_on = .false.
    end subroutine api_set_fog_color

    ! Volumetrischer Nebel: density ist die Dichte je Einheit (0 schaltet ab), reach die Entfernung, bis zu der er
    ! gerechnet wird, forward, wie stark er zur Sonne hin streut (0 bis 0,9); 0 oder weniger lässt die beiden, wie
    ! sie sind.
    subroutine api_set_volumetric_fog(density, reach, forward)
        real(c_float), intent(in) :: density, reach, forward

        lights%volume_density = max(density, 0.0_c_float)
        if (reach > 0.0_c_float) lights%volume_reach = reach
        if (forward > 0.0_c_float) lights%volume_forward = min(forward, 0.9_c_float)
    end subroutine api_set_volumetric_fog

    ! Spiegelungen im Bildraum auf glatten Flächen: strength von 0 (aus) bis 1, reach die Entfernung, bis zu der
    ! gesucht wird (0 lässt sie, wie sie ist).
    subroutine api_set_reflections(strength, reach)
        real(c_float), intent(in) :: strength, reach

        lights%reflection_strength = min(max(strength, 0.0_c_float), 2.0_c_float)
        if (reach > 0.0_c_float) lights%reflection_reach = reach
    end subroutine api_set_reflections

    ! Fünf Halbierungen nach dem Treffer der Bildraumspiegelung, aus ist die Vorgabe.
    subroutine api_set_reflection_refine(on)
        logical(c_bool), intent(in) :: on

        lights%reflection_refine = logical(on)
    end subroutine api_set_reflection_refine

    ! Nässe der Welt von 0 (trocken) bis 1 (regennass): Flächen, die nach oben zeigen, werden glatt und dunkler.
    subroutine api_set_wetness(amount)
        real(c_float), intent(in) :: amount

        lights%wetness = min(max(amount, 0.0_c_float), 1.0_c_float)
    end subroutine api_set_wetness

    subroutine api_set_bloom(strength, threshold)
        real(c_float), intent(in) :: strength, threshold

        if (scene_pixels(3) > 0) pixel_bloom_requested = .true.
        lights%bloom_strength = max(strength, 0.0_c_float)
        if (threshold > 0.0_c_float) lights%bloom_threshold = threshold
    end subroutine api_set_bloom

    subroutine api_set_occlusion(strength, radius)
        real(c_float), intent(in) :: strength, radius

        lights%occlusion_strength = min(max(strength, 0.0_c_float), 1.0_c_float)
        if (radius > 0.0_c_float) lights%occlusion_radius = radius
    end subroutine api_set_occlusion

    ! Ein heißt die Vorgabe der Engine (EDGE_DEFAULT, SMAA), auch wenn vorher FXAA gewählt war, aus heißt aus (beide
    ! Setzer widersprechen sich nie).
    subroutine api_set_antialiasing(on)
        logical(c_bool), intent(in) :: on

        lights%edge_filter = merge(EDGE_DEFAULT, EDGE_OFF, logical(on))
    end subroutine api_set_antialiasing

    ! Kantenfilter des fertigen Bildes (edge_filters.f90: off, fxaa, smaa; Vorgabe smaa). Liefert die Nummer oder -1
    ! bei unbekanntem Namen; dann bleibt die Einstellung. Weltleeren und F5 lassen sie wie die übrige Lichteinstellung.
    function api_set_edge_filter(name) result(code)
        character(len=*), intent(in) :: name
        integer(c_int) :: code

        code = int(edge_filter_code(name), c_int)
        if (code >= 0) lights%edge_filter = int(code)
    end function api_set_edge_filter

    ! Kontrastadaptives Nachschärfen (CAS) des fertigen Bildes nach Kantenglättung und Vergrößern: Stärke von 0 (aus,
    ! Vorgabe) bis 1. Nicht endliche Werte und Zahlen außerhalb lassen den Stand unverändert (false); Weltleeren und
    ! F5 behalten ihn wie die übrige Lichteinstellung.
    function api_set_sharpening(strength) result(ok)
        use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
        real(c_float), intent(in) :: strength
        logical :: ok

        ok = .false.
        if (.not. ieee_is_finite(strength)) return
        if (strength < 0.0_c_float .or. strength > 1.0_c_float) return
        lights%sharpening = strength
        ok = .true.
    end function api_set_sharpening

    ! Die eingestellte Stärke des Nachschärfens (0: aus).
    function api_sharpening() result(strength)
        real(c_float) :: strength

        strength = lights%sharpening
    end function api_sharpening

    ! Mehrfachabtastung des Szenendurchgangs (multisampling.f90): 0 oder 1 aus, 2 oder 4 Abtastungen. Liefert die
    ! wirksame Zahl nach der Prüfung des Geräts (1 und eine Zeile, wenn es sie nicht kann) oder -1 bei einer Angabe,
    ! die es nicht gibt (dann bleibt die Einstellung). Gehört zum Fenster: Weltleeren und F5 lassen sie; der Renderer
    ! bekommt sie mit dem nächsten Bild.
    function api_set_multisampling(samples) result(effective)
        integer(c_int), intent(in) :: samples
        integer(c_int) :: effective

        character(len=:), allocatable :: reason

        effective = -1
        if (.not. multisampling_allowed(int(samples))) return
        effective = max(samples, 1_c_int)
        if (effective > 1) then
            if (c_associated(gpu_device)) then
                reason = multisampling_refusal(gpu_device, supported_depth_format(gpu_device), int(effective))
            else
                reason = "ohne Grafik"
            end if
            if (len(reason) > 0) then
                print '(a, i0, 3a)', "Mehrfachabtastung mit ", effective, " Abtastungen abgelehnt (", reason, &
                    "); es bleibt bei einer."
                effective = 1
            end if
        end if
        multisampling_samples = int(effective)
    end function api_set_multisampling

    ! Die wirksame Zahl der Abtastungen (1: aus).
    function api_multisampling() result(samples)
        integer(c_int) :: samples

        samples = int(multisampling_samples, c_int)
    end function api_multisampling

    ! Name des gewählten Kantenfilters (Text bis zum nächsten Aufruf, der Text liefert).
    function api_edge_filter() result(text)
        type(c_ptr) :: text

        text = shared_text(edge_filter_name(lights%edge_filter))
    end function api_edge_filter

    ! Diffusmodell des direkten Lichts für die ganze Welt (Namen in diffuse_models.f90; Vorgabe burley). Teile mit
    ! eigenem Modell (set-model-diffuse) behalten es. Liefert die Nummer oder -1 bei unbekanntem Namen; dann bleibt
    ! die Einstellung. Weltleeren und F5 lassen sie wie die übrige Lichteinstellung stehen.
    function api_set_diffuse_model(name) result(code)
        character(len=*), intent(in) :: name
        integer(c_int) :: code

        code = int(diffuse_model_code(name), c_int)
        if (code >= 0) lights%diffuse_model = int(code)
    end function api_set_diffuse_model

    ! Name des gewählten Modells (Text bis zum nächsten Aufruf, der Text liefert).
    function api_diffuse_model() result(text)
        type(c_ptr) :: text

        text = shared_text(diffuse_model_name(lights%diffuse_model))
    end function api_diffuse_model

    subroutine api_set_tone_mapping(mode)
        integer(c_int), intent(in) :: mode

        lights%tone_mapping = min(max(int(mode), 0), 3)
        lights%tone_look = 0
    end subroutine api_set_tone_mapping

    ! Der Look hat eine eigene FFI-Funktion; das Skript setzt Kurve und Look gemeinsam.
    subroutine api_set_tone_look(look)
        integer(c_int), intent(in) :: look

        lights%tone_look = min(max(int(look), 0), 2)
    end subroutine api_set_tone_look

    subroutine api_set_sky(on)
        logical(c_bool), intent(in) :: on

        lights%sky = logical(on)
    end subroutine api_set_sky

    subroutine api_set_sky_colors(zenith_red, zenith_green, zenith_blue, horizon_red, horizon_green, horizon_blue, &
                                  ground_red, ground_green, ground_blue)
        real(c_float), intent(in) :: zenith_red, zenith_green, zenith_blue, horizon_red, horizon_green, horizon_blue
        real(c_float), intent(in) :: ground_red, ground_green, ground_blue

        lights%sky_zenith = [zenith_red, zenith_green, zenith_blue]
        lights%sky_horizon = [horizon_red, horizon_green, horizon_blue]
        lights%sky_ground = [ground_red, ground_green, ground_blue]
    end subroutine api_set_sky_colors

    subroutine api_set_clouds(cover, height, size, shadow)
        real(c_float), intent(in) :: cover, height, size, shadow

        lights%cloud_cover = min(max(cover, 0.0_c_float), 1.0_c_float)
        if (height > 0.0_c_float) lights%cloud_height = height
        if (size > 0.0_c_float) lights%cloud_size = size
        lights%cloud_shadow = min(max(shadow, 0.0_c_float), 1.0_c_float)
    end subroutine api_set_clouds

    subroutine api_set_cloud_wind(x, z)
        real(c_float), intent(in) :: x, z

        lights%cloud_wind = [x, z]
        cloud_wind_fixed = .true.
    end subroutine api_set_cloud_wind

    ! Nimmt den eigenen Wolkenwind zurück: Die Wolken ziehen wieder mit dem Vierfachen des Winds am Boden.
    subroutine api_set_cloud_follow_wind(on)
        logical(c_bool), intent(in) :: on

        cloud_wind_fixed = .not. logical(on)
    end subroutine api_set_cloud_follow_wind

    subroutine api_set_shadow_softness(amount)
        real(c_float), intent(in) :: amount

        shadow_softness = min(max(amount, 0.0_c_float), 1.0_c_float)
    end subroutine api_set_shadow_softness

    subroutine api_set_wind(x, z, gusts)
        real(c_float), intent(in) :: x, z, gusts

        call aim(air, [x, z], gusts)
    end subroutine api_set_wind

    function api_wind_at(x, y, z) result(address)
        real(c_float), intent(in) :: x, y, z
        type(c_ptr) :: address

        real(c_float), save, target :: velocity(3) = 0.0_c_float

        velocity = wind_at(air, [x, y, z])
        address = c_loc(velocity)
    end function api_wind_at

    ! Was set_sun und set_sky_colors zuletzt gesetzt haben (mit Weltuhr: die Richtung, die ohne sie gälte).
    function api_sky_light_values() result(address)
        type(c_ptr) :: address

        real(c_float), save, target :: report(15) = 0.0_c_float

        if (world_clock%enabled) then
            report(1:3) = legacy_sun_direction
        else
            report(1:3) = lights%sun_direction
        end if
        report(4:6) = lights%sun_color
        report(7:9) = lights%sky_zenith
        report(10:12) = lights%sky_horizon
        report(13:15) = lights%sky_ground
        address = c_loc(report)
    end function api_sky_light_values

    ! Was set_occlusion zuletzt gesetzt hat: Stärke und Radius.
    function api_occlusion_values() result(address)
        type(c_ptr) :: address

        real(c_float), save, target :: report(2) = 0.0_c_float

        report = [lights%occlusion_strength, lights%occlusion_radius]
        address = c_loc(report)
    end function api_occlusion_values

    subroutine api_set_sky_sun_size(degrees)
        real(c_float), intent(in) :: degrees

        lights%sky_sun_size = min(max(degrees, 0.1_c_float), 60.0_c_float) * acos(-1.0_c_float) / 180.0_c_float
    end subroutine api_set_sky_sun_size

    subroutine api_set_ambient(red, green, blue)
        real(c_float), intent(in) :: red, green, blue

        lights%ambient = [red, green, blue]
    end subroutine api_set_ambient

    ! Legt ein Punktlicht an, auf dem niedrigsten freien Platz: zuerst auf einem zurückgegebenen.
    function api_light_create() result(id)
        integer(c_int) :: id

        integer :: slot

        id = -1
        if (last_light_identity == 2_int64**53 - 1_int64) return
        do slot = 1, light_count
            if (.not. light_used(slot)) exit
        end do
        if (slot > MAX_LIGHTS) then
            print '(a, i0, a)', "light_create: höchstens ", MAX_LIGHTS, " Lichter"
            return
        end if
        light_count = max(light_count, slot)
        light_position(:, slot) = 0.0_c_float
        light_color(:, slot) = 1.0_c_float
        light_range(slot) = 5.0_c_float
        light_direction(:, slot) = [0.0_c_float, -1.0_c_float, 0.0_c_float]
        light_cone(:, slot) = 0.0_c_float
        light_shadow(slot) = .false.
        call light_set_near(slot, 0.0_c_float)
        call light_set_incidence(slot, .true.)
        call light_set_falloff(slot, .false.)
        call light_set_baked(slot, .false.)
        call light_set_layers(slot, ALL_LIGHT_LAYERS)
        call light_set_stage(slot, 0)
        call light_set_tube_off(slot)
        call light_set_wave(slot, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        light_on(slot) = .true.
        light_used(slot) = .true.
        last_light_identity = last_light_identity + 1_int64
        light_identity(slot) = last_light_identity
        id = int(slot - 1, c_int)
    end function api_light_create

    ! Gibt ein Licht zurück. Ausgeschaltet fällt es aus dem Lichtgitter und aus der Wahl der Schattenfelder, die
    ! beide nur eingeschaltete Lichter ansehen; der Platz gehört dem nächsten neuen Licht.
    subroutine api_light_remove(light)
        integer(c_int), intent(in) :: light

        if (.not. has_light(light)) return
        call flares_light_removed(light)
        call entity_light_forget(int(light))
        light_used(light + 1) = .false.
        light_on(light + 1) = .false.
        light_shadow(light + 1) = .false.
        call light_set_near(light + 1, 0.0_c_float)
        call light_set_incidence(light + 1, .true.)
        call light_set_falloff(light + 1, .false.)
        call light_set_baked(light + 1, .false.)
        call light_set_layers(light + 1, ALL_LIGHT_LAYERS)
        call light_set_stage(light + 1, 0)
        call light_set_tube_off(light + 1)
        call light_set_wave(light + 1, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        do while (light_count > 0)
            if (light_used(light_count)) exit
            light_count = light_count - 1
        end do
    end subroutine api_light_remove

    ! Ob es das Licht mit dieser Nummer gibt.
    pure function has_light(light) result(found)
        integer(c_int), intent(in) :: light
        logical :: found

        found = .false.
        if (light >= 0 .and. light < light_count) found = light_used(light + 1)
    end function has_light

    function api_light_identity(light) result(identity)
        integer(c_int), intent(in) :: light
        real(c_double) :: identity

        identity = 0.0_c_double
        if (has_light(light)) identity = real(light_identity(light + 1), c_double)
    end function api_light_identity

    subroutine api_light_set_position(light, x, y, z)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: x, y, z

        if (has_light(light)) light_position(:, light + 1) = [x, y, z]
    end subroutine api_light_set_position

    subroutine api_light_set_color(light, red, green, blue)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: red, green, blue

        if (has_light(light)) light_color(:, light + 1) = [red, green, blue]
    end subroutine api_light_set_color

    subroutine api_light_set_range(light, range)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: range

        if (has_light(light) .and. range > 0.0_c_float) light_range(light + 1) = range
    end subroutine api_light_set_range

    ! Nahwert eines Punktlichts für den linearen Abfall der festen Pipeline (Diffusmodell fixed): Darunter ist der
    ! Abfall größer als 1, erst das Produkt mit n·l wird auf 1 begrenzt. Die Reichweite (set_range) ist dort der
    ! Fernwert. Nur dieses Modell liest den Wert; alle übrigen Wege fallen mit dem Quadrat der Entfernung.
    subroutine api_light_set_near(light, near)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: near

        if (has_light(light)) call light_set_near(light + 1, near)
    end subroutine api_light_set_near

    ! Einfallswinkel des Lichts an (wahr, Vorgabe) oder aus: Aus beleuchtet es auch Flächen, die von ihm abgewandt
    ! stehen, als zeigten sie zu ihm (der Kosinus zählt als 1).
    subroutine api_light_set_incidence(light, on)
        integer(c_int), intent(in) :: light
        logical(c_bool), intent(in) :: on

        if (has_light(light)) call light_set_incidence(light + 1, logical(on))
    end subroutine api_light_set_incidence

    ! Abfallkurve des Lichts: smooth (1) nimmt 1 - 3s² + 2s³ mit s = Abstand/Reichweite, 0 ab der Reichweite, ohne
    ! die Rundung von UE1; 0 (Vorgabe) 1/(1+d²) mit weichem Fenster.
    subroutine api_light_set_falloff(light, smooth)
        integer(c_int), intent(in) :: light
        integer(c_int), intent(in) :: smooth

        if (has_light(light)) call light_set_falloff(light + 1, smooth /= 0)
    end subroutine api_light_set_falloff

    ! Das Licht steckt schon in den Lichtkarten der Flächen. Das Bild lässt es dann auf Flächen mit Lichtkarte aus
    ! (der Glanz eingeschlossen) und beleuchtet nur, was keine hat (Figuren, Deko, bewegte Türen). Ohne die Angabe
    ! rechnet es auf allen Flächen.
    subroutine api_light_set_baked(light, on)
        integer(c_int), intent(in) :: light
        logical(c_bool), intent(in) :: on

        if (has_light(light)) call light_set_baked(light + 1, logical(on))
    end subroutine api_light_set_baked

    ! Macht das Licht zum Strahler, der in die Richtung (x, y, z) leuchtet: voll bis zum Winkel inner_degrees von
    ! der Achse, bis outer_degrees weich auf null. outer_degrees 0 oder weniger macht es wieder zum Punktlicht.
    subroutine api_light_set_cone(light, x, y, z, inner_degrees, outer_degrees)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: x, y, z, inner_degrees, outer_degrees

        real(c_float), parameter :: RADIANS = acos(-1.0_c_float) / 180.0_c_float
        real(c_float) :: outer, length

        if (.not. has_light(light)) return
        if (outer_degrees <= 0.0_c_float) then
            light_cone(:, light + 1) = 0.0_c_float
            ! Wieder Punktlicht heißt auch: keine Röhre (die Szene stellt so ein Licht von tube auf point um).
            call light_set_tube_off(light + 1)
            return
        end if
        ! Ein Licht ist entweder Strahler oder Röhre: Der Kegel nimmt die Röhre zurück.
        call light_set_tube_off(light + 1)
        length = norm2([x, y, z])
        if (length > 1.0e-6_c_float) light_direction(:, light + 1) = [x, y, z] / length
        outer = min(outer_degrees, 89.0_c_float)
        light_cone(:, light + 1) = [cos(min(max(inner_degrees, 0.0_c_float), outer) * RADIANS), cos(outer * RADIANS)]
    end subroutine api_light_set_cone

    ! Macht das Licht zur Röhre: Licht entlang der Strecke von (ax, ay, az) nach (bx, by, bz),
    ! beliebig im Raum. Der Abstand eines Punkts ist der zu ihrem nächsten Punkt, die Einfallsrichtung zeigt dorthin;
    ! Reichweite, Einfallswinkel, Abfallkurve, Nahwert und Welle gelten wie bei einem Punktlicht. Eine Strecke der
    ! Länge 0 rechnet genau wie das Punktlicht an dieser Stelle. Die Röhre löst einen Strahler ab (Kegel aus), und
    ! api_light_set_cone nimmt sie wieder zurück.
    subroutine api_light_set_tube(light, ax, ay, az, bx, by, bz)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: ax, ay, az, bx, by, bz

        if (.not. has_light(light)) return
        light_cone(:, light + 1) = 0.0_c_float
        call light_set_tube(light + 1, [ax, ay, az], [bx, by, bz])
    end subroutine api_light_set_tube

    ! Wieder ein Punktlicht am eigenen Ort (nimmt die Röhre zurück).
    subroutine api_light_set_tube_off(light)
        integer(c_int), intent(in) :: light

        if (has_light(light)) call light_set_tube_off(light + 1)
    end subroutine api_light_set_tube_off

    ! Die Lichtwelle: Die Stärke schwankt um die Tiefe mal sin über den Abstand zur Lampe (Abstandsfrequenz je
    ! Meter, Abstandstempo je Sekunde) und über den Winkel um ihre Achse (Winkelzahl, Winkeltempo) mit der Zeit des
    ! Bildes. Mittel ist 1; Tiefen 0 (oder alle Werte 0) schalten sie ab, und ohne Angabe bleibt jedes Bild unberührt.
    ! Nur das Bild rechnet sie: Lichtkarten, Vorberechner und das indirekte Laufzeitlicht nehmen den Mittelwert.
    subroutine api_light_set_wave(light, distance_frequency, distance_speed, distance_depth, angle_count, angle_speed, angle_depth)
        integer(c_int), intent(in) :: light
        real(c_float), intent(in) :: distance_frequency, distance_speed, distance_depth
        real(c_float), intent(in) :: angle_count, angle_speed, angle_depth

        if (has_light(light)) call light_set_wave(light + 1, distance_frequency, distance_speed, distance_depth, &
                                                   angle_count, angle_speed, angle_depth)
    end subroutine api_light_set_wave

    ! Erlaubt dem Strahler, Schatten zu werfen. Es tun dann die der Kamera nächsten, höchstens vier zugleich.
    subroutine api_light_set_shadow(light, on)
        integer(c_int), intent(in) :: light
        logical(c_bool), intent(in) :: on

        if (has_light(light)) light_shadow(light + 1) = logical(on)
    end subroutine api_light_set_shadow

    subroutine api_light_set_visible(light, on)
        integer(c_int), intent(in) :: light
        logical(c_bool), intent(in) :: on

        if (has_light(light)) light_on(light + 1) = logical(on)
    end subroutine api_light_set_visible

    ! Ausgabegamma (0,1 bis 4) und ob die Oberfläche mitgeht; falsch bei ungültigem Wert, dann bleibt der Stand.
    function api_set_display_gamma(gamma, ui) result(ok)
        real(c_float), intent(in) :: gamma
        logical(c_bool), intent(in) :: ui
        logical(c_bool) :: ok

        ok = logical(set_display_gamma(gamma, logical(ui)), c_bool)
    end function api_set_display_gamma

    ! Das eingestellte Ausgabegamma (1: aus).
    function api_display_gamma() result(gamma)
        real(c_float) :: gamma

        gamma = display_gamma_value()
    end function api_display_gamma

    ! Ob die Oberfläche beim Ausgabegamma mitgeht.
    function api_display_gamma_ui() result(on)
        logical(c_bool) :: on

        on = logical(display_gamma_ui(), c_bool)
    end function api_display_gamma_ui

    ! Farbfilter bei Farbsehschwäche (Art 0 aus, 1 Protanopie, 2 Deuteranopie, 3 Tritanopie; Weg 0 Korrektur,
    ! 1 Simulation; Stärke 0..1; ob die Oberfläche mitgeht). Falsch bei ungültiger Angabe, dann bleibt der Stand.
    function api_set_color_vision(kind, mode, strength, ui) result(ok)
        integer(c_int), intent(in) :: kind, mode
        real(c_float), intent(in) :: strength
        logical(c_bool), intent(in) :: ui
        logical(c_bool) :: ok

        ok = logical(set_color_vision(int(kind), int(mode), strength, logical(ui)), c_bool)
    end function api_set_color_vision

    ! Ein Wert des Farbfilters: 0 Art, 1 Weg, 2 Stärke, 3 Oberfläche (1 ja, 0 nein); -1 bei anderer Nummer.
    function api_color_vision_value(which) result(value)
        integer(c_int), intent(in) :: which
        real(c_float) :: value

        select case (which)
        case (0)
            value = real(color_vision_kind(), c_float)
        case (1)
            value = real(color_vision_mode(), c_float)
        case (2)
            value = color_vision_strength()
        case (3)
            value = merge(1.0_c_float, 0.0_c_float, color_vision_ui())
        case default
            value = -1.0_c_float
        end select
    end function api_color_vision_value

    ! Lädt eine TrueType-Schrift und rechnet ihren Atlas; dieselbe Datei in derselben Größe gibt es nur einmal.
    function api_font(path, pixels) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: pixels
        integer(c_int) :: id

        id = load_font(path, pixels, DEFAULT_RANGES, "")
    end function api_font

    ! Bitmapschrift, erster Schritt: Bild, Zeilenhöhe in Bildpunkten, und ob die Zeichen ihre Farben behalten.
    subroutine api_font_bitmap_begin(path, line_height, colored)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: line_height
        logical(c_bool), intent(in) :: colored

        bitmap_path = path
        bitmap_line = max(line_height, 1.0_c_float)
        bitmap_colored = logical(colored)
        bitmap_clamped = .false.
        bitmap_count = 0
        bitmap_kern_count = 0
    end subroutine api_font_bitmap_begin

    ! Unterschneidung zwischen zwei Zeichen der begonnenen Bitmapschrift in Bildpunkten des Bilds; ein schon
    ! genanntes Paar wird ersetzt. Nicht endliche Werte bleiben ohne Wirkung.
    subroutine api_font_bitmap_kern(left, right, shift)
        integer(c_int), intent(in) :: left, right
        real(c_float), intent(in) :: shift

        integer(int64) :: key
        integer :: at

        if (.not. allocated(bitmap_path)) return
        if (.not. abs(shift) <= huge(shift)) return
        if (left < 0 .or. right < 0 .or. left > 1114111 .or. right > 1114111) return
        key = pair_key(int(left), int(right))
        do at = 1, bitmap_kern_count
            if (bitmap_kern_pairs(at) == key) exit
        end do
        if (at > MAX_BITMAP_KERNS) then
            call limit_miss("Unterschneidungen einer Bitmapschrift", 1, MAX_BITMAP_KERNS)
            return
        end if
        bitmap_kern_count = max(bitmap_kern_count, at)
        bitmap_kern_pairs(at) = key
        bitmap_kern_shifts(at) = shift
    end subroutine api_font_bitmap_kern

    ! Ausdrückliche Angabe: die Abtastung auf jedes Zeichen klemmen; ohne sie bleibt der alte Zeichenweg.
    subroutine api_font_bitmap_set_clamp(on)
        logical(c_bool), intent(in) :: on

        bitmap_clamped = logical(on)
    end subroutine api_font_bitmap_set_clamp

    ! Ein Zeichen der begonnenen Bitmapschrift, Maße in Bildpunkten des Bilds. Eine Nummer, die schon genannt
    ! wurde, ersetzt die frühere Angabe.
    subroutine api_font_bitmap_glyph(code, x, y, width, height, offset_x, offset_y, advance)
        integer(c_int), intent(in) :: code
        real(c_float), intent(in) :: x, y, width, height, offset_x, offset_y, advance

        integer :: at

        if (.not. allocated(bitmap_path)) return
        do at = 1, bitmap_count
            if (bitmap_codes(at) == code) exit
        end do
        if (at > MAX_BITMAP_GLYPHS) then
            call limit_miss("Bitmapschriftzeichen", 1, MAX_BITMAP_GLYPHS)
            return
        end if
        bitmap_count = max(bitmap_count, at)
        bitmap_codes(at) = int(code)
        bitmap_boxes(:, at) = [x, y, width, height, offset_x, offset_y, advance]
    end subroutine api_font_bitmap_glyph

    ! Schließt die Bitmapschrift ab: Zeichen nach Nummer ordnen, Maße in Zeilenhöhen und Anteile des Bilds
    ! umrechnen, in die Textschicht eintragen.
    function api_font_bitmap_finish() result(id)
        integer(c_int) :: id

        character(len=:), allocatable :: key, path
        character(len=16) :: number
        type(decoded_image) :: picture
        type(type_face) :: face
        real(c_float) :: box(7), extent(2), kern_sum
        integer :: i, j, code, order(MAX_BITMAP_GLYPHS), kern_order(MAX_BITMAP_KERNS)

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        id = -1
        if (.not. allocated(bitmap_path)) return
        path = bitmap_path
        deallocate (bitmap_path)
        if (bitmap_count == 0) then
            print '(2a)', "font_bitmap: kein Zeichen genannt: ", path
            return
        end if
        write (number, '(f0.2)') bitmap_line
        key = "bitmap:" // asset_path(path) // ":" // trim(number) // merge(":colored", ":shape  ", bitmap_colored)
        if (bitmap_clamped) key = key // ":clamp"
        ! Dasselbe Bild mit anderen Unterschneidungen ist eine andere Schrift.
        if (bitmap_kern_count > 0) then
            kern_sum = sum(bitmap_kern_shifts(:bitmap_kern_count)) + real(sum(mod(bitmap_kern_pairs(:bitmap_kern_count), &
                       65521_int64)), c_float)
            write (number, '(i0)') bitmap_kern_count
            key = key // ":kern" // trim(number)
            write (number, '(es12.5)') kern_sum
            key = key // ":" // trim(adjustl(number))
        end if
        do i = 1, font_count
            if (font_keys(i)%text == key) then
                id = int(i, c_int)
                return
            end if
        end do
        if (font_count >= MAX_FONTS) then
            print '(2a)', "font_bitmap: kein Platz mehr für Schriften: ", path
            return
        end if
        ! Die Maße des Bilds, für die Lage der Zeichen als Anteile.
        picture = decode_file(asset_path(path))
        if (.not. picture%valid()) then
            print '(2a)', "font_bitmap: Bild nicht ladbar: ", path
            return
        end if
        extent = real([picture%width, picture%height], c_float)
        call picture%release()

        ! Nach Nummer ordnen (Einfügen; es sind wenige hundert).
        do i = 1, bitmap_count
            order(i) = i
        end do
        do i = 2, bitmap_count
            code = order(i)
            j = i - 1
            do while (j >= 1)
                if (bitmap_codes(order(j)) <= bitmap_codes(code)) exit
                order(j + 1) = order(j)
                j = j - 1
            end do
            order(j + 1) = code
        end do
        allocate (face%codes(bitmap_count), face%glyphs(bitmap_count))
        ! Unterschneidungen nach Paar ordnen (Einfügen), in Zeilenhöhen.
        do i = 1, bitmap_kern_count
            kern_order(i) = i
        end do
        do i = 2, bitmap_kern_count
            code = kern_order(i)
            j = i - 1
            do while (j >= 1)
                if (bitmap_kern_pairs(kern_order(j)) <= bitmap_kern_pairs(code)) exit
                kern_order(j + 1) = kern_order(j)
                j = j - 1
            end do
            kern_order(j + 1) = code
        end do
        allocate (face%kern_pairs(bitmap_kern_count), face%kern_shifts(bitmap_kern_count))
        do i = 1, bitmap_kern_count
            face%kern_pairs(i) = bitmap_kern_pairs(kern_order(i))
            face%kern_shifts(i) = bitmap_kern_shifts(kern_order(i)) / bitmap_line
        end do
        do i = 1, bitmap_count
            box = bitmap_boxes(:, order(i))
            face%codes(i) = bitmap_codes(order(i))
            face%glyphs(i)%uv = [box(1) / extent(1), box(2) / extent(2), (box(1) + box(3)) / extent(1), &
                                 (box(2) + box(4)) / extent(2)]
            face%glyphs(i)%sample_rect = box(1:4)
            face%glyphs(i)%offset = box(5:6) / bitmap_line
            face%glyphs(i)%extent = max(box(3:4), 0.0_c_float) / bitmap_line
            face%glyphs(i)%advance = box(7) / bitmap_line
            if (face%codes(i) == iachar("?") .and. face%fallback == 0) face%fallback = i
            if (face%codes(i) == REPLACEMENT_CHARACTER) face%fallback = i
        end do
        face%colored = bitmap_colored
        face%clamped = bitmap_clamped
        face%texture = texture_files%get(asset_path(path))
        if (hud%add_font(face) == 0) then
            print '(2a)', "font_bitmap: Schrift nicht anlegbar: ", path
            return
        end if
        font_count = font_count + 1
        font_keys(font_count)%text = key
        id = int(font_count, c_int)
        allocate (character(len=len(path) + 256) :: load_line)
        write (load_line, '(3a, i0, a, i0, a, i0, a)') "Bitmapschrift geladen: ", path, " (", bitmap_count, " Zeichen, Bild ", &
            nint(extent(1)), " x ", nint(extent(2)), ")"
        call note_file_load(LOAD_NOTE_BITMAP, load_line, asset_path(path), load_started)
    end function api_font_bitmap_finish

    ! Eine Schrift je Pixelgröße, deren Zeichen erst beim ersten Gebrauch entstehen (font_size.f90). Dieselbe
    ! Datei in derselben Größe liefert dieselbe Nummer; -1, wenn die Datei nicht lesbar ist oder kein Platz ist.
    function api_font_size(path, pixels) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: pixels
        integer(c_int) :: id

        id = font_size_common(path, pixels, .false._c_bool, .false._c_bool)
    end function api_font_size

    ! Dieselbe Schrift je Pixelgröße mit Stem-Darkening (darken) und linearer Deckung (linear), beides je Schrift
    ! wählbar. Ohne beide Angaben dieselben Bilder wie font_size.
    function api_font_size_stem(path, pixels, darken, linear) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: pixels
        logical(c_bool), intent(in) :: darken, linear
        integer(c_int) :: id

        id = font_size_common(path, pixels, darken, linear)
    end function api_font_size_stem

    ! Wie font_size_stem, dazu eine Dosis des Stem-Darkenings (0 bis 1). Sie gilt der hellen Tinte; 1 ist ein Drittel
    ! des Versatzes, 0,25 ein Viertel davon, 0 schaltet es für helle Tinte ab. Dunkle Tinte behält den vollen Versatz.
    ! Eine eigene Dosis ist eine eigene Schrift.
    function api_font_size_dosed(path, pixels, darken, linear, dose) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: pixels
        logical(c_bool), intent(in) :: darken, linear
        real(c_float), intent(in) :: dose
        integer(c_int) :: id

        id = font_size_common(path, pixels, darken, linear, dose)
    end function api_font_size_dosed

    ! Wie font_size_dosed, dazu die Instanz einer variablen Schrift: axes als Text "wght=700" oder
    ! "wght=650,opsz=24" (Kennzeichen von vier Zeichen, Wert in Einheiten der Achse). Werte außerhalb der Grenzen
    ! werden geklemmt; eine Achse, die es nicht gibt, eine Schrift ohne Achsen oder ein unlesbarer Text liefern -1 mit
    ! Meldung. dose kleiner 0 heißt: keine Dosis (1). Leerer Text: dieselbe Nummer wie font_size_dosed.
    function api_font_size_varied(path, pixels, darken, linear, dose, axes) result(id)
        character(len=*), intent(in) :: path, axes
        integer(c_int), intent(in) :: pixels
        logical(c_bool), intent(in) :: darken, linear
        real(c_float), intent(in) :: dose
        integer(c_int) :: id

        character(len=4), allocatable :: tags(:)
        real(real64), allocatable :: values(:)
        character(len=:), allocatable :: problem
        real(c_float) :: scale

        id = -1
        call parse_axes(axes, tags, values, problem)
        if (len(problem) > 0) then
            print '(5a)', "font-size: ", path, ": Achsen nicht lesbar (", problem, ")"
            return
        end if
        scale = 1.0_c_float
        if (dose >= 0.0_c_float) scale = dose
        id = font_size_common(path, pixels, darken, linear, scale, tags, values)
    end function api_font_size_varied

    ! Liest "tag=wert,tag=wert" in Kennzeichen und Werte, nach Kennzeichen sortiert (gleiche Angaben in anderer
    ! Reihenfolge sind dieselbe Schrift); ein Kennzeichen zweimal ist ein Fehler.
    subroutine parse_axes(text, tags, values, problem)
        character(len=*), intent(in) :: text
        character(len=4), allocatable, intent(out) :: tags(:)
        real(real64), allocatable, intent(out) :: values(:)
        character(len=:), allocatable, intent(out) :: problem

        integer :: start, finish, equal, status, i, j
        character(len=4) :: tag
        real(real64) :: value

        problem = ""
        allocate (tags(0), values(0))
        start = 1
        do while (start <= len_trim(text))
            finish = index(text(start:), ",")
            if (finish == 0) then
                finish = len_trim(text) + 1
            else
                finish = start + finish - 1
            end if
            equal = index(text(start:finish - 1), "=")
            if (equal /= 5) then
                problem = "erwartet tag=wert mit vier Zeichen: "//text(start:finish - 1)
                return
            end if
            tag = text(start:start + 3)
            read (text(start + 5:finish - 1), *, iostat=status) value
            if (status /= 0) then
                problem = "kein Wert: "//text(start:finish - 1)
                return
            end if
            if (any(tags == tag)) then
                problem = "Achse doppelt: "//tag
                return
            end if
            tags = [tags, tag]
            values = [values, value]
            start = finish + 1
        end do
        do i = 2, size(tags)
            do j = i, 2, -1
                if (tags(j - 1) <= tags(j)) exit
                tag = tags(j - 1); tags(j - 1) = tags(j); tags(j) = tag
                value = values(j - 1); values(j - 1) = values(j); values(j) = value
            end do
        end do
    end subroutine parse_axes

    ! Gemeinsam für font_size, font_size_stem, font_size_dosed und font_size_varied; ohne die weiteren Angaben ist der
    ! Schlüssel der von font_size. Die Dosis gehört nur mit Darkening zum Schlüssel; ohne sie gilt 1.
    function font_size_common(path, pixels, darken, linear, dose, axis_tags, axis_values) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: pixels
        logical(c_bool), intent(in) :: darken, linear
        real(c_float), intent(in), optional :: dose
        character(len=4), intent(in), optional :: axis_tags(:)
        real(real64), intent(in), optional :: axis_values(:)
        integer(c_int) :: id

        character(len=:), allocatable :: key, load_line
        character(len=12) :: number
        character(len=8) :: dose_text
        character(len=24) :: axis_text
        integer :: k
        integer(int64) :: load_started
        integer :: i, height
        logical :: soften, lighten
        real(c_float) :: scale

        id = -1
        soften = darken
        lighten = linear
        scale = 1.0_c_float
        if (present(dose)) scale = min(max(dose, 0.0_c_float), 1.0_c_float)
        height = merge(int(pixels), 13, pixels > 0)
        height = min(max(height, 8), 256)
        write (number, '(i0)') height
        key = "font-size:" // asset_path(path) // ":" // trim(number)
        if (soften) then
            key = key // ":dark"
            if (scale /= 1.0_c_float) then
                write (dose_text, '(f0.3)') scale
                key = key // ":dose" // trim(dose_text)
            end if
        end if
        if (lighten) key = key // ":linear"
        if (present(axis_tags) .and. present(axis_values)) then
            do k = 1, size(axis_tags)
                write (axis_text, '(f0.3)') axis_values(k)
                key = key // ":" // axis_tags(k) // "=" // trim(axis_text)
            end do
        end if
        do i = 1, font_count
            if (font_keys(i)%text == key) then
                id = int(i, c_int)
                return
            end if
        end do
        if (font_count >= MAX_FONTS) then
            print '(2a)', "font-size: kein Platz mehr für Schriften: ", path
            return
        end if
        load_started = load_stamp()
        i = int(hud%create_sized_font(asset_path(path), height, soften, lighten, scale, axis_tags, axis_values))
        if (i <= 0) return
        font_count = font_count + 1
        font_keys(font_count)%text = key
        id = int(font_count, c_int)
        allocate (character(len=len(path) + 256) :: load_line)
        write (load_line, '(3a, i0, a)') "Schrift je Pixelgröße geladen: ", path, " (", height, &
            " Bildpunkte, Zeichen auf Abruf)"
        call note_file_load(LOAD_NOTE_FONT, load_line, asset_path(path), load_started)
    end function font_size_common

    ! Eine Schrift als Abstandsfeld (sdf_pages.f90), Zeichen auf Abruf. atlas und range 0 heißen Vorgabe
    ! (64 und 6); außerhalb von 24 bis 128 bzw. 2 bis 16 nennt der Lader den Grund. Dieselbe Datei mit denselben
    ! Angaben liefert dieselbe Nummer; -1 bei einem Fehler oder ohne Platz.
    function api_font_sdf(path, atlas, range) result(id)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: atlas, range
        integer(c_int) :: id

        character(len=:), allocatable :: key, load_line
        character(len=24) :: numbers
        integer(int64) :: load_started
        integer :: i, em, reach

        id = -1
        em = merge(int(atlas), 64, atlas /= 0)
        reach = merge(int(range), 6, range /= 0)
        write (numbers, '(i0, a, i0)') em, ":", reach
        key = "font-sdf:" // asset_path(path) // ":" // trim(numbers)
        do i = 1, font_count
            if (font_keys(i)%text == key) then
                id = int(i, c_int)
                return
            end if
        end do
        if (font_count >= MAX_FONTS) then
            print '(2a)', "font-sdf: kein Platz mehr für Schriften: ", path
            return
        end if
        load_started = load_stamp()
        i = int(hud%create_sdf_font(asset_path(path), em, reach))
        if (i <= 0) return
        font_count = font_count + 1
        font_keys(font_count)%text = key
        id = int(font_count, c_int)
        allocate (character(len=len(path) + 256) :: load_line)
        write (load_line, '(3a, i0, a, i0, a)') "SDF-Schrift geladen: ", path, " (", em, &
            " Bildpunkte je Geviert, Reichweite ", reach, ", Zeichen auf Abruf)"
        call note_file_load(LOAD_NOTE_FONT, load_line, asset_path(path), load_started)
    end function api_font_sdf

    ! Zeichen vorab rechnen (Ladezeit statt erstes Setzen); für jede Schrift mit Zeichen auf Abruf.
    subroutine api_font_sdf_prepare(font, text)
        integer(c_int), intent(in) :: font
        character(len=*), intent(in) :: text

        call hud%ensure_font_text(int(font), text)
    end subroutine api_font_sdf_prepare

    ! Wie api_font, mit weiteren Bereichen von Zeichen zur Vorgabe; ranges als Text wie "1024-1279,8470".
    function api_font_with_ranges(path, pixels, ranges) result(id)
        character(len=*), intent(in) :: path, ranges
        integer(c_int), intent(in) :: pixels
        integer(c_int) :: id

        integer, allocatable :: extra(:, :)

        id = -1
        if (.not. parse_ranges(ranges, extra)) then
            print '(4a)', "font: Bereiche nicht lesbar: ", ranges, " für ", path
            return
        end if
        id = load_font(path, pixels, reshape([DEFAULT_RANGES, extra], [2, size(DEFAULT_RANGES, 2) + size(extra, 2)]), &
                       ":" // ranges)
    end function api_font_with_ranges

    ! Liest Bereiche wie "1024-1279, 8470" (dezimal, erste-letzte oder eine Nummer, durch Kommas getrennt). Falsch,
    ! wenn ein Teil keine Nummer ist oder ein Bereich rückwärts läuft.
    function parse_ranges(text, ranges) result(ok)
        character(len=*), intent(in) :: text
        integer, allocatable, intent(out) :: ranges(:, :)
        logical :: ok

        integer :: start, finish, dash, count, status
        integer, allocatable :: kept(:, :)

        allocate (ranges(2, count_commas(text) + 1))
        count = 0
        ok = .false.
        start = 1
        do while (start <= len(text))
            finish = index(text(start:), ",")
            finish = merge(len(text), start + finish - 2, finish == 0)
            if (len_trim(text(start:finish)) > 0) then
                count = count + 1
                dash = index(text(start:finish), "-")
                if (dash == 0) then
                    read (text(start:finish), *, iostat=status) ranges(1, count)
                    ranges(2, count) = ranges(1, count)
                else
                    read (text(start:start + dash - 2), *, iostat=status) ranges(1, count)
                    if (status == 0) read (text(start + dash:finish), *, iostat=status) ranges(2, count)
                end if
                if (status /= 0) return
                if (ranges(1, count) < 0 .or. ranges(2, count) < ranges(1, count)) return
            end if
            start = finish + 2
        end do
        ! Rang 2 nie auf sich selbst zuweisen: Hilfsfeld und move_alloc.
        kept = ranges(:, :count)
        call move_alloc(kept, ranges)
        ok = .true.

    contains

        pure function count_commas(line) result(n)
            character(len=*), intent(in) :: line
            integer :: n

            integer :: at

            n = 0
            do at = 1, len(line)
                if (line(at:at) == ",") n = n + 1
            end do
        end function count_commas

    end function parse_ranges

    ! Gemeinsam für font und font_with_ranges; tag unterscheidet Schriften derselben Datei mit anderen Bereichen.
    function load_font(path, pixels, ranges, tag) result(id)
        character(len=*), intent(in) :: path, tag
        integer(c_int), intent(in) :: pixels
        integer, intent(in) :: ranges(:, :)
        integer(c_int) :: id

        character(len=:), allocatable :: key, error
        integer(c_int8_t), allocatable :: image(:, :, :)
        type(font_file) :: source
        type(type_face) :: face
        character(len=12) :: number
        integer :: i, height

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        id = -1
        height = merge(int(pixels), 64, pixels > 0)
        height = min(max(height, 8), 256)
        write (number, '(i0)') height
        key = "font:" // asset_path(path) // ":" // trim(number) // tag
        do i = 1, font_count
            if (font_keys(i)%text == key) then
                id = int(i, c_int)
                return
            end if
        end do
        if (font_count >= MAX_FONTS) then
            print '(2a)', "font: kein Platz mehr für Schriften: ", path
            return
        end if
        call source%load(asset_path(path), error)
        if (.not. source%ready) then
            print '(4a)', "font: ", path, ": ", error
            return
        end if
        call bake_face(source, height, image, face, ranges)
        face%texture = texture_files%from_pixels(key, image)
        if (hud%add_font(face) == 0) then
            print '(2a)', "font: Atlas nicht anlegbar: ", path
            return
        end if
        font_count = font_count + 1
        font_keys(font_count)%text = key
        id = int(font_count, c_int)
        allocate (character(len=len(path) + 256) :: load_line)
        write (load_line, '(3a, i0, a, i0, a, i0, a, i0, a)') "Schrift geladen: ", path, " (", height, " Bildpunkte, ", size(face%codes), &
            " Zeichen, Atlas ", size(image, 2), " x ", size(image, 3), ")"
        call note_file_load(LOAD_NOTE_FONT, load_line, asset_path(path), load_started)
    end function load_font

    function api_text_width(font, text, size) result(width)
        integer(c_int), intent(in) :: font
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: size
        real(c_float) :: width

        call hud%ensure_font_text(int(font), text)
        width = hud%text_width(int(font), text, size)
    end function api_text_width

    ! Waagerechte Ausdehnung nach einer Drehung um 90° (Breite und Höhe des Blocks sind vertauscht); ohne Drehung
    ! dieselbe Zahl wie text_width.
    function api_text_width_rotated(font, text, size, rotation) result(width)
        integer(c_int), intent(in) :: font, rotation
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: size
        real(c_float) :: width

        call hud%ensure_font_text(int(font), text)
        width = hud%text_extent(int(font), text, size, int(rotation))
    end function api_text_width_rotated

    ! ui2a: Die Zeilen, die das native Layout bei :wrap true bei dieser Breite bildet, mit Zeilenwechseln verbunden.
    ! ui.wrap zerlegt sie in eine Liste. Nicht endliche oder nicht positive Angaben liefern einen leeren Text.
    function api_wrap_text(font, text, size, width) result(address)
        integer(c_int), intent(in) :: font
        character(len=*), intent(in) :: text
        real(c_float), intent(in) :: size, width
        type(c_ptr) :: address

        if (.not. (size > 0.0_c_float) .or. .not. (width >= 0.0_c_float) .or. &
            .not. all(abs([size, width]) <= huge(width))) then
            address = shared_text("")
            return
        end if
        call hud%ensure_font_text(int(font), text)
        address = shared_text(hud%wrap_text(int(font), text, size, width))
    end function api_wrap_text

    function api_fixed_steps() result(fixed)
        logical(c_bool) :: fixed

        fixed = logical(fixed_steps, c_bool)
    end function api_fixed_steps

    function api_window_height() result(height)
        real(c_float) :: height

        height = window_pixels
    end function api_window_height

    ! Breite der Zeichenfläche beim jetzigen Seitenverhältnis des Fensters; ihre Höhe ist immer 720.
    function api_canvas_width() result(width)
        real(c_float) :: width

        width = canvas_width
    end function api_canvas_width

    ! Auflösung der Szene als Anteil an Breite und Höhe des Fensters (SCENE_SHARE_LEAST bis 1; 1 ist die Vorgabe:
    ! wie das Fenster). Eine feste Höhe (set_scene_height) entfällt damit. Was keine Zahl ist, bleibt ohne Wirkung.
    ! Der Renderer bekommt sie mit dem nächsten Bild; Text, Flächen, Mauszeiger und Linien bleiben in der Auflösung
    ! des Fensters.
    subroutine api_set_scene_resolution(share)
        real(c_float), intent(in) :: share

        if (.not. abs(share) <= huge(share)) return
        scene_share = min(max(share, SCENE_SHARE_LEAST), 1.0_c_float)
        scene_pixels = 0
        scene_lines = 0
    end subroutine api_set_scene_resolution

    ! Auflösung der Szene als feste Höhe in Bildpunkten (etwa 720), gleich wie groß das Fenster ist; die Breite
    ! folgt dessen Seitenverhältnis. Höher als das Fenster wird die Szene nie gerechnet. 0 oder weniger: keine feste
    ! Höhe, die Szene ist wieder so groß wie das Fenster.
    subroutine api_set_scene_height(lines)
        integer(c_int), intent(in) :: lines

        scene_share = 1.0_c_float
        scene_pixels = 0
        scene_lines = 0
        if (lines > 0) scene_lines = max(int(lines), SCENE_LINES_LEAST)
    end subroutine api_set_scene_height

    subroutine api_set_smooth_scroll(on)
        logical(c_bool), intent(in) :: on
        smooth_scroll=on
    end subroutine
    subroutine api_set_step_blend(on)
        logical(c_bool), intent(in) :: on
        step_blend=on
    end subroutine

    logical(c_bool) function api_set_scene_pixels(width, height, mode) result(ok)
        integer(c_int), intent(in) :: width, height, mode
        ok = pixel_size_allowed([int(width),int(height)]) &
             .and. mode >= PIXEL_INTEGER .and. mode <= PIXEL_FIT_HEIGHT
        if (.not. ok) return
        if (scene_pixels(3) == 0) pixel_bloom_requested = .false.
        scene_pixels = [width,height,mode]
        scene_share = 1
        scene_lines = 0
    end function

    subroutine api_set_scene_border(red, green, blue)
        real(c_float), intent(in) :: red, green, blue
        real(c_float) :: color(3)
        color = [red,green,blue]
        if (all(abs(color) <= huge(red))) scene_border = max(0.0_c_float,min(1.0_c_float,color))
    end subroutine

    ! Vollbild ein oder aus: randlos in der Auflösung des Bildschirms (der Bildschirm wird nie umgeschaltet; kleiner
    ! rechnen ist Sache von set_scene_resolution). Liefert, ob es gilt; sonst steht der Grund im Terminal.
    function api_set_fullscreen(on) result(ok)
        logical(c_bool), intent(in) :: on
        logical(c_bool) :: ok

        ok = logical(window_set_fullscreen(window_handle, logical(on)), c_bool)
    end function api_set_fullscreen

    ! Größe des Fensters (16 bis 16384 je Seite). Im Vollbild gilt sie für die Rückkehr ins Fenster. Bildschirmfotos
    ! haben von da an dieses Format. Liefert, ob das System den Wunsch angenommen hat; was gilt, sagt window_values.
    function api_set_window_size(width, height) result(ok)
        integer(c_int), intent(in) :: width, height
        logical(c_bool) :: ok

        integer :: lower(2)

        ok = .false._c_bool
        if (width < 16 .or. height < 16 .or. width > 16384 .or. height > 16384) then
            print '(a, i0, a, i0, a)', "Fenstergröße: ", width, " x ", height, " liegt nicht zwischen 16 und 16384 je Seite."
            return
        end if
        ! SDL hebt eine Größe unter der Mindestgröße an; das Format der Bildschirmfotos folgt dem, was gilt.
        lower = window_minimum(window_handle)
        ok = logical(window_resize(window_handle, max(int(width), lower(1)), max(int(height), lower(2))), c_bool)
        if (ok) window_format = [max(int(width), lower(1)), max(int(height), lower(2))]
    end function api_set_window_size

    ! Mindestgröße des Fensters (0 bis 16384 je Seite; 0, 0 hebt sie auf). Liefert, ob das System sie angenommen hat.
    function api_set_window_min_size(width, height) result(ok)
        integer(c_int), intent(in) :: width, height
        logical(c_bool) :: ok

        ok = .false._c_bool
        if (width < 0 .or. height < 0 .or. width > 16384 .or. height > 16384) then
            print '(a, i0, a, i0, a)', "Mindestgröße des Fensters: ", width, " x ", height, &
                " liegt nicht zwischen 0 und 16384 je Seite."
            return
        end if
        ok = logical(window_set_minimum(window_handle, int(width), int(height)), c_bool)
    end function api_set_window_min_size

    ! Ein Szenenpixel in dp. Dasselbe gerundete Zielrechteck bestimmt den Filter und die Strahlabfrage.
    function api_ui_pixel(slot) result(address)
        integer(c_int), intent(in) :: slot
        type(c_ptr) :: address
        real(c_float), target, save :: result_dp(2)
        integer :: window_size(2),area(4),extent(2),box(4)
        result_dp=0
        address=c_loc(result_dp)
        if (slot<0 .or. slot>size(viewport_active)) return
        window_size=max(1,nint([canvas_width/CANVAS_HEIGHT,1.0_c_float]*window_pixels))
        area=[0,0,window_size]
        if (slot>0) then
            if (.not.viewport_active(slot)) return
            area=viewport_pixels(viewport_rect(:,slot),window_size(1),window_size(2))
        end if
        box=area
        if (scene_pixels(3)>0) then
            extent=pixel_extent(scene_pixels,area(3:4))
            box=pixel_rectangle(extent,area(3:4),scene_pixels(3))
        else
            extent=scene_extent(scene_share,scene_lines,area(3),area(4),window_size(2))
        end if
        result_dp=real(box(3:4),c_float)/extent/max(display_scale*ui_scale,1.0e-6_c_float)
    end function

    ! Der Stand von Fenster und Bild, zwölf Zahlen: 0 Vollbild (1) oder nicht (0); 1, 2 Größe des Fensters in den
    ! Einheiten des Systems; 3, 4 Größe seiner Zeichenfläche in Bildpunkten; 5, 6 Größe des Bildschirms in
    ! Bildpunkten (0: unbekannt); 7 gewünschter Anteil der Auflösung der Szene; 8 gewünschte feste Höhe (0: keine);
    ! 9, 10 Größe, in der die Szene bei diesem Fenster gerechnet wird; 11 Zahl der Vorschläge für display_height.
    ! Ohne Fenster (--headless) gilt die verlangte Größe, und der Bildschirm ist unbekannt.
    function api_window_values() result(address)
        type(c_ptr) :: address

        real(c_float), save, target :: report(12) = 0.0_c_float
        integer :: units(2), pixels(2), display(2), extent(2), listed(MAX_HEIGHTS), count, i, limit

        call window_extent(window_handle, units, pixels)
        if (any(pixels <= 0)) then
            ! Ohne Fenster: was die Engine für Zeichenfläche und Maus annimmt.
            pixels = [max(nint(canvas_width * window_pixels / CANVAS_HEIGHT), 1), max(nint(window_pixels), 1)]
            units = pixels
        end if
        display = display_extent(window_handle)
        extent = scene_extent(scene_share, scene_lines, pixels(1), pixels(2), pixels(2))
        if (scene_pixels(3) > 0) extent = pixel_extent(scene_pixels,pixels)

        ! Die Vorschläge: nichts, was höher ist als der Bildschirm (ohne Auskunft: als das Fenster).
        limit = display(2)
        if (limit <= 0) limit = pixels(2)
        call display_heights(window_handle, listed, count)
        offered_count = 0
        call offer(limit)
        do i = 1, count
            call offer(listed(i))
        end do
        do i = 1, size(USUAL_HEIGHTS)
            call offer(USUAL_HEIGHTS(i))
        end do

        report = [merge(1.0_c_float, 0.0_c_float, window_is_fullscreen(window_handle)), real(units, c_float), &
                  real(pixels, c_float), real(display, c_float), scene_share, real(scene_lines, c_float), &
                  real(extent, c_float), real(offered_count, c_float)]
        address = c_loc(report)

    contains

        ! Nimmt eine Höhe absteigend in die Vorschläge auf, wenn sie passt und noch fehlt.
        subroutine offer(lines)
            integer, intent(in) :: lines

            integer :: k, place

            if (lines < SCENE_LINES_LEAST .or. lines > limit .or. offered_count == MAX_HEIGHTS) return
            place = offered_count + 1
            do k = 1, offered_count
                if (offered_heights(k) <= lines) then
                    place = k
                    exit
                end if
            end do
            if (place <= offered_count) then
                if (offered_heights(place) == lines) return
            end if
            offered_heights(place + 1:offered_count + 1) = offered_heights(place:offered_count)
            offered_heights(place) = lines
            offered_count = offered_count + 1
        end subroutine offer

    end function api_window_values

    ! Der Vorschlag Nummer index (ab 0, absteigend) für die Höhe der Szene, wie window_values sie zuletzt
    ! zusammengestellt hat; 0, wenn es ihn nicht gibt.
    function api_display_height(index) result(lines)
        integer(c_int), intent(in) :: index
        integer(c_int) :: lines

        lines = 0
        if (index >= 0 .and. index < offered_count) lines = int(offered_heights(index + 1), c_int)
    end function api_display_height

    subroutine api_set_escape_quits(quits)
        logical(c_bool), intent(in) :: quits

        escape_quits = logical(quits)
    end subroutine api_set_escape_quits

    subroutine api_quit()
        quit_requested = .true.
    end subroutine api_quit

    subroutine api_set_auto_exposure(on, least, most)
        logical(c_bool), intent(in) :: on
        real(c_float), intent(in) :: least, most

        lights%auto_exposure = logical(on)
        if (least > 0.0_c_float) lights%exposure_least = least
        if (most > 0.0_c_float) lights%exposure_most = max(most, lights%exposure_least)
    end subroutine api_set_auto_exposure

    subroutine api_set_paused(on)
        logical(c_bool), intent(in) :: on

        paused = logical(on)
    end subroutine api_set_paused

    function api_paused() result(flag)
        logical(c_bool) :: flag

        flag = logical(paused, c_bool)
    end function api_paused

    subroutine api_set_camera_ortho(height)
        real(c_float), intent(in) :: height
        logical, save :: reported = .false.

        if (.not. ieee_is_finite(height) .or. height < 0) return
        camera%ortho = height > 0
        if (camera%ortho) then
            camera%ortho_height = height
            if (.not. reported) print '(a)', 'Orthografische Spielkamera: Schatten und perspektivische Bildwirkungen aus.'
            reported = .true.
        end if
    end subroutine api_set_camera_ortho

    function api_camera_ortho() result(height)
        real(c_float) :: height
        height = merge(camera%ortho_height, 0.0_c_float, camera%ortho)
    end function api_camera_ortho

    subroutine api_set_camera_lens(fov_degrees, near, far)
        real(c_float), intent(in) :: fov_degrees, near, far

        real(c_float), parameter :: RADIANS_PER_DEGREE = acos(-1.0_c_float) / 180.0_c_float

        ! Unsinnige Werte würden die Projektion zerstören und bleiben deshalb ohne Wirkung.
        if (fov_degrees <= 0.0_c_float .or. fov_degrees >= 180.0_c_float .or. near <= 0.0_c_float .or. far <= near) return
        camera%fov_y = fov_degrees * RADIANS_PER_DEGREE
        camera%near = near
        camera%far = far
    end subroutine api_set_camera_lens

    subroutine api_set_window_title(title)
        character(len=*), intent(in) :: title

        logical :: ignored

        if (c_associated(window_handle)) ignored = sdl_set_window_title(window_handle, f_c_str(title))
    end subroutine api_set_window_title

    subroutine api_set_camera(eye_x, eye_y, eye_z, target_x, target_y, target_z)
        real(c_float), intent(in) :: eye_x, eye_y, eye_z, target_x, target_y, target_z

        camera%eye = [eye_x, eye_y, eye_z]
        camera%target = [target_x, target_y, target_z]
    end subroutine api_set_camera

    ! Neigung der Kamera um ihre Blickachse im Bogenmaß; positiv neigt nach rechts. Sie bleibt, bis sie neu gesetzt
    ! wird (set_camera ändert sie nicht), und mischt zwischen zwei Schritten mit wie Standort und Blickziel. Was
    ! keine Zahl ist, bleibt ohne Wirkung; der Winkel wird auf -Pi bis Pi gefaltet, damit das Mischen den kurzen Weg
    ! nimmt.
    ! Oben-Vektor der Spielkamera, auch bei Blick entlang der Weltsenkrechten. Lauter Nullen nimmt ihn zurück.
    subroutine api_set_camera_up(up_x, up_y, up_z)
        real(c_float), intent(in) :: up_x, up_y, up_z

        if (.not. all(ieee_is_finite([up_x, up_y, up_z]))) return
        camera%up = [up_x, up_y, up_z]
    end subroutine api_set_camera_up

    subroutine api_set_camera_roll(angle)
        real(c_float), intent(in) :: angle

        real(c_float), parameter :: HALF_TURN = acos(-1.0_c_float)

        if (.not. abs(angle) <= huge(angle)) return
        camera%roll = angle
        if (abs(angle) > HALF_TURN) camera%roll = modulo(angle + HALF_TURN, 2.0_c_float * HALF_TURN) - HALF_TURN
    end subroutine api_set_camera_roll

    ! Der Stand der Kamera, wie ihn set_camera, set_camera_lens, set_camera_roll und set_camera_up zuletzt gesetzt
    ! haben (der des Schritts, nicht die fürs Bild gemischte Lage): Standort, Blickziel, Öffnungswinkel in Grad, nah,
    ! fern, Neigung im Bogenmaß, danach der Oben-Vektor (lauter Nullen: Weltsenkrechte).
    function api_camera_values() result(address)
        type(c_ptr) :: address

        real(c_float), parameter :: DEGREES_PER_RADIAN = 180.0_c_float / acos(-1.0_c_float)
        real(c_float), save, target :: camera_report(13) = 0.0_c_float

        camera_report = [camera%eye, camera%target, camera%fov_y * DEGREES_PER_RADIAN, camera%near, camera%far, &
                         camera%roll, camera%up]
        address = c_loc(camera_report)
    end function api_camera_values

    ! Blickrichtung je Bild statt gemischt (die Lage mischt weiter); ohne Aufruf bleibt jedes Bild unberührt.
    subroutine api_set_camera_look_per_frame(on)
        logical(c_bool), intent(in) :: on

        call scene_set_camera_look_per_frame(logical(on))
    end subroutine api_set_camera_look_per_frame

    function api_camera_look_per_frame() result(on)
        logical(c_bool) :: on

        on = scene_camera_look_per_frame()
    end function api_camera_look_per_frame

    ! Empfindlichkeit der Maus je Achse für den Blick je Bild (Bogenmaß je Bildpunkt, Vorzeichen wie die Achse
    ! im Schritt) und die Neigungsgrenze der Steuerung. Die Steuerung ruft das in jedem Schritt neu; ohne Nennung (0)
    ! steht die Kamera im Bild wie im Schritt, und eine Angabe aus einem früheren Schritt gilt nicht mehr.
    subroutine api_set_camera_look_sensitivity(gain_x, gain_y, pitch_limit)
        real(c_float), intent(in) :: gain_x, gain_y, pitch_limit

        call scene_set_camera_look_sensitivity(gain_x, gain_y, pitch_limit)
    end subroutine api_set_camera_look_sensitivity

    ! Die Kamera, mit der das letzte Bild zusammengestellt wurde (gemischt, mit Blick je Bild): 0..2 Standort,
    ! 3..5 Blickziel, 6 Neigung, 7..9 Oben-Vektor. Vor dem ersten Bild lauter Nullen.
    function api_camera_image_values() result(address)
        type(c_ptr) :: address

        real(c_float), save, target :: image_report(10) = 0.0_c_float

        image_report = [view_camera%eye, view_camera%target, view_camera%roll, view_camera%up]
        address = c_loc(image_report)
    end function api_camera_image_values

    ! Rechts- und Hochachse, mit der das letzte Bild zusammengestellt wurde: 0..2 rechts, 3..5 hoch. Die Achsen
    ! stammen aus derselben Blickmatrix wie das Bild (camera_matrix), nicht aus einer zweiten Rechnung: Was dort
    ! entartet, ist auch hier keine gültige Achse. Vor dem ersten Bild lauter Nullen.
    function api_camera_image_basis() result(address)
        type(c_ptr) :: address

        real(c_float), save, target :: basis_report(6) = 0.0_c_float
        real(c_float) :: forward(3), right(3), above(3), view_projection(4, 4)

        forward = view_camera%target - view_camera%eye
        basis_report = 0.0_c_float
        if (norm2(forward) < 1.0e-9_c_float) then
            address = c_loc(basis_report)
            return
        end if
        view_projection = camera_matrix(view_camera, 1.0_c_float)
        ! Die ersten beiden Zeilen der Blickmatrix sind Quer- und Hochachse, von der Projektion nur gestreckt.
        right = view_projection(1, 1:3)
        above = view_projection(2, 1:3)
        if (all(ieee_is_finite(right)) .and. all(ieee_is_finite(above)) .and. &
            norm2(right) > 1.0e-9_c_float .and. norm2(above) > 1.0e-9_c_float) &
            basis_report = [normalize(right), normalize(above)]
        address = c_loc(basis_report)
    end function api_camera_image_basis

    ! Ansicht der Szene im Rechteck. Das Rechteck kommt in Einheiten der Zeichenfläche (720 hoch, y nach
    ! unten); die Engine rechnet es beim Zeichnen in Bildpunkte um. width oder height 0 schaltet das Rechteck ab.
    subroutine api_set_viewport(x, y, width, height)
        real(c_float), intent(in) :: x, y, width, height

        viewport_active(1) = .false.
        viewport_rect(:, 1) = 0.0_c_float
        if (width <= 0.0_c_float .or. height <= 0.0_c_float) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        viewport_rect(:, 1) = [x, y, width, height]
        viewport_active(1) = .true.
    end subroutine api_set_viewport

    ! Standort und Blickziel der Kamera des Rechtecks; Linse mit api_set_viewport_lens. Wie set_camera wirkt sie auf
    ! den Stand des Schritts und wird zwischen zwei Schritten gemischt.
    subroutine api_set_viewport_camera(eye_x, eye_y, eye_z, target_x, target_y, target_z)
        real(c_float), intent(in) :: eye_x, eye_y, eye_z, target_x, target_y, target_z

        viewport_camera(1)%eye = [eye_x, eye_y, eye_z]
        viewport_camera(1)%target = [target_x, target_y, target_z]
    end subroutine api_set_viewport_camera

    subroutine api_set_viewport_lens(fov_degrees, near, far)
        real(c_float), intent(in) :: fov_degrees, near, far

        real(c_float), parameter :: RADIANS_PER_DEGREE = acos(-1.0_c_float) / 180.0_c_float

        if (fov_degrees <= 0.0_c_float .or. fov_degrees >= 180.0_c_float .or. near <= 0.0_c_float .or. far <= near) return
        viewport_camera(1)%fov_y = fov_degrees * RADIANS_PER_DEGREE
        viewport_camera(1)%near = near
        viewport_camera(1)%far = far
    end subroutine api_set_viewport_lens

    ! Stand der Kamera des Rechtecks wie api_camera_values, einschließlich des Rechtecks: 0..2 Standort, 3..5
    ! Blickziel, 6 Öffnungswinkel in Grad, 7 nah, 8 fern, 9 Neigung, 10..13 Rechteck in Einheiten der Zeichenfläche,
    ! 14 an (1) oder aus (0).
    function api_viewport_camera_values() result(address)
        type(c_ptr) :: address

        real(c_float), parameter :: DEGREES_PER_RADIAN = 180.0_c_float / acos(-1.0_c_float)
        real(c_float), save, target :: report(15) = 0.0_c_float

        report(1:3) = viewport_camera(1)%eye
        report(4:6) = viewport_camera(1)%target
        report(7) = viewport_camera(1)%fov_y * DEGREES_PER_RADIAN
        report(8) = viewport_camera(1)%near
        report(9) = viewport_camera(1)%far
        report(10) = viewport_camera(1)%roll
        report(11:14) = viewport_rect(:, 1)
        report(15) = merge(1.0_c_float, 0.0_c_float, viewport_active(1))
        address = c_loc(report)
    end function api_viewport_camera_values

    subroutine api_set_viewport_at(slot, x, y, width, height)
        integer(c_int), intent(in) :: slot
        real(c_float), intent(in) :: x, y, width, height

        if (slot < 1 .or. slot > 4) return
        viewport_active(slot) = .false.
        viewport_rect(:, slot) = 0.0_c_float
        if (width <= 0.0_c_float .or. height <= 0.0_c_float) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        viewport_rect(:, slot) = [x, y, width, height]
        viewport_active(slot) = .true.
    end subroutine api_set_viewport_at

    ! Standort und Blickziel der Kamera des Rechtecks; Linse mit api_set_viewport_lens_at. Wie set_camera wirkt sie auf
    ! den Stand des Schritts und wird zwischen zwei Schritten gemischt.
    subroutine api_set_viewport_camera_at(slot, eye_x, eye_y, eye_z, target_x, target_y, target_z)
        integer(c_int), intent(in) :: slot
        real(c_float), intent(in) :: eye_x, eye_y, eye_z, target_x, target_y, target_z

        if (slot < 1 .or. slot > 4) return
        if (.not. all(abs([eye_x, eye_y, eye_z, target_x, target_y, target_z]) <= huge(eye_x))) return
        if (norm2([target_x - eye_x, target_y - eye_y, target_z - eye_z]) < 1.0e-6_c_float) return
        viewport_camera(slot)%eye = [eye_x, eye_y, eye_z]
        viewport_camera(slot)%target = [target_x, target_y, target_z]
    end subroutine api_set_viewport_camera_at

    subroutine api_set_viewport_lens_at(slot, fov_degrees, near, far)
        integer(c_int), intent(in) :: slot
        real(c_float), intent(in) :: fov_degrees, near, far

        real(c_float), parameter :: RADIANS_PER_DEGREE = acos(-1.0_c_float) / 180.0_c_float

        if (slot < 1 .or. slot > 4) return
        if (.not. all(abs([fov_degrees, near, far]) <= huge(near))) return
        if (fov_degrees <= 0.0_c_float .or. fov_degrees >= 180.0_c_float .or. near <= 0.0_c_float .or. far <= near) return
        viewport_camera(slot)%fov_y = fov_degrees * RADIANS_PER_DEGREE
        viewport_camera(slot)%near = near
        viewport_camera(slot)%far = far
    end subroutine api_set_viewport_lens_at

    ! Stand der Kamera des Rechtecks wie api_camera_values, einschließlich des Rechtecks: 0..2 Standort, 3..5
    ! Blickziel, 6 Öffnungswinkel in Grad, 7 nah, 8 fern, 9 Neigung, 10..13 Rechteck in Einheiten der Zeichenfläche,
    ! 14 an (1) oder aus (0).
    function api_viewport_camera_values_at(slot) result(address)
        integer(c_int), intent(in) :: slot
        type(c_ptr) :: address

        real(c_float), parameter :: DEGREES_PER_RADIAN = 180.0_c_float / acos(-1.0_c_float)
        real(c_float), save, target :: report(17) = 0.0_c_float

        address = c_loc(report)
        report = 0.0_c_float
        if (slot < 1 .or. slot > 4) return
        report(1:3) = viewport_camera(slot)%eye
        report(4:6) = viewport_camera(slot)%target
        report(7) = viewport_camera(slot)%fov_y * DEGREES_PER_RADIAN
        report(8) = viewport_camera(slot)%near
        report(9) = viewport_camera(slot)%far
        report(10) = viewport_camera(slot)%roll
        report(11:14) = viewport_rect(:, slot)
        report(15) = merge(1.0_c_float, 0.0_c_float, viewport_active(slot))
        report(16) = merge(1.0_c_float, 0.0_c_float, viewport_camera(slot)%ortho)
        report(17) = viewport_camera(slot)%ortho_height
        address = c_loc(report)
    end function api_viewport_camera_values_at

    subroutine api_set_viewport_ortho(slot, on, height)
        use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
        integer(c_int), intent(in) :: slot
        logical(c_bool), intent(in) :: on
        real(c_float), intent(in) :: height

        if (slot < 1 .or. slot > 4) return
        if (.not. ieee_is_finite(height)) return
        if (height <= 0.0_c_float) return
        viewport_camera(slot)%ortho = logical(on)
        viewport_camera(slot)%ortho_height = height
    end subroutine api_set_viewport_ortho

    ! Oben-Vektor der Kamera eines Platzes (Länge beliebig, wird senkrecht zum Blick gemacht); 0, 0, 0 stellt die
    ! Weltsenkrechte wieder her (Vorgabe, jede Matrix wie ohne diesen Aufruf). Nicht Endliches bleibt ohne Wirkung.
    subroutine api_set_viewport_up_at(slot, up_x, up_y, up_z)
        integer(c_int), intent(in) :: slot
        real(c_float), intent(in) :: up_x, up_y, up_z

        if (slot < 1 .or. slot > 4) return
        if (.not. all(abs([up_x, up_y, up_z]) <= huge(up_x))) return
        viewport_camera(slot)%up = [up_x, up_y, up_z]
    end subroutine api_set_viewport_up_at

    ! Der gesetzte Oben-Vektor eines Platzes (drei Zahlen, Nullen: Weltsenkrechte oder ungültiger Platz).
    function api_viewport_up_values_at(slot) result(address)
        integer(c_int), intent(in) :: slot
        type(c_ptr) :: address

        real(c_float), save, target :: report(3) = 0.0_c_float

        report = 0.0_c_float
        if (slot >= 1 .and. slot <= 4) report = viewport_camera(slot)%up
        address = c_loc(report)
    end function api_viewport_up_values_at

    function api_viewport_under_pointer() result(slot)
        use :: engine_world, only: mouse_values
        integer(c_int) :: slot

        slot = api_viewport_at(mouse_values(6), mouse_values(7))
    end function api_viewport_under_pointer

    function api_viewport_at(x, y) result(slot)
        use :: pick_geometry, only: viewport_at
        real(c_float), intent(in) :: x, y
        integer(c_int) :: slot

        slot = int(viewport_at(viewport_rect, viewport_active, x, y), c_int)
    end function api_viewport_at

end module api_view
