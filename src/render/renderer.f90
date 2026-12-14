! Zeichnet die Szene: eine Liste von Aufträgen, jeder mit Mesh-Bereich, Textur und Grundfarbe für beliebig viele
! Exemplare (Instancing), mit Tiefenpuffer. Die Modellmatrizen aller Entities liegen in einem Speicher-Buffer auf
! der GPU; jedes Exemplar bringt nur die Nummer seiner Entity mit. Deckende Aufträge kommen zuerst, durchsichtige
! danach mit Blending und ohne in den Tiefenpuffer zu schreiben; ihre Reihenfolge bestimmt die Engine.
! Gerechnet wird in linearen Farben: Texturen und Swapchain sind sRGB-Formate, die GPU wandelt beim Lesen und Schreiben.
module renderer
    use :: reflection_probes, only: PROBE_ROWS, MAX_REFLECTION_PROBES
    use :: parallax_data, only: parallax_draw, dependent_draw, PARALLAX_VALUES
    use :: view_effects, only: view_border_settings
    use :: diffuse_models, only: DIFFUSE_DEFAULT
    use :: edge_filters, only: EDGE_DEFAULT, EDGE_OFF
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_double, c_f_pointer, c_float, c_int, c_int8_t, c_int16_t, c_int32_t, c_int64_t, &
                                           c_loc, c_null_ptr, c_ptr, c_sizeof
    use :: gpu_helpers, only: bind_fragment_storage_textures, begin_depth_pass, bind_fragment_samplers, bind_vertex_buffers, bind_vertex_storage_buffers, &
                            bind_fragment_storage_buffers, begin_render_pass, create_buffer_from, &
                              load_shader, wait_gpu_fences
    use :: math3d, only: cross, look_at, normalize, perspective, orthographic, roll_axes, hinted_axes
    use :: effects, only: MAX_PARTICLES, SPRITE_FLOATS
    use :: decals, only: DECAL_FLOATS, MAX_SHOWN
    use :: world_texts, only: WORLD_GLYPH_FLOATS
    use :: light_cells, only: LIGHT_GPU_WORDS, LIGHT_HEADER_WORDS, CELL_WORDS, light_data_used, light_word, light_layout, &
                           light_layers_listed
    use :: area_environment, only: AREA_SET_WORDS => AREA_SET_FLOATS
    use :: meshes, only: FLOAT_BYTES, FLOATS_PER_VERTEX, gpu_mesh
    use :: textures, only: create_cube_texture, create_empty_layers
    use :: uv_specialization, only: UV_SPECIAL_VALUES, UV_VERTEX_WIDE_CONSTANTS
    use :: atmosphere_light, only: sky_supply
    use :: atmosphere, only: atmosphere_state, atmosphere_uniforms
    use :: pipelines, only: INSTANCE_BYTES, SHADOW_ATLAS_HEIGHT, SHADOW_ATLAS_WIDTH, SHADOW_CASCADES, SHADOW_MAP_SIZE, &
        SHADOW_VIEWS, SPOT_MAP_SIZE, SPOT_SHADOWS, create_sprite_pipeline, create_world_text_pipeline, create_decal_pipeline, create_pipeline, create_sampler, create_screen_pipeline, &
                            create_shadow_objects, create_shadow_pipeline, supported_depth_format, map_sampler_info, &
                            create_stencil_pipeline, stencil_format_supported, &
                            DESTINATION_SCREEN
    use :: platform, only: game_window
    use :: load_hint, only: hint_prepare_begin, hint_prepare_end, hint_frame_begin, hint_frame_end
    use :: color_lut, only: lut_binding
    use :: color_grade, only: color_settings
    use :: exposure_control, only: exposure_settings
    use :: pixel_canvas, only: pixel_extent, PIXEL_LIMIT
    use :: post, only: post_chain, post_settings, post_targets
    use :: lens_dirt, only: lens_dirt_mask
    use :: flares, only: flare_frame
    use :: line_overlay, only: line_layer
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_pixels, only: SDL_PIXELFORMAT_ABGR8888, sdl_fcolor
    use :: sdl3_stdinc, only: f_c_str, sint32, uint32
    use :: sdl3_surface, only: sdl_create_surface_from, sdl_destroy_surface, sdl_save_png
    use :: text_overlay, only: text_layer, CANVAS_HEIGHT
    use :: ui_draw, only: MAX_VIEWS
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: scene_renderer, camera_view, draw_batch, frame_scene, light_setup, camera_matrix, camera_look, decal_draw
    public :: world_text_draw
    public :: MAX_VIEWS
    ! So viele Bilder aus save-view dürfen zugleich auf ihr Rücklesen warten (wie acht Fotos je Bild); ein weiteres
    ! wartet auf das älteste.
    integer, parameter, public :: MAX_VIEW_SAVES = 8
    ! Welttext: so viele Zeichen fasst der Speicher-Buffer (je Zeichen 32 Bytes, zusammen 2 MiB); er entsteht
    ! erst mit dem ersten Text. Was darüber hinausgeht, zählt engine-seitig als Kürzung (api_world_texts).
    integer, parameter, public :: MAX_WORLD_GLYPHS = 65536
    integer, parameter :: WORLD_GLYPH_BYTES = WORLD_GLYPH_FLOATS * 4
    ! Bänder: so viele fasst der Speicher-Buffer (je Band 48 Bytes,
    ! zusammen 768 KiB); er entsteht erst mit dem ersten Band. Mehr legt api_ribbons nicht an.
    integer, parameter, public :: MAX_RIBBONS = 16384
    public :: camera_continues, camera_run_last, camera_drawable, camera_batch_counts, camera_report

    public :: camera_draw_counts, camera_counts_known
    ! Letztes gezeichnetes Bild: wirkliche Netzaufrufe, Aufrufe vorher, mögliche Ersparnis; Haupt-/Nebenansicht.
    integer, save :: camera_draw_counts(3, 2) = 0
    logical, save :: camera_counts_known(2) = .false.
    integer(int64), save :: camera_sums(3, 2) = 0_int64, camera_frames(2) = 0_int64
    ! Wie oft der GPU-Satz je Platz einer Ansicht angelegt wurde (Skript view-count :sets).
    integer, save, public :: view_sets_made(MAX_VIEWS) = 0

    public :: uv_draw_uniforms, uv_draw_of, uv_programmed
    public :: scene_extent, viewport_pixels

    ! Schablonenmasken (Lichtmasken). Höchstens so viele je Bild; jede baut in einem eigenen Durchgang ihr
    ! Volumen auf und prüft danach ihre Beiträge (engine_world%MAX_STENCIL_MASKS hält dieselbe Zahl).
    integer, parameter, public :: MAX_STENCIL_MASKS = 8

    ! Auflösung der Szene: kleinster Anteil an der Größe des Ziels und kleinste feste Höhe in Bildpunkten.
    real(c_float), parameter, public :: SCENE_SHARE_LEAST = 0.25_c_float
    ! Obergrenze für Lage und Größe eines Ansichtsrechtecks in Bildpunkten (viewport_pixels).
    real(c_float), parameter :: VIEWPORT_PIXEL_LIMIT = 1.0e6_c_float
    integer, parameter, public :: SCENE_LINES_LEAST = 90


    integer, parameter :: CHANNELS = 4
    integer, parameter :: MATRIX_BYTES = 64
    ! Farbformate, die das Bildschirmfoto kennt, getrennt nach der Reihenfolge der Kanäle im Speicher.
    integer(c_int), parameter :: BLUE_FIRST_FORMATS(2) = [SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM, &
                                                          SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM_SRGB]
    integer(c_int), parameter :: RED_FIRST_FORMATS(2) = [SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM, &
                                                         SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB]
    ! Bytefolge rot, grün, blau, alpha auf Little-Endian-Rechnern. SDL_PIXELFORMAT_RGBA32 des Bindings ist
    ! dafür nicht brauchbar: Dessen Präprozessor-Abfrage der Byte-Reihenfolge wählt immer den Big-Endian-Zweig.
    integer(c_int), parameter :: PIXELFORMAT_RGBA_BYTES = int(SDL_PIXELFORMAT_ABGR8888, c_int)

    type :: camera_view
        real(c_float) :: eye(3) = [0.0_c_float, 0.0_c_float, 3.0_c_float]
        real(c_float) :: target(3) = [0.0_c_float, 0.0_c_float, 0.0_c_float]
        real(c_float) :: fov_y = 0.9_c_float   ! senkrechter Öffnungswinkel im Bogenmaß
        real(c_float) :: near = 0.1_c_float
        real(c_float) :: far = 100.0_c_float
        ! Neigung um die Blickachse im Bogenmaß; positiv neigt die Kamera nach rechts (von hinten gesehen im
        ! Uhrzeigersinn). Mit 0 rechnet jede Stelle Zeile für Zeile wie ohne dieses Feld.
        real(c_float) :: roll = 0.0_c_float
        ! Oben-Vektor der Kamera (Rechteckkameras, set_viewport_up_at). Lauter Nullen (Vorgabe): Die
        ! Weltsenkrechte bestimmt die Hochachse, jede Stelle rechnet wie ohne dieses Feld. Sonst ist die Hochachse dieser
        ! Vektor, senkrecht zum Blick gemacht (math3d%hinted_axes); die Neigung roll kommt danach.
        real(c_float) :: up(3) = 0.0_c_float
        logical :: ortho = .false.
        real(c_float) :: ortho_height = 10.0_c_float
    end type camera_view

    ! Ein Zeichenauftrag: ein Bereich eines Meshes mit einem Material, gezeichnet für eine Reihe von Exemplaren.
    ! Die Exemplare sind die Einträge first_instance .. first_instance + instance_count - 1 der Liste order in
    ! frame_scene. base_color (rot, grün, blau, Deckkraft) multipliziert die Texturfarbe; transparent wählt das
    ! Zeichnen mit Blending.
    integer, parameter, public :: TONE_NONE = 0, TONE_NEUTRAL = 1, TONE_FILMIC = 2, TONE_AGX = 3
    ! Glanz eines Nichtmetalls senkrecht betrachtet (Brechzahl 1,5), bevor das Material ihn färbt oder abschwächt.
    real(c_float), parameter :: DIELECTRIC_F0 = 0.04_c_float
    ! Bit 23 in Wort 9 eines Teils (UV_PART_SCENE_DEPTH_BIT in uv_program_rules.f90; der Renderer liest die Module
    ! der Lader nicht). Die Tiefenkopie steht am Samplerplatz des Würfels, den ein Teil mit Szenentiefe nicht liest.
    integer, parameter :: SCENE_DEPTH_BIT = 23
    ! Bit 27 in Wort 9 (UV_PART_PROCEDURAL_BIT): Das Farbprogramm rechnet Rampen live (Stufe 2). Spezialisiert die
    ! Familie *_uvspecproc, im Rückfall der Interpreter mit SpecId 0 = 2 auf eigenen Plätzen der UV-Achse (8, 9).
    integer, parameter :: PROCEDURAL_BIT = 27
    ! Länge der UV-Achse (letzter Index) der Vorräte material_pipelines, msaa_materials, stencil_materials und der
    ! Bühne mit 4 Abtastungen (program_pipeline_index).
    integer, parameter :: UV_AXIS = 9
    ! Plätze im ersten Index von material_pipelines (material_slot_of): 11 gewöhnliche, dann je Zielmischung 1..4
    ! drei (starr, Haut, Haut mit gewichteten Normalen).
    integer, parameter :: MATERIAL_SLOTS = 11 + 3 * DESTINATION_SCREEN
    ! Ferne Schnittebene der Himmelsmodelle (praktisch keine; die Tiefe gehört nur ihnen).
    real(c_float), parameter :: SKY_MODEL_FAR = 1.0e7_c_float, SKY_MODEL_NEAR = 1.0_c_float
    ! Format des Zwischenbilds: vier Kanäle mit 16 Bit Gleitkomma.
    integer(c_int), parameter :: SCENE_FORMAT = SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT

    type :: draw_batch
        type(gpu_mesh) :: mesh
        integer :: first_index = 0
        integer :: index_count = 0
        type(c_ptr) :: texture = c_null_ptr
        type(c_ptr) :: specular_texture = c_null_ptr, specular_color_texture = c_null_ptr
        logical :: specular_mapped = .false., specular_color_mapped = .false.
        type(c_ptr) :: emissive_texture = c_null_ptr
        logical :: emissive_mapped = .false.
        real(c_float) :: normal_scale = 1.0_c_float
        ! Stärke der Verdeckung aus der Oberflächenkarte (R); 1 lässt sie, wie sie ist.
        real(c_float) :: occlusion_strength = 1.0_c_float
        ! Die gebundene Oberflächenkarte trägt R aus einer glTF occlusionTexture (modell ohne prozeduralen Modus).
        logical :: surface_ao = .false.
        type(c_ptr) :: normal_texture = c_null_ptr
        type(c_ptr) :: surface_texture = c_null_ptr
        ! Lichtkarte (über die zweite Texturkoordinate des Modells gelesen) und ihr Faktor; ohne Karte c_null_ptr
        ! und 0. Flächen mit Lichtkarte bekommen weder Sonne noch Umgebungslicht.
        type(c_ptr) :: lightmap = c_null_ptr
        real(c_float) :: lightmap_scale = 0.0_c_float
        ! Umgebungskarte (Kugelkarte an der Spiegelrichtung), ihre Stärke und ob sie „mal 2“ mischt (sonst kommt sie
        ! als Glanz dazu); ohne Karte c_null_ptr und 0.
        type(c_ptr) :: environment = c_null_ptr
        real(c_float) :: environment_strength = 0.0_c_float
        logical :: environment_double = .false.
        real(c_float) :: base_color(4) = 1.0_c_float
        ! Metall, Rauheit, 1 bei eigener Normalenkarte (sonst 0), Schwelle ausgestanzter Materialien (0: keine)
        real(c_float) :: surface(4) = [0.0_c_float, 0.5_c_float, 0.0_c_float, 0.0_c_float]
        real(c_float) :: emissive(3) = 0.0_c_float
        ! Streuung unter der Oberfläche (Farbe, Stärke), Klarlack (Stärke, Rauheit), Samtglanz (Farbe).
        real(c_float) :: scatter(4) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float]
        real(c_float) :: coat(4) = 0.0_c_float
        real(c_float) :: sheen(4) = 0.0_c_float
        ! Glanzanteil des Nichtmetalls: Farbe und Faktor von 0 bis 1 (alles 1: die üblichen 4 %).
        ! Fünfter Wert transportiert unlit (0/1); im Shader steht er in environment.z. Der sechste ist das
        ! Diffusmodell des Teils (diffuse_models.f90; -1: das der Welt, lights%diffuse_model).
        real(c_float) :: specular(6) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float, -1.0_c_float]
        ! Wie weit die Texturkoordinaten in diesem Bild verschoben sind (wandernde Texturen).
        real(c_float) :: uv_shift(2) = 0.0_c_float
        ! UV-Programme der Karten: der Vierer UvDraw.maps (model_part%uv_program), dahinter UvDraw.vertices (Plätze der
        ! Eckpunktprogramme), UvDraw.color (Wort 9: Farbprogramm), die Materialparameter (Wort 13..28, Float32-Bits) und
        ! die zusätzlichen Materialvierer je Entity (Wort 29..40, UvDraw.dynamic); null ohne Programm. Mit Programm
        ! zeichnet der Auftrag mit einer *_uvprog- oder *_uvspec-Pipeline. Dieselbe Zahl wie UV_PART_WORDS in
        ! uv_program_rules.f90 (die Kopie in engine_scene weist anderes beim Übersetzen ab); die ersten zwölf Wörter
        ! bestimmen die Pipeline.
        integer(c_int32_t) :: uv_program(40) = 0
        ! Uhrziel XOR Quellplatz, je acht Vierbitfelder pro Wort, getrennt für Fragment/Eckpunkt.
        integer(c_int32_t) :: uv_clock_route(2, 0:1) = 0
        ! Schattenauftrag mit Programm der Maske: Zeile (ab 0) seines ersten Exemplars in
        ! frame_scene%shadow_params.
        integer :: param_first = 0
        ! Parallax: Höhe auf der Grafikkarte und Werte des Teils (model_part%parallax); ohne Höhe kein POM. Ob
        ! der Auftrag POM bekommt, sagt parallax_active (deckend, beleuchtet, starr, ohne eigene UV je Karte und
        ! UV-Programme).
        type(parallax_draw) :: parallax
        ! Abhängigkeitskarte der UV-Programme (model_part%dependent): am Abhängigkeitsplatz der *_uvprog- und
        ! *_uvspec-Shader; ohne Karte bindet der Auftrag dort irgendein Bild, das kein Programm liest. Darin auch die
        ! Programmkarten 1 und 2 (die beiden Plätze dahinter).
        type(dependent_draw) :: dependent
        ! Nummer des Modells, zu dem der Auftrag gehört: Daran erkennt mesh.vert beim Überblenden der Detailstufen,
        ! ob er die feinere oder die gröbere zeichnet (siehe visible_kernel).
        integer :: model_index = 0
        logical :: transparent = .false.
        ! Mischart „addieren“ (nur mit transparent): Farbe mal Deckkraft kommt zum Bild dazu, ohne Beleuchtung.
        logical :: additive = .false.
        ! 0 gewöhnliche Mischung, 1 Produkt, 2 doppeltes Produkt, 3 alphaabhängige Summe.
        integer :: destination_blend = 0
        ! Mitte des Teils im Raum der Matrizen seiner Exemplare. Der Renderer braucht sie nicht; die Engine ordnet
        ! danach Durchsichtiges von hinten nach vorn.
        real(c_float) :: center(3) = 0.0_c_float
        ! Haut über Knochen: Die Exemplare nennen dann die erste Gelenkmatrix, und das Mesh braucht seinen skin_buffer.
        logical :: skinned = .false.
        ! Bei Modellen mit Verformungen: wie viele Matrizen hinter der des Exemplars ihre Gewichte stehen.
        integer :: weights_offset = 0
        ! Wie stark sich die Exemplare im Wind neigen (Bewuchs; 0: gar nicht).
        real(c_float) :: sway = 0.0_c_float
        ! Höhe des Modells (für Größe 1), wenn es sich als Ganzes wiegt (Bäume): Die Neigung wächst dann mit dem
        ! Quadrat der Höhe über dem Fuß. 0 bei Bewuchs: Dort wächst sie geradlinig.
        real(c_float) :: sway_height = 0.0_c_float
        ! Bewuchs: Entfernung, in der die Exemplare ganz verschwunden sind (0: kein Ausblenden), und Anteil
        ! davon, bis zu dem alle stehen. Der Rang jedes Exemplars steht in der letzten Zeile seiner Matrix.
        real(c_float) :: fade_far = 0.0_c_float
        real(c_float) :: fade_full = 0.5_c_float
        ! Bewuchs: Unterschiede zwischen den Exemplaren in Helligkeit und Farbton, Abdunkeln ihres Fußes und bis
        ! in welche Höhe (wie in scatter_layer).
        real(c_float) :: nature(3) = 0.0_c_float
        ! Bewuchs bleibt auf seinem eigenen Weg, auch wenn Wind/Ausblendung gerade null sind.
        logical :: separate_camera = .false.
        ! Maske, deren Schablonenvolumen dieser Auftrag aufbaut (0: keine). Solche Aufträge zeichnen nur im
        ! Durchgang der Maske, nicht mit ihrer Farbe: Farbe und Tiefe schreibt das Volumen nicht.
        integer :: stencil_volume = 0
        ! Maske, gegen die dieser Auftrag gezeichnet wird: nur, wo ihr Zähler null ist (0: keine Bedingung).
        integer :: stencil_mask = 0
        integer :: first_instance = 0
        integer :: instance_count = 0
        ! Ein POV-Modell (Erste-Person-Hände): Der Renderer zeichnet es nach der Szene mit eigener Tiefe und lässt
        ! es aus den gewöhnlichen Durchgängen fort.
        logical :: view_model = .false.
        ! Ein Himmelsmodell (engine_sky_models.f90 setzt es nach dem Zusammenstellen): Der Renderer
        ! zeichnet es vor der Szene mit eigener Blickmatrix und eigener Tiefe und lässt es aus allen übrigen Durchgängen.
        logical :: sky_model = .false.
    end type draw_batch

    ! Entspricht dem Uniform-Block "DecalLook" in shaders/decals.frag (Material einer Gruppe von Decals).
    type, bind(C) :: decal_look_uniforms
        ! Platz des Farbprogramms (0 keins), frei, Randbits der sample-Plätze, Bits: 1 Farbe, 2 Rauheit und Metall,
        ! 4 Normale (Schichten vor dem Licht), 8 nur Eigenleuchten, 16 Normalenkarte, 32 Oberflächenkarte des Satzes.
        integer(c_int32_t) :: program(4) = 0
        real(c_float) :: clocks(16) = 0.0_c_float
        real(c_float) :: params(16) = 0.0_c_float
        real(c_float) :: surface(4) = [1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float]
        real(c_float) :: emission(4) = 0.0_c_float
    end type decal_look_uniforms

    ! Decals eines Bildes mit demselben Bild und derselben Mischart: die Einträge first .. first + count - 1 der
    ! Zahlenreihe decal_data der Szene. material (eine .material bestimmt das Aussehen: look, Karten),
    ! layers (es ändert Rauheit, Metall oder Normale der Fläche darunter vor dem Licht), glow (es leuchtet selbst).
    type :: decal_draw
        type(c_ptr) :: texture = c_null_ptr
        logical :: multiply = .false.
        integer :: first = 0
        integer :: count = 0
        logical :: material = .false., layers = .false., glow = .false.
        type(c_ptr) :: normal_texture = c_null_ptr, surface_texture = c_null_ptr, maps(2) = c_null_ptr
        type(decal_look_uniforms) :: look
    end type decal_draw

    ! Welttext: ein Text eines Bildes, ein Zeichenaufruf über die Zeichen
    ! first .. first + count - 1 (ab 0) der Zahlenreihe world_glyph_data der Szene. kind wählt die Pipeline
    ! (0 fest im Raum mit Tiefenversatz, 1 zur Kamera gedreht, 2 durch Wände ohne Tiefentest); place, right, up
    ! entsprechen dem Uniform-Block "Place" in shaders/world_text.vert, color, shape, fade dem Block "Look" in
    ! shaders/world_text.frag (Farbe mal Helligkeit und Deckkraft; Reichweite und Gewicht in Texeln; Ausblenden in
    ! Metern, nah und fern, fern 0 heißt aus).
    type :: world_text_draw
        type(c_ptr) :: texture = c_null_ptr
        integer :: first = 0
        integer :: count = 0
        integer :: kind = 0
        real(c_float) :: place(4) = 0.0_c_float
        real(c_float) :: right(4) = 0.0_c_float
        real(c_float) :: up(4) = 0.0_c_float
        real(c_float) :: color(4) = 0.0_c_float
        real(c_float) :: shape(4) = 0.0_c_float
        real(c_float) :: fade(4) = 0.0_c_float
    end type world_text_draw

    ! Beleuchtung eines Frames. Farben sind linear und enthalten die Stärke; Werte über 1 sind erlaubt.
    type :: light_setup
        type(sky_supply) :: atmosphere_light
        logical :: atmosphere = .false.
        real(c_float) :: atmosphere_aerosol = 1.0_c_float
        real(c_float) :: atmosphere_sea_level = 0.0_c_float
        real(c_float) :: atmosphere_source(3) = 1.0_c_float
        real(c_float) :: atmosphere_sun_color(3) = 1.0_c_float
        real(c_float) :: sun_direction(3) = [0.4_c_float, 0.8_c_float, 0.5_c_float]   ! Richtung zum Licht
        real(c_float) :: sun_color(3) = 0.75_c_float
        real(c_float) :: ambient(3) = 0.25_c_float
        ! Umgebung je Bereich (engine_area_environment.f90): die Sätze dieses Bildes (area_environment.f90,
        ! AREA_SET_FLOATS je Satz); der Renderer lädt sie hinter die Lichter, mesh.frag liest sie je Entity. Ohne
        ! Bereiche nicht angelegt: Dann bleibt jedes Bild wie ohne.
        real(c_float), allocatable :: area_sets(:, :)
        ! Punktlichter und Strahler stehen als Zahlenreihe in frame_scene%light_data; hier ihre Zahl und das Gitter,
        ! in das sie sortiert sind (Ecke x und z, Zellgröße, Höhenunterkante).
        integer :: point_count = 0
        real(c_float) :: light_cells(4) = 0.0_c_float
        ! Zeit des Bildes in Sekunden für die Lichtwellen (aus light_cells.f90; 0 ohne Uhr).
        real(c_float) :: light_wave_time = 0.0_c_float
        ! Prozeduraler Himmel: Hintergrund statt der einfarbigen Fläche, dazu Umgebungslicht und Spiegelung aus ihm.
        logical :: sky = .false.
        real(c_float) :: sky_zenith(3) = [0.10_c_float, 0.26_c_float, 0.70_c_float]
        real(c_float) :: sky_horizon(3) = [0.55_c_float, 0.70_c_float, 0.88_c_float]
        real(c_float) :: sky_ground(3) = [0.16_c_float, 0.14_c_float, 0.12_c_float]
        real(c_float) :: sky_sun_size = 0.045_c_float                  ! Durchmesser der Sonnenscheibe im Bogenmaß
        ! Wolkenschicht: Bedeckung von 0 (keine) bis 1 (geschlossen), Höhe über dem Boden, Größe der Wolken, Stärke
        ! ihrer Schatten am Boden, Wind (Einheiten pro Sekunde) und was er sie bisher getragen hat (cloud_drift, in
        ! Wolkengrößen; die dritte Zahl lässt die Form wandern).
        real(c_float) :: cloud_cover = 0.0_c_float
        real(c_float) :: cloud_height = 1500.0_c_float
        real(c_float) :: cloud_size = 900.0_c_float
        real(c_float) :: cloud_shadow = 0.6_c_float
        real(c_float) :: cloud_wind(2) = [12.0_c_float, 4.0_c_float]
        real(c_float) :: cloud_drift(3) = 0.0_c_float
        ! Belichtung (Faktor auf alle Helligkeiten) und Tonwertkurve: TONE_NONE schneidet bei 1 ab, TONE_NEUTRAL lässt
        ! Farben bis 0,76 unverändert und rollt Helleres weich aus, TONE_FILMIC ist kontrastreicher wie Film.
        real(c_float) :: exposure = 1.0_c_float
        integer :: tone_mapping = TONE_NEUTRAL
        type(color_settings) :: color
        type(exposure_settings) :: exposure_adaptation
        integer :: tone_look = 0                         ! AgX: 0 Grundfassung, 1 Punchy, 2 Base Contrast
        ! Dunst: In dieser Entfernung ist von einem Gegenstand fast nichts mehr zu sehen (0: kein Dunst). Seine Farbe
        ! ist die des Horizonts, ohne Himmel die des Hintergrunds.
        real(c_float) :: fog_visibility = 0.0_c_float
        ! Linearer Nebel wie in Direct3D: ab fog_start nimmt der Dunst gleichmäßig zu, ab fog_end ist nichts mehr zu
        ! sehen. Gilt, wenn fog_end > fog_start, und hat dann Vorrang vor fog_visibility.
        real(c_float) :: fog_start = 0.0_c_float, fog_end = 0.0_c_float
        ! Eigene Farbe des Dunsts (linear). Solange fog_color_on falsch ist, gilt die gewöhnliche: der Horizont mit
        ! Himmel, sonst die Hintergrundfarbe. Mit Angabe gilt sie auch bei eingeschaltetem Himmel (nicht mit Atmosphäre).
        real(c_float) :: fog_color(3) = 0.0_c_float
        logical :: fog_color_on = .false.
        ! Volumetrischer Nebel: Dichte je Einheit (0: aus), Reichweite, Stärke der Vorwärtsstreuung zur Sonne.
        real(c_float) :: volume_density = 0.0_c_float
        real(c_float) :: volume_reach = 80.0_c_float
        real(c_float) :: volume_forward = 0.6_c_float
        ! Spiegelungen im Bildraum: Stärke (0: aus) und wie weit die Strahlen suchen.
        real(c_float) :: reflection_strength = 0.0_c_float
        real(c_float) :: reflection_reach = 40.0_c_float
        ! Fünf Halbierungen nach dem Treffer (set-reflection-refine); aus: ohne Halbierungen.
        logical :: reflection_refine = .false.
        ! Nässe der Welt von 0 (trocken) bis 1: Was nach oben zeigt, wird glatt und dunkler.
        real(c_float) :: wetness = 0.0_c_float
        ! Diffusmodell des direkten Lichts (diffuse_models.f90): für Teile ohne eigenes und für Decals.
        integer :: diffuse_model = DIFFUSE_DEFAULT
        ! Nachbearbeitung, jede Stufe mit Stärke 0 abgeschaltet: Leuchten heller Stellen (ab der Schwelle, gemessen
        ! nach der Belichtung), Umgebungsverdeckung mit Radius in der Welt, Kantenglättung (edge_filters.f90: aus,
        ! FXAA, SMAA; die Nebenansicht nimmt FXAA, sobald ein Filter gewählt ist).
        real(c_float) :: bloom_strength = 0.6_c_float
        real(c_float) :: bloom_threshold = 1.0_c_float
        ! Linsendreck (lens_dirt.f90): Stärke k von 0 (aus) bis 2; die Maske selbst hält lens_dirt_mask, der Auftrag
        ! trägt nur die Zahl.
        real(c_float) :: lens_dirt = 0.0_c_float
        real(c_float) :: occlusion_strength = 0.8_c_float
        real(c_float) :: occlusion_radius = 0.5_c_float
        integer :: edge_filter = EDGE_DEFAULT
        ! Kontrastadaptives Nachschärfen (CAS) des fertigen Bildes nach der Kantenglättung: 0 (aus, Vorgabe) bis 1.
        real(c_float) :: sharpening = 0.0_c_float
        ! Anpassende Belichtung: Die Helligkeit des Bildes stellt sich wie beim Auge über etwa eine Sekunde ein, mit
        ! einem Faktor zwischen exposure_least und exposure_most; exposure wirkt dann als Korrektur obendrauf. Gilt,
        ! solange exposure_adaptation%enabled falsch ist (sonst dessen EV-Grenzen); gerechnet wird immer mit
        ! adapt_exposure.frag.
        logical :: auto_exposure = .false.
        real(c_float) :: exposure_least = 0.3_c_float
        real(c_float) :: exposure_most = 8.0_c_float
    end type light_setup

    ! Was die Engine dem Renderer für einen Frame übergibt. Die Zeiger zeigen auf Arrays der Engine.
    type :: frame_scene
        logical :: pixel_scroll=.false.
        real(c_float) :: pixel_rest(2)=0
        type(lut_binding) :: looks
        type(draw_batch), pointer :: batches(:) => null()
        ! Modellmatrix jeder Entity; die dritte Dimension ist die Entity-Nummer plus 1. Dahinter können weitere
        ! Matrizen stehen (die Knoten bewegter Modelle).
        real(c_float), pointer :: transforms(:, :, :) => null()
        ! Nummern der Matrizen (ab 0) der sichtbaren Exemplare in der Reihenfolge, auf die sich die Aufträge beziehen.
        integer(c_int32_t), pointer :: order(:) => null()
        type(view_border_settings) :: border
        real(c_float) :: view_blur = 0.0_c_float, afterimage = 0.0_c_float
        integer(int64) :: afterimage_stamp = 0_int64
        ! Ausgabegamma nach Tonwertkurve und sRGB-Kodierung (1: aus, Vorgabe) und ob die Oberfläche mitgeht.
        real(c_float) :: display_gamma = 1.0_c_float
        logical :: display_gamma_ui = .true.
        ! Farbfilter bei Farbsehschwäche (engine_color_vision.f90; 0 aus), Weg, Stärke, Oberfläche.
        integer :: color_vision = 0, color_vision_mode = 0
        real(c_float) :: color_vision_strength = 1.0_c_float
        logical :: color_vision_ui = .true.
        ! Das Bild enthält mindestens einen Auftrag eines POV-Modells (dann entsteht ein eigener Durchgang).
        ! Ohne die Angabe bleibt er falsch und der Renderer fragt die Aufträge gar nicht erst ab.
        logical :: has_view_model = .false.
        ! Mindestens ein Auftrag eines Himmelsmodells (dann zeichnen die Durchgänge 5 und 6 vor der Szene).
        logical :: has_sky_model = .false.
        ! Fester Spielschritt, vom Hauptprogramm gesetzt und für Fotos mitkopiert.
        integer(int64) :: simulation_step = 0_int64
        ! Gezielte Flares (flares.f90): vom Hauptprogramm nach dem Zusammenstellen gefüllt, als Wert (Fotos zeichnen
        ! aus der Kopie); ohne Quellen leer.
        type(flare_frame) :: flares
        type(light_setup) :: lights
        ! Schatten der Sonne in Stufen (die erste ist die kleinste um die Kamera): je Stufe die Matrix aus Projektion
        ! mal Blick der Sonne, die Breite eines Texels in der Welt und die Aufträge für alles, was aus Sicht der
        ! Sonne in ihrem Bereich liegt: shadow_batches(shadow_first(k) + 1:shadow_first(k) + shadow_count(k)); sie
        ! beziehen sich auf dieselbe Liste order. shadow_depth: Tiefe des Bereichs entlang des Lichts.
        logical :: shadows = .false.
        ! Leere Hauptsicht mit Nebenbedarf: Karte frisch erzeugen, Hauptmateriallicht aber wie ohne Nebenblick.
        logical :: shadow_map_only = .false.
        type(draw_batch), pointer :: shadow_batches(:) => null()
        ! Hinter den Stufen der Sonne folgen die Ansichten der Strahler mit Schatten (SPOT_SHADOWS; unbenutzte haben
        ! keine Aufträge).
        integer :: shadow_first(SHADOW_VIEWS) = 0
        integer :: shadow_count(SHADOW_VIEWS) = 0
        real(c_float) :: shadow_matrix(4, 4, SHADOW_VIEWS) = 0.0_c_float
        real(c_float) :: shadow_texel(SHADOW_CASCADES) = 1.0_c_float
        ! Würfelflächen der Punktlichter mit Schatten hinter den Ansichten der Strahler, je Fläche ihre Aufträge
        ! (shadow_batches(point_first(k) + 1:...)), Matrix und linke obere Ecke ihres Felds in Texeln. point_height ist
        ! die Höhe, die die Felder unter den Strahlern brauchen (0: keine; die Karte wächst dann nicht).
        integer :: point_views = 0
        integer :: point_height = 0
        integer :: point_field_size = 512
        integer, allocatable :: point_first(:), point_count(:), point_origin(:, :)
        real(c_float), allocatable :: point_matrix(:, :, :)
        real(c_float) :: shadow_depth = 1.0_c_float
        real(c_float) :: shadow_strength = 1.0_c_float
        real(c_float) :: shadow_softness = 0.0_c_float
        ! Dauer dieses Bildes in Sekunden, für alles, was sich über die Zeit einstellt (anpassende Belichtung).
        real(c_float) :: frame_seconds = 1.0_c_float / 60.0_c_float
        ! UV-Programme: die 16 Materialuhren dieses Bildes (Float32, ohne Kürzen), der Vorrat als Vierer
        ! (uv_program_pool%gpu_words) und dessen Stand; der Renderer lädt ihn nur nach einer Änderung neu und nur,
        ! wenn ein Auftrag ein Programm nennt.
        real(c_float) :: uv_clocks(16) = 0.0_c_float
        integer(c_int32_t), pointer :: uv_program_words(:, :) => null()
        integer :: uv_program_version = 0
        ! Parameter und Zusatzvierer (Wörter 13..40, Float32-Bits) je Exemplar der Schattenaufträge mit Programm der
        ! Maske, eine Spalte je Exemplar (draw_batch%param_first).
        integer(c_int32_t), pointer :: shadow_params(:, :) => null()
        ! Spezialisierung: die Teile geladener Modelle mit Programm als Aufträge ohne Exemplare (nur was die
        ! Pipeline bestimmt) und deren Stand; der Renderer legt ihre Pipelines nach jeder Änderung an, bevor er zeichnet.
        type(draw_batch), pointer :: uv_prepare(:) => null()
        integer :: uv_prepare_version = 0
        ! Vorberechnetes indirektes Licht (light_probes): Textur und Sampler müssen immer gültig sein; probes sagt,
        ! ob sie Messpunkte enthält. Dazu Ort des ersten Messpunkts, Abstand und Zahl je Achse.
        logical :: probes = .false.
        type(c_ptr) :: probe_texture = c_null_ptr
        ! Punktlichter und Strahler samt ihrem Gitter (light_cells.f90); nicht verbunden: keine.
        real(c_float), pointer :: light_data(:) => null()
        ! Partikel als Zahlenreihe (effects.f90) und ihre Zahl.
        real(c_float), pointer :: sprite_data(:) => null()
        integer :: sprite_count = 0
        ! Die Partikel in Gruppen nach Bild: erstes Partikel (ab 0), Zahl und Bild je Gruppe (die erste ohne Bild
        ! bekommt irgendeines; ihr Shader liest es nicht).
        integer, pointer :: sprite_group_first(:) => null(), sprite_group_count(:) => null()
        type(c_ptr), pointer :: sprite_group_image(:) => null()
        integer :: sprite_groups = 0
        ! Welttext: die Zeichen aller Texte als Zahlenreihe (WORLD_GLYPH_FLOATS je Zeichen, world_texts.f90),
        ! ihr Stand (ändert sich mit jedem neuen Satz; der Renderer lädt nur dann hoch) und die Texte dieses Bildes von
        ! hinten nach vorn. Ohne Welttext null: Dann entsteht weder Buffer noch Pipeline.
        real(c_float), pointer :: world_glyph_data(:) => null()
        integer :: world_glyph_count = 0
        integer :: world_glyph_version = 0
        type(world_text_draw), pointer :: world_texts(:) => null()
        ! Bänder: RIBBON_FLOATS je Band (ribbons.f90) von hinten nach vorn (Hauptbild, Rechtecke, Fotos).
        ! Ohne Band null: Dann entsteht weder Buffer noch Pipeline.
        real(c_float), pointer :: ribbon_data(:) => null()
        integer :: ribbon_count = 0
        ! Linien der Debug-Ansichten als Zahlenreihe (debug_lines.f90) und ihre Zahl.
        real(c_float), pointer :: line_data(:) => null()
        integer :: line_count = 0
        ! Wind für alles, was sich im Vertex-Shader nach ihm neigt: Grundströmung x und z, Böen, Weg der Böen;
        ! flutter: Stand des Zitterns einzelner Halme (wie in wind_state).
        real(c_float) :: wind(4) = 0.0_c_float
        real(c_float) :: flutter = 0.0_c_float
        ! Decals als Zahlenreihe (decals.f90) und ihre Gruppen.
        real(c_float), pointer :: decal_data(:) => null()
        type(decal_draw), pointer :: decal_groups(:) => null()
        integer :: decal_count = 0
        type(c_ptr) :: probe_sampler = c_null_ptr
        real(c_float) :: probe_origin(3) = 0.0_c_float
        real(c_float) :: probe_spacing(3) = 1.0_c_float
        integer :: probe_counts(3) = 1
        ! Platz von Fensterindex 1 im Ring des Tiefenfelds je Achse (gesetzt von engine_viewports aus
        ! light_grid%ring_offset, weil engine_scene es nicht kennt).
        integer :: probe_ring(3) = 0
        ! Die Szene hat den Atlas des Tiefenfelds in einer eigenen Textur und zeichnet mit den Fassungen
        ! *_field von mesh.frag; probe_field_texture ist dort gebunden (nur zum Lesen, ohne Sampler).
        logical :: probe_field = .false.
        type(c_ptr) :: probe_field_texture = c_null_ptr
        ! Schablonenmasken: ob dieses Bild überhaupt eine Maske braucht (dann muss die Tiefe eine Schablone
        ! haben), und je Maske, ob sie in diesem Bild aufgebaut und ob sie vorher gelöscht wird. Die Maske wird in der
        ! Reihenfolge ihrer Nummern aufgebaut; jeder Beitrag sieht den Stand nach dem Aufbau seiner Maske.
        logical :: stencil_active = .false.
        logical :: stencil_mask_used(MAX_STENCIL_MASKS) = .false.
        logical :: stencil_mask_clear(MAX_STENCIL_MASKS) = .true.
    end type frame_scene

    ! Entspricht dem Uniform-Block "Decal" in shaders/decals.frag.
    type, bind(C) :: decal_uniforms
        real(c_float) :: lens(4)       ! nah, fern, Breite und Höhe des Bildes in Bildpunkten
    end type decal_uniforms

    ! Entspricht dem Uniform-Block "View" in shaders/sprites.vert.
    type, bind(C) :: sprite_uniforms
        real(c_float) :: view_projection(4, 4)
        real(c_float) :: right(4)
        real(c_float) :: up(4)
        real(c_float) :: eye(4)
    end type sprite_uniforms

    ! Entspricht dem Uniform-Block "Reflect" in shaders/reflect.frag.
    type, bind(C) :: reflect_uniforms
        real(c_float) :: view_projection(4, 4)
        real(c_float) :: lens(4)
    end type reflect_uniforms

    ! Entspricht dem Uniform-Block "Reflect" in shaders/reflect.frag mit PROBES (Reflexionsproben).
    type, bind(C) :: probe_uniforms
        type(reflect_uniforms) :: base
        real(c_float) :: info(4)
        real(c_float) :: rows(4, PROBE_ROWS, MAX_REFLECTION_PROBES)
    end type probe_uniforms

    ! Entspricht dem Uniform-Block "Volume" in shaders/volume.frag.
    type, bind(C) :: volume_uniforms
        real(c_float) :: lens(4)
        real(c_float) :: settings(4)
    end type volume_uniforms

    ! Entspricht dem Uniform-Block "Lighting" in shaders/mesh.frag (std140).
    type, bind(C) :: lighting_uniforms
        real(c_float) :: camera_position(4)
        real(c_float) :: sun_direction(4)
        real(c_float) :: sun_color(4)
        real(c_float) :: ambient(4)
        real(c_float) :: light_cells(4)
        integer(c_int) :: counts(4)                            ! Punktlichter, Diffusmodell, Datensatzanfang, 16*Modus+Weitzahl (+64 Lichtebenen)
        real(c_float) :: shadow_matrix(4, 4, SHADOW_CASCADES)  ! je Stufe: Welt nach Schattenkarte
        ! je Stufe: Ecke ihres Felds in der Karte (x, y), Breite eines Texels in der Welt, Tiefenvorhalt
        real(c_float) :: shadow_cascade(4, SHADOW_CASCADES)
        real(c_float) :: shadow_settings(4)                    ! an (1) oder aus (0), Stärke
        real(c_float) :: shadow_atlas(4)
        real(c_float) :: spot_matrix(4, 4, SPOT_SHADOWS)
        real(c_float) :: sky_zenith(4)                         ! Farbe; vierte Zahl: Himmel an (1) oder aus (0)
        real(c_float) :: sky_horizon(4)                        ! Farbe; vierte Zahl: Kosinus des halben Sonnendurchmessers
        real(c_float) :: sky_ground(4)                         ! Farbe; vierte Zahl nur Raster (vec3)
        real(c_float) :: view_right(4), view_up(4), view_forward(4)   ! Blick der Kamera für den Hintergrund
        real(c_float) :: fog(4)                                ! Farbe ohne Himmel; vierte Zahl: Dichte
        real(c_float) :: probe_origin(4)                       ! erster Messpunkt; vierte Zahl: Messpunkte an (1) oder aus
        real(c_float) :: probe_spacing(4)                      ! Abstand je Achse; vierte Zahl: Anheben entlang der Normale
        real(c_float) :: probe_counts(4)                       ! Zahl je Achse; vierte Zahl: 1, wenn der Atlas des Tiefenfelds in der Textur liegt
        integer(c_int) :: probe_ring(4)                        ! Platz von Fensterindex 1 im Ring je Achse; vierte Zahl frei
        real(c_float) :: clouds(4)                             ! Bedeckung, Höhe, Größe, Schatten am Boden
        real(c_float) :: cloud_drift(4)                        ! Weg des Winds, Wandel; vierte nur Raster (vec3)
        ! linearer Nebel: Anfang, Ende (aus, wenn Ende <= Anfang); dritte Zahl: Gewicht der Kompression heller Werte vor
        ! dem Auflösen der Mehrfachabtastung (msaa_compress.glsl; 0 aus)
        real(c_float) :: fog_range(4)
        ! X ist die Zeit des Bildes in Sekunden für die Lichtwellen (lamps.glsl); y > 0 heißt, der Dunst hat
        ! eine eigene Farbe (fog); z unterdrückt Bereichsnebel in Orthografie; w bleibt 0.
        real(c_float) :: light_wave(4)
    end type lighting_uniforms

    ! Wie weit vor einer Fläche ihr vorberechnetes Licht gelesen wird, in Abständen der Messpunkte.
    real(c_float), parameter :: PROBE_LIFT = 0.35_c_float

    ! Vorhalt beim Vergleich mit der Schattenkarte, in Texelbreiten der jeweiligen Stufe.
    real(c_float), parameter :: SHADOW_BIAS_TEXELS = 1.5_c_float

    ! Entspricht dem Uniform-Block "Light" in shaders/shadow.vert (std140).
    type, bind(C) :: shadow_uniforms
        real(c_float) :: light_view_projection(4, 4)
    end type shadow_uniforms

    ! Entspricht dem Uniform-Block "Material" in shaders/mesh.frag (std140).
    type, bind(C) :: material_uniforms
        real(c_float) :: surface(4)
        real(c_float) :: emissive(4)   ! Eigenleuchten; vierte Zahl: wirksames Diffusmodell
        real(c_float) :: scatter(4)
        real(c_float) :: coat(4)
        real(c_float) :: sheen(4)
        ! Faktor der Lichtkarte, 1 bei der Mischart „addieren“ (sonst 0), Verschiebung der Texturkoordinaten (u, v)
        real(c_float) :: lightmap(4)
        ! Stärke der Umgebungskarte (0: keine), 1 bei der Mischart „mal 2“ (sonst 0: kommt dazu); zwei frei
        real(c_float) :: environment(4)
        ! Glanz des Nichtmetalls senkrecht betrachtet (rot, grün, blau: 0,04 mal Farbe, höchstens 1, mal Faktor) und
        ! der Faktor selbst, der den Glanz bei streifendem Blick begrenzt
        real(c_float) :: specular(4)
        ! X Spiegelstärke im Bildraum (0 bis 1; -1: aus f0 ableiten); yzw frei. Steht in jeder Variante.
        real(c_float) :: mirror(4)
        ! Nur die Karten- und die Parallaxvariante bekommen diesen hinteren Vierer.
        real(c_float) :: specular_maps(4)
        ! Nur die Parallaxvariante: Hub, Bezugshöhe, Schritte; Abblendung; Lage der Höhenkarte.
        real(c_float) :: parallax(PARALLAX_VALUES)
    end type material_uniforms

    ! UvDraw in mesh.frag und mesh.vert (Variante UV_PROGRAMS): 304 Bytes je Auftrag (darin die drei zusätzlichen
    ! Materialvierer dyn 0..2, Projektion mal Blick, die Größen der Projektion und die Größe des Bildes für screen-uv),
    ! beiden Stufen gleich; vertices, color und params stehen hinter den ersten 64 Bytes.
    type, bind(C) :: uv_draw_uniforms
        integer(c_int32_t) :: maps(4)
        real(c_float) :: clocks(12)
        integer(c_int32_t) :: vertices(4)
        integer(c_int32_t) :: color(4)
        real(c_float) :: params(16)
        ! Die zusätzlichen Materialvierer dyn 0..2 dieses Teils, je Entity gesetzt; ohne Angabe null.
        real(c_float) :: dynamic(12)
        ! Projektion mal Blick dieser Kamera und die Größen der Projektion (near, far, aspect, 0) für clip und
        ! projection (auf jedem Teil mit Programm) und scene-distance.
        real(c_float) :: view_projection(4, 4)
        real(c_float) :: projection(4)
        ! Breite und Höhe des Bildes in Bildpunkten für screen-uv (gl_FragCoord durch diese Größe), dann zwei frei.
        real(c_float) :: screen(4)
    end type uv_draw_uniforms

    ! Spezialisierte Pipelines der UV-Programme (renderer_uv_special.f90): höchstens so viele; darüber rechnen weitere
    ! Programmkombinationen mit dem Interpreter, mit einer Meldung.
    integer, parameter, public :: MAX_UV_SPECIAL_PIPELINES = 64
    ! Eine spezialisierte Pipeline: Variante (Platz in material_pipelines ohne die UV-Achse) und die Werte ihrer
    ! Spezialisierungskonstanten. Die Werte nennen keinen Platz im Vorrat: Teile gleicher Struktur (andere
    ! Zahlen, andere Plätze) teilen eine Pipeline, die Grenze zählt Strukturen.
    type :: uv_special_pipeline
        integer :: variant(5) = 0
        integer(c_int32_t) :: values(0:UV_SPECIAL_VALUES - 1) = 0
        ! Die Werte des Eckpunkt-Shaders (Strom der Eckpunktprogramme); der Puffer fasst beide Ströme: die ersten
        ! 128 Werte und wide = .false. sind der schmale Strom, 384 Werte und wide = .true. der breite.
        integer(c_int32_t) :: vertex_values(0:UV_VERTEX_WIDE_CONSTANTS - 1) = 0
        logical :: wide = .false.
        type(c_ptr) :: pipeline = c_null_ptr
        ! Familie der Fragmentshader (UV_FAMILY_* aus specialize_uv_programs), Teil des Vergleichs; die
        ! Mehrfachabtastung legt mit ihr neu an.
        integer :: family = 0
        ! Die Pipeline hat den Tiefensampler (Teil mit :scene-depth und vorliegender Tiefenkopie).
        logical :: scene_depth = .false.
        ! Fassung für den Durchgang mit mehreren Abtastungen, angelegt beim ersten deckenden Auftrag damit.
        type(c_ptr) :: msaa_pipeline = c_null_ptr
        logical :: msaa_tried = .false.
        ! Dieselbe Fassung für Bühnen mit 4 Abtastungen, solange das Hauptbild eine andere Zahl hat
        ! (swap_stage_msaa tauscht sie für die Dauer einer Bühne mit msaa_pipeline).
        type(c_ptr) :: stage_pipeline = c_null_ptr
        logical :: stage_tried = .false.
    end type uv_special_pipeline
    ! Wörter eines Teils, die die Pipeline bestimmen (UV_PART_PIPELINE in uv_program_rules.f90; die Parameter dahinter
    ! reisen im Auftrag).
    integer, parameter :: PIPELINE_WORDS = 12
    ! Was ein Teil (Plätze, Uhren, Farbprogramm, Variante) beim jetzigen Stand des Vorrats zeichnet: Nummer in
    ! uv_specials, 0 der Interpreter.
    type :: uv_special_choice
        integer(c_int32_t) :: maps(PIPELINE_WORDS) = 0
        integer :: variant(5) = 0
        integer :: special = 0
        ! Ob die Wahl die Variante mit dem Tiefensampler nennt; ohne Tiefenkopie gibt es sie nicht.
        logical :: scene_depth = .false.
    end type uv_special_choice

    ! Entspricht dem Uniform-Block "Draw" in shaders/mesh.vert (std140).
    type, bind(C) :: draw_uniforms
        real(c_float) :: view_projection(4, 4)
        real(c_float) :: base_color(4)
        real(c_float) :: wind(4)       ! Grundströmung x und z, Böen, Weg der Böen (wie wind_state)
        ! Neigung der Exemplare dieses Auftrags im Wind, Stand des Zitterns, Entfernung, in der Bewuchs ganz
        ! verschwunden ist (0: kein Ausblenden), und Kehrwert der Strecke, über die er ausdünnt
        real(c_float) :: sway(4)
        real(c_float) :: eye(4)        ! Ort der Kamera
        real(c_float) :: nature(4)     ! Bewuchs: Unterschiede der Exemplare, Abdunkeln des Fußes, Höhe dafür
    end type draw_uniforms

    ! Ein Ansichtsbesitzer hält nur Ziele und Uploadbuffer, niemals Pipelines oder Schattenkarten.
    type :: view_resources
        type(c_ptr) :: scene_texture = c_null_ptr
        type(c_ptr) :: depth_texture = c_null_ptr
        type(c_ptr) :: volume_texture = c_null_ptr
        type(c_ptr) :: surface_texture = c_null_ptr
        type(c_ptr) :: transform_buffer = c_null_ptr
        type(c_ptr) :: transform_transfer = c_null_ptr
        type(c_ptr) :: instance_buffer = c_null_ptr
        type(c_ptr) :: instance_transfer = c_null_ptr
        type(c_ptr) :: light_buffer = c_null_ptr
        type(c_ptr) :: light_transfer = c_null_ptr
        integer :: light_capacity = LIGHT_GPU_WORDS
        type(c_ptr) :: sprite_buffer = c_null_ptr
        type(c_ptr) :: sprite_transfer = c_null_ptr
        type(c_ptr) :: decal_buffer = c_null_ptr
        type(c_ptr) :: decal_transfer = c_null_ptr
        integer :: capacity = 0
        integer :: instance_capacity = 0
        integer :: depth_width = 0
        integer :: depth_height = 0
        type(c_ptr) :: finished = c_null_ptr, image = c_null_ptr
        logical :: valid = .false.
        ! Satz einer Bühnenansicht (schlank; Bild vormultipliziert mit Deckung im Alpha).
        logical :: stage = .false.
        ! Mehrfachabtastung einer Bühne (samples > 1): Ziele wie im Hauptbild (renderer_msaa.f90) in der Größe der
        ! Ansicht; die Farbe löst linear nach scene_texture auf (ohne Kompression, die Deckung teilt erst der Abschluss).
        integer :: samples = 1
        type(c_ptr) :: msaa_color = c_null_ptr, msaa_surface = c_null_ptr, msaa_depth_bits = c_null_ptr
        type(c_ptr) :: msaa_depth = c_null_ptr, settled_surface = c_null_ptr, settled_depth = c_null_ptr
    end type view_resources

    ! Pipelines mit mehreren Abtastungen für Bühnen, wenn das Hauptbild eine andere Zahl hat; dieselben Felder wie
    ! im Renderer (msaa_basic usw.), getauscht für die Dauer einer Bühne (swap_stage_msaa). Mit derselben Zahl teilen
    ! Bühne und Hauptbild die des Renderers.
    type :: stage_msaa_pipelines
        integer :: samples = 4
        type(c_ptr) :: basic(3) = c_null_ptr
        logical :: basic_tried(3) = .false.
        type(c_ptr) :: air(3) = c_null_ptr
        logical :: air_tried(3) = .false.
        type(c_ptr) :: materials(11, 2, 3, 2, 2, UV_AXIS) = c_null_ptr
        logical :: material_tried(11, 2, 3, 2, 2, UV_AXIS) = .false.
        ! Gerät geprüft (multisampling_refusal) und ob es 4 Abtastungen für Bühnen kann; scheitert die Anlage, bleibt
        ! es bis destroy bei einer (eine Zeile).
        logical :: checked = .false., able = .false.
    end type stage_msaa_pipelines

    ! Ziele eines weiteren Ansichtsrechtecks (Plätze 2 bis 4) in seiner Größe: dieselben Felder, die
    ! ensure_viewport_texture, ensure_depth_texture, ensure_msaa_targets, ensure_scene_depth_copy (Kopie 1) und die
    ! Nachbearbeitung für Platz 1 im Renderer halten. Vor dem Zeichnen eines Zusatzplatzes tauscht swap_targets sie
    ! mit denen des Renderers, danach zurück; neu angelegt wird nur bei geänderter Größe. Platz 1 hat keinen Satz.
    type :: viewport_targets
        type(c_ptr) :: viewport_texture = c_null_ptr
        integer :: viewport_texture_width = 0, viewport_texture_height = 0
        type(c_ptr) :: depth_texture = c_null_ptr, scene_texture = c_null_ptr, volume_texture = c_null_ptr
        type(c_ptr) :: reflect_texture = c_null_ptr, surface_texture = c_null_ptr
        integer :: depth_width = 0, depth_height = 0, target_width = 0, target_height = 0
        type(c_ptr) :: msaa_color = c_null_ptr, msaa_surface = c_null_ptr, msaa_depth_bits = c_null_ptr
        type(c_ptr) :: msaa_depth = c_null_ptr, settled_surface = c_null_ptr, settled_depth = c_null_ptr
        type(c_ptr) :: msaa_packed = c_null_ptr
        ! Abtastungen, für die msaa_color usw. angelegt sind (1: keine).
        integer :: msaa_made = 1
        type(c_ptr) :: depth_copy = c_null_ptr, depth_source = c_null_ptr
        integer :: depth_size(2) = 0
        ! Abtastungen und Tiefenformat beim Anlegen: Weichen sie ab, legt der nächste Gebrauch alles neu an.
        integer :: samples = 0
        integer(c_int) :: depth_format = 0
        type(post_targets) :: post
    end type viewport_targets

    ! Vollständig vom Aufrufer zusammengestellt; die Zeiger der Szene bleiben bis zum Ende des Aufrufs gültig.
    type, public :: secondary_request
        type(frame_scene) :: scene
        type(camera_view) :: camera
        real(c_float) :: clear_color(3) = 0.0_c_float
        integer :: width = 320, height = 180
        ! Bühnenansicht: durchsichtiger Grund (Alpha 0), kein Himmel im Hintergrund, Abschluss mit Deckung im Alpha
        ! (vormultipliziert), schlanker Satz ohne Volumentextur, Partikel- und Decalbuffer.
        logical :: stage = .false.
        ! Abtastungen einer Bühne (1 oder 4; an einer Weltansicht ohne Wirkung).
        integer :: samples = 1
    end type secondary_request

    ! Aufträge der Ansichten eines Bildes, je Platz 1 bis MAX_VIEWS einer (die Stelle im Feld ist der Platz); ein
    ! nicht zugeordneter Zeiger heißt: Dieser Platz zeichnet in diesem Bild nicht. Geliehen bis zum Ende des Aufrufs.
    type, public :: secondary_ref
        type(secondary_request), pointer :: request => null()
    end type secondary_ref

    type :: scene_renderer
        private
        type(frame_scene) :: viewport_scenes(3)
        type(camera_view) :: viewport_cameras(3)
        real(c_float) :: viewport_rects(4, 3) = 0.0_c_float
        logical :: viewport_enabled(3) = .false.
        type(viewport_targets) :: viewport_sets(3)
        ! Eigene kleine Ziele für ein Bild der Szene allein (screenshot_scene). Es tauscht sie wie ein
        ! Zusatzplatz vor dem Zeichnen ein und danach zurück; die Ziele der Hauptansicht bleiben in ihrer Größe.
        type(viewport_targets) :: photo_set
        ! Je Ansicht (Platz 1 bis MAX_VIEWS) ein eigener Satz, angelegt beim ersten Auftrag dieses Platzes.
        type(view_resources) :: secondaries(MAX_VIEWS)
        ! Reflexionsproben (engine_reflection_probes): das Cube-Array und die Tabelle, geliehen bis zum nächsten
        ! set_reflection_probes. Ohne Proben NULL, dann bleibt der Reflexionsweg ohne Proben.
        type(c_ptr) :: probe_array = c_null_ptr
        real(c_float) :: probe_info(4) = 0.0_c_float
        real(c_float), pointer :: probe_rows(:, :, :) => null()
        ! Fassungen von reflect.frag (Bit 1 Halbierungen, Bit 2 Proben), erst beim ersten Gebrauch.
        type(c_ptr) :: reflect_variants(3) = c_null_ptr
        ! Dazulegen mit Proben (reflect_apply_probes.frag), erst beim ersten Gebrauch.
        type(c_ptr) :: probe_apply_pipeline = c_null_ptr
        logical :: reflect_variant_tried(3) = .false.
        ! Dauer des Schattendurchgangs im zuletzt gezeichneten Bild in Sekunden (Abgabe der Aufrufe, nicht die
        ! Arbeit der Grafikkarte); 0, wenn keiner lief.
        real(c_double), public :: shadow_seconds = 0.0_c_double
        ! Warten auf ein Bild der Swapchain im letzten draw (Spalte gpu_wait_ms von --frame-log): Wartet die CPU
        ! hier lange, begrenzt die Karte das Bild.
        real(c_double), public :: gpu_wait_seconds = 0.0_c_double
        type(c_ptr) :: device = c_null_ptr
        type(atmosphere_state) :: air
        ! Erst bei einem Auftrag mit Tangenten/Glanzkarten; Mischart, Atmosphäre, Tangenten, Glanzkarten, Emission.
        ! Dritter Index: 1 ohne Tangenten, 2 mit, 3 mit interpoliertem w; sechster: 1 ohne eigene UV, 2 eigene UV je
        ! Karte, 3 UV-Programme (schließt 2 ein), 4 Parallax (nur deckend und starr).
        ! Sechste Achse: ohne, eigene UV je Karte, UV-Programme (Interpreter Stufe 0), Parallax, UV-Programme mit der
        ! Stufe 1 des Interpreters (Farbprogramm oder Schritte, Teil-Wort 9 Bit 21).
        ! Letzte Achse: 1 ohne eigene UV-Lage, 2 mit, 3/5 UV-Programme (Stufe des Interpreters 0/1), 4 Parallax,
        ! 6/7 dieselben Programmfälle mit Szenentiefe, 8/9 Stufe 2 ohne und mit Szenentiefe.
        type(c_ptr) :: material_pipelines(MATERIAL_SLOTS, 2, 3, 2, 2, UV_AXIS) = c_null_ptr
        logical :: material_pipeline_tried(MATERIAL_SLOTS, 2, 3, 2, 2, UV_AXIS) = .false.
        ! Samplervorrat des Abhängigkeitsplatzes (dependent_sampler): Rand je Achse (wiederholen, Kante, spiegeln, transparent schwarz),
        ! Filter (linear, nächster), Mips (an, aus); angelegt beim ersten Bedarf.
        ! Letzte Achse: Filter ohne Anisotropie, Anisotropie 2/4/8/16. Für spätere Programmkarten derselbe Vorrat.
        type(c_ptr) :: dependent_samplers(4, 4, 2, 2, 2, 5) = c_null_ptr
        logical :: anisotropy_reported(4) = .false.
        ! UV-Programme: der Speicher-Buffer des Vorrats und der Stand, aus dem er stammt.
        type(c_ptr) :: uv_program_buffer = c_null_ptr
        integer :: uv_program_version = -1
        ! Spezialisierung: die angelegten Pipelines, die Wahl je Teil beim Vorrat uv_choice_version, der Stand der
        ! vorbereiteten Teile (scene%uv_prepare) samt Luftbild, die Grenze und ob ihr Erreichen schon gemeldet ist.
        type(uv_special_pipeline), allocatable :: uv_specials(:)
        integer :: uv_special_count = 0
        integer :: uv_special_limit = MAX_UV_SPECIAL_PIPELINES
        ! Davon Schattenpipelines der Maske; sie zählen gegen eine eigene Grenze gleicher Höhe, damit der Schatten (er
        ! zeichnet vor dem Bild) dem Bild keinen Platz nimmt.
        integer :: uv_shadow_special_count = 0
        logical :: uv_shadow_full_said = .false.
        type(uv_special_choice), allocatable :: uv_choices(:)
        integer :: uv_choice_count = 0, uv_choice_version = -1
        integer :: uv_prepared_version = -1
        logical :: uv_prepared_air = .false.
        logical :: uv_special_full_said = .false., uv_special_long_said = .false.
        ! Meldung, dass ein Teil mit Lichtprogramm ohne spezialisierte Pipeline mit dem Licht der Engine zeichnet.
        logical :: uv_special_light_said = .false.
        ! Meldung, dass ein Teil mit Rampe (Stufe 2) ohne spezialisierte Pipeline im Interpreter rechnet.
        logical :: uv_special_procedural_said = .false.
        type(c_ptr) :: pipeline = c_null_ptr
        type(c_ptr) :: blend_pipeline = c_null_ptr
        ! Dieselben drei Pipelines noch einmal für Modelle mit Haut über Knochen.
        type(c_ptr) :: skinned_pipeline = c_null_ptr
        type(c_ptr) :: skinned_blend_pipeline = c_null_ptr
        type(c_ptr) :: skinned_shadow_pipeline = c_null_ptr
        ! Mischart „addieren“, ohne und mit Haut: wie die für Durchsichtiges, aber das Ergebnis kommt zum Bild dazu.
        type(c_ptr) :: add_pipeline = c_null_ptr
        type(c_ptr) :: skinned_multiply_pipeline = c_null_ptr
        type(c_ptr) :: skinned_add_pipeline = c_null_ptr
        type(c_ptr) :: sky_pipeline = c_null_ptr
        ! Zwischenbild der Szene mit großem Wertebereich und die Kette, die es fertig ins Ziel bringt.
        type(c_ptr) :: scene_texture = c_null_ptr
        type(post_chain) :: effects
        type(line_layer) :: lines
        type(c_ptr) :: sampler = c_null_ptr
        ! Schatten: Tiefentextur aus Sicht der Sonne, Sampler mit Tiefenvergleich, Pipeline nur für die Tiefe.
        type(c_ptr) :: shadow_map = c_null_ptr
        type(c_ptr) :: shadow_sampler = c_null_ptr
        type(c_ptr) :: shadow_pipeline = c_null_ptr
        ! Für ausgestanzte Materialien: Der Schatten folgt der Deckkraft des Bilds.
        type(c_ptr) :: cutout_shadow_pipeline = c_null_ptr
        ! Dasselbe für Modelle mit eigener UV-Lage und Transformation; der Schatten liest die Farbkarte an
        ! derselben transformierten Koordinate wie der Bilddurchgang.
        type(c_ptr) :: cutout_uv_shadow_pipeline = c_null_ptr
        ! Programm der Maske im Schatten, starr (1) und mit Haut (2); beim ersten Auftrag mit Maske angelegt
        ! (tried: auch ein Fehlschlag wird nur einmal versucht).
        type(c_ptr) :: mask_shadow_pipelines(2) = c_null_ptr
        logical :: mask_shadow_tried = .false.
        ! Speicher der Parameter je Exemplar (frame_scene%shadow_params) und sein Übertrag; Größe in Spalten zu 28
        ! Wörtern.
        type(c_ptr) :: shadow_param_buffer = c_null_ptr, shadow_param_transfer = c_null_ptr
        integer :: shadow_param_capacity = 0
        type(c_ptr) :: depth_texture = c_null_ptr
        ! Nur für das Orakel der Verdeckungsprüfung (fetch_depth), erst bei dessen erstem Aufruf angelegt.
        type(c_ptr) :: depth_far_pipeline = c_null_ptr
        ! Volumetrischer Nebel: bei halber Auflösung gerechnet (volume.frag), dann über die Szene gelegt.
        type(c_ptr) :: volume_texture = c_null_ptr
        type(c_ptr) :: volume_pipeline = c_null_ptr
        type(c_ptr) :: volume_apply_pipeline = c_null_ptr
        ! Bildraumverdeckung in die Szene vor den POV-Modellen (cortao_apply.frag, bake_occlusion in draw_scene).
        type(c_ptr) :: occlusion_apply_pipeline = c_null_ptr
        type(c_ptr) :: exact_sampler = c_null_ptr
        ! Spiegelungen im Bildraum: Normale und Glätte jeder Fläche (zweites Farbziel der Szene), das Bild der
        ! Spiegelungen bei halber Auflösung und die beiden Durchgänge dafür.
        type(c_ptr) :: surface_texture = c_null_ptr
        type(c_ptr) :: reflect_texture = c_null_ptr
        type(c_ptr) :: reflect_pipeline = c_null_ptr
        type(c_ptr) :: reflect_apply_pipeline = c_null_ptr
        ! Modellmatrizen aller Entities (Speicher-Buffer) und die Entity-Nummern der Exemplare (Instanz-Attribut),
        ! jeweils mit einem Transfer-Buffer zum Hochladen pro Frame.
        type(c_ptr) :: transform_buffer = c_null_ptr
        ! Nur bei einem Fenster ohne lineare Swapchain (present_format ist dann kein sRGB-Format): Das Bild entsteht
        ! in present_texture und kommt mit einem eigenen Durchgang, der die Farben umrechnet, ins Fenster.
        integer(c_int) :: present_format = 0
        type(c_ptr) :: present_pipeline = c_null_ptr
        type(c_ptr) :: present_texture = c_null_ptr
        integer :: present_width = 0, present_height = 0
        ! Ersatz für Modelle ohne Eckpunktfarben und Verformungen: Der Vertex-Shader braucht immer einen Buffer.
        type(c_ptr) :: no_extras = c_null_ptr
        ! Würfel (1 × 1 je Fläche) für Aufträge mit Programm ohne eigenen Würfel: Der Platz samplerCube braucht
        ! eine Würfeltextur; kein Programm liest sie.
        type(c_ptr) :: no_cube = c_null_ptr
        ! Schichtbild (eine Schicht 1 × 1) für Aufträge ohne Programmkarte 1 oder 2: Die Plätze sind
        ! sampler2DArray; kein Programm liest es.
        type(c_ptr) :: no_layers = c_null_ptr
        ! Lichter und ihr Gitter für den Fragment-Shader (light_cells.f90).
        type(c_ptr) :: light_buffer = c_null_ptr
        type(c_ptr) :: light_transfer = c_null_ptr
        integer :: light_capacity = LIGHT_GPU_WORDS
        ! Partikel: ihre Daten für den Vertex-Shader und die Pipeline, die sie als Scheibchen zeichnet.
        type(c_ptr) :: sprite_buffer = c_null_ptr
        type(c_ptr) :: sprite_transfer = c_null_ptr
        type(c_ptr) :: sprite_pipeline = c_null_ptr
        ! Welttext: Zeichen als Speicher-Buffer für den Vertex-Shader, Transfer-Buffer, der Stand der
        ! hochgeladenen Zeichen und je Art (fest, zur Kamera, durch Wände) und ohne/mit Atmosphäre eine Pipeline; alles
        ! erst beim ersten Text angelegt.
        type(c_ptr) :: world_glyph_buffer = c_null_ptr
        type(c_ptr) :: world_glyph_transfer = c_null_ptr
        integer :: world_glyph_version = -1
        type(c_ptr) :: world_text_pipelines(0:2, 2) = c_null_ptr
        logical :: world_text_tried(0:2, 2) = .false.
        ! Bänder: Speicher-Buffer, Transfer und Pipeline, erst mit dem ersten Band angelegt.
        type(c_ptr) :: ribbon_buffer = c_null_ptr
        type(c_ptr) :: ribbon_transfer = c_null_ptr
        type(c_ptr) :: ribbon_pipeline = c_null_ptr
        logical :: ribbon_tried = .false.
        ! Decals: ihre Daten für beide Shader und je Mischart eine Pipeline.
        type(c_ptr) :: decal_buffer = c_null_ptr
        type(c_ptr) :: decal_transfer = c_null_ptr
        type(c_ptr) :: decal_pipeline = c_null_ptr
        type(c_ptr) :: decal_multiply_pipeline = c_null_ptr
        ! Pipelines der Decals mit Material (Mischart übermalen/abdunkeln,
        ! ohne/mit Atmosphäre), der Schichten vor dem Licht und der Tiefe vorweg (wie der Schatten: ohne, mit Haut,
        ! ausgestanzt, ausgestanzt mit eigener UV), erst beim ersten solchen Decal angelegt. Ziele je Art von Ziel wie
        ! scene_depth_copy (1 Haupt- und Fotobild, 2 Ansichten): Tiefe vorweg und drei Schichten (Farbe, Normale,
        ! Rauheit und Metall) in der Größe der Tiefentextur. no_decal_layers: die leere Schicht, die mesh.frag ohne solche
        ! Decals gebunden bekommt (es liest sie dann nicht).
        type(c_ptr) :: decal_material_pipelines(2, 2) = c_null_ptr
        logical :: decal_material_tried(2, 2) = .false.
        type(c_ptr) :: decal_layers_pipeline = c_null_ptr
        type(c_ptr) :: decal_depth_pipelines(4) = c_null_ptr
        logical :: decal_layers_tried = .false.
        type(c_ptr) :: decal_depth(2) = c_null_ptr, decal_layers(2) = c_null_ptr
        integer :: decal_targets(3, 2) = 0
        type(c_ptr) :: no_decal_layers = c_null_ptr
        type(c_ptr) :: no_probe_field = c_null_ptr
        type(c_ptr) :: transform_transfer = c_null_ptr
        type(c_ptr) :: instance_buffer = c_null_ptr
        type(c_ptr) :: instance_transfer = c_null_ptr
        integer :: capacity = 0
        integer :: instance_capacity = 0
        integer(c_int) :: color_format = 0
        integer(c_int) :: depth_format = 0
        ! Größe der Zwischenbilder der Szene (Farbe, Tiefe, zweites Farbziel und alles daraus) und die des Ziels,
        ! für das sie angelegt sind. Gleich, solange die Szene in der Auflösung des Ziels gerechnet wird.
        integer :: depth_width = 0
        integer :: depth_height = 0
        integer :: target_width = 0
        integer :: target_height = 0
        ! Die Tiefenkopie vor dem Durchscheinenden, eine je Art von Ziel: 1 für das Haupt- und Fotobild (ohne
        ! eigene Ressourcen), 2 für Ansichten mit eigenen Zielen (Nebenansicht). Schlüssel ist die Größe der Tiefentextur
        ! (ihr Format wechselt nur mit destroy/init, das die Kopie freigibt); ohne Teile mit :scene-depth entsteht keine Kopie, und kein Bild kostet etwas.
        ! Eigene Tiefe der POV-Modelle (nach der Szene, damit sie nie hinter einer Wand verschwinden). Sie entsteht
        ! beim ersten POV-Modell in der Größe der Tiefentextur; die Szenentiefe bleibt unberührt (Verdeckung,
        ! Spiegelungen und Decals sehen nur die Welt).
        type(c_ptr) :: view_depth = c_null_ptr
        integer :: view_depth_width = 0
        integer :: view_depth_height = 0
        type(c_ptr) :: scene_depth_copy(2) = c_null_ptr
        type(c_ptr) :: scene_depth_source(2) = c_null_ptr
        integer :: scene_depth_size(2, 2) = 0
        ! Auflösung der Szene (set_scene_resolution): Anteil an der Größe des Ziels (1: wie das Ziel) oder, wenn
        ! scene_lines > 0, eine feste Höhe in Bildpunkten, bezogen auf die Höhe des Fensters. window_height ist die
        ! Höhe des zuletzt ins Fenster gezeichneten Bilds: Ein Bildschirmfoto anderer Größe rechnet seine Szene im
        ! selben Verhältnis wie das Fenster.
        real(c_float) :: scene_share = 1.0_c_float
        integer :: scene_lines = 0
        integer :: scene_pixels(3) = 0
        real(c_float) :: scene_border(3) = 0
        integer :: window_height = 0
        ! Ansicht der Szene in einem Rechteck des Fensters (Elementart viewport). Das Rechteck steht in Einheiten
        ! der Zeichenfläche (720 hoch, y nach unten); beim Zeichnen wird es in Bildpunkte des Ziels umgerechnet. Ist es
        ! nicht aktiv, läuft der ganze Zeichenweg Aufruf für Aufruf wie ohne diese Felder. Die Zwischenbilder der Szene
        ! entstehen in der Größe des Rechtecks, die Kamera mit seinem Seitenverhältnis; das fertige Bild wird in das
        ! Rechteck kopiert, die Oberfläche (Text, Kästen, Zeichnungen) kommt darüber in der Auflösung des Fensters.
        logical :: viewport_active = .false.
        ! Rechteck und Oberfläche entstehen gerade im Zwischenbild des Farbfilters (vision_window); der Abschluss
        ! der Szene lässt den Filter dann aus, damit er nicht doppelt wirkt.
        logical :: vision_in_window = .false.
        real(c_float) :: viewport_rect(4) = 0.0_c_float
        type(c_ptr) :: viewport_texture = c_null_ptr
        integer :: viewport_texture_width = 0, viewport_texture_height = 0
        ! Tiefe in der Größe des Ziels für den Durchgang der Oberfläche über dem Fenster: Die Pipelines von Text und
        ! Kästen nennen ein Tiefenformat, auch wenn sie die Tiefe weder prüfen noch schreiben.
        type(c_ptr) :: overlay_depth = c_null_ptr
        integer :: overlay_depth_width = 0, overlay_depth_height = 0
        ! Während eines Bildschirmfotos: draw_scene zeichnet ein Standbild (post_settings%still).
        logical :: still = .false.
        ! Bilder aus save-view ohne Warten (renderer_secondary.f90). Je Platz ein Transferpuffer (bleibt für das
        ! nächste Bild gleicher Größe), ein Zaun, Ziel, Größe, ob Bühne, Nummer des Wunschs, Bild und Reihenfolge. Ohne
        ! save-view bleibt alles leer.
        type(c_ptr) :: save_buffers(MAX_VIEW_SAVES) = c_null_ptr, save_fences(MAX_VIEW_SAVES) = c_null_ptr
        integer :: save_buffer_bytes(MAX_VIEW_SAVES) = 0, save_sizes(2, MAX_VIEW_SAVES) = 0
        integer :: save_tickets(MAX_VIEW_SAVES) = 0
        logical :: save_stage(MAX_VIEW_SAVES) = .false.
        integer(int64) :: save_frames(MAX_VIEW_SAVES) = 0, save_order(MAX_VIEW_SAVES) = 0, save_sequence = 0
        character(len=1024) :: save_paths(MAX_VIEW_SAVES) = ""
        ! Mehrfachabtastung des Szenendurchgangs (multisampling.f90, renderer_msaa.f90): gewünschte Zahl
        ! (set_multisampling, je Bild aus dem Hauptprogramm; 1 aus), die Zahl, für die Ziele und Pipelines unten
        ! angelegt sind, und eine Zahl, deren Anlage gescheitert ist (dann bleibt es bei einer Abtastung).
        integer :: samples = 1
        integer :: target_samples = 1
        integer :: failed_samples = 0
        ! Ziele des Durchgangs mit mehreren Abtastungen in Szenengröße: Farbe (aufgelöst nach scene_texture),
        ! Oberfläche und Tiefe als Bits (aufgelöst nach settled_surface und settled_depth, die msaa_settle.frag als
        ! Speicherbild liest) und die Tiefe selbst.
        type(c_ptr) :: msaa_color = c_null_ptr, msaa_surface = c_null_ptr, msaa_depth_bits = c_null_ptr
        ! Gezielte Flares (renderer_flares.f90), erst auf Auftrag: Sichtbarkeit je Quelle (32 × 1, R16F) und ihr
        ! Durchgang; scheitert die Anlage, bleiben Flares bis destroy aus.
        type(c_ptr) :: flare_visibility = c_null_ptr, flare_visibility_pipeline = c_null_ptr
        logical :: flare_visibility_failed = .false.
        type(c_ptr) :: msaa_depth = c_null_ptr, settled_surface = c_null_ptr, settled_depth = c_null_ptr
        ! Helle Kanten: Die Farbe wird gestaucht aufgelöst (msaa_compress.glsl) nach msaa_packed, und der Abschluss
        ! (msaa_unpack.frag) entpackt sie nach scene_texture.
        type(c_ptr) :: msaa_packed = c_null_ptr, msaa_unpack_pipeline = c_null_ptr
        ! Abtastungen, für die msaa_color usw. angelegt sind (1: keine); jeder Zusatzplatz hat seine eigene (viewport_targets).
        integer :: msaa_made = 1
        ! Pipelines mit mehreren Abtastungen für target_samples, angelegt beim ersten Gebrauch (die ersten drei und der
        ! Abschluss beim Einschalten): deckend ohne und mit Haut, Himmel; Atmosphäre deckend ohne und mit Haut, Himmel;
        ! die erweiterten Materialien wie material_pipelines (nur die deckenden Plätze werden belegt). In allen deckenden
        ! Pipelines mit mehreren Abtastungen ist Alpha-to-Coverage an: Ausgestanzte Materialien schreiben ein
        ! geschärftes Alpha statt des harten Tests, alles andere Alpha 1.
        type(c_ptr) :: msaa_settle_pipeline = c_null_ptr
        type(c_ptr) :: msaa_basic(3) = c_null_ptr
        logical :: msaa_basic_tried(3) = .false.
        type(c_ptr) :: msaa_air(3) = c_null_ptr
        logical :: msaa_air_tried(3) = .false.
        type(c_ptr) :: msaa_materials(11, 2, 3, 2, 2, UV_AXIS) = c_null_ptr
        logical :: msaa_material_tried(11, 2, 3, 2, 2, UV_AXIS) = .false.
        ! Pipelines der Bühnen mit 4 Abtastungen, solange target_samples eine andere Zahl ist.
        type(stage_msaa_pipelines) :: stage_msaa
        ! Schablonenmasken: ob sie angefragt sind (je Bild aus dem Hauptprogramm), ob die Tiefe deshalb eine
        ! Schablone hat, das Tiefenformat der Schattenkarte (ohne Schablone, damit die Schatten unverändert bleiben)
        ! und das Format mit Schablone, das das Gerät anbietet (0: keines).
        logical :: stencil_requested = .false.
        logical :: stencil_on = .false.
        integer(c_int) :: shadow_format = 0
        ! Höhe der Schattenkarte; wächst erst, wenn ein Bild Felder für Punktlichter verlangt (ensure_point_atlas).
        integer :: shadow_height = SHADOW_ATLAS_HEIGHT
        integer(c_int) :: stencil_depth_format = 0
        ! Pipelines der Maske: das Volumen (ohne/mit Haut) und die geprüften Beiträge (deckend, mischend, addierend,
        ! mit dem Bild malgenommen, erweiterte Materialien). Sie gehören zur jetzigen Zahl der Abtastungen; ein Wechsel
        ! gibt sie frei (release_msaa). Die erweiterten Beiträge rechnen ihre UV-Programme mit dem Interpreter.
        type(c_ptr) :: stencil_volume_pipeline(2, 2) = c_null_ptr
        logical :: stencil_volume_tried(2, 2) = .false.
        type(c_ptr) :: stencil_basic(2) = c_null_ptr, stencil_blend_pipeline(2) = c_null_ptr
        type(c_ptr) :: stencil_add_pipeline(2) = c_null_ptr, stencil_multiply_pipeline(2) = c_null_ptr
        logical :: stencil_basic_tried(2) = .false., stencil_blend_tried(2) = .false.
        logical :: stencil_add_tried(2) = .false., stencil_multiply_tried(2) = .false.
        type(c_ptr) :: stencil_materials(MATERIAL_SLOTS, 2, 3, 2, 2, UV_AXIS) = c_null_ptr
        logical :: stencil_material_tried(MATERIAL_SLOTS, 2, 3, 2, 2, UV_AXIS) = .false.
        ! Eine Zeile, wenn ein maskierter Beitrag mit Atmosphäre nicht gezeichnet werden kann.
        logical :: stencil_air_said = .false.
    contains
        procedure :: init
        procedure :: destroy
        procedure :: draw
        procedure :: screenshot
        procedure :: draw_secondary
        procedure :: secondary_image
        procedure :: save_internal
        procedure :: save_secondary
        procedure :: begin_view_save
        procedure :: take_view_save
        procedure :: view_saves_pending
        procedure :: release_view_saves
        procedure :: release_secondary
        procedure :: set_reflection_probes
        procedure :: fetch_depth
        ! Die rohen Halbzahl-Bits des zuletzt gezeichneten HDR-Zwischenbilds; nur für Prüfungen des Zielkanals.
        procedure :: fetch_scene_color
        procedure :: color_target_format
        procedure :: depth_target_format
        procedure :: set_scene_resolution
        procedure :: set_multisampling
        procedure :: set_extra_viewports
        procedure :: set_scene_viewport
        procedure :: set_stencil_masks
        procedure, private :: ensure_stencil
        procedure, private :: ensure_point_atlas
        procedure, private :: ensure_depth_texture
        procedure, private :: prepare_instances
        procedure, private :: draw_scene
        procedure, private :: draw_shadow_map
        procedure, private :: draw_viewport
        procedure, private :: render_viewport
        procedure, private :: draw_surface
        procedure, private :: ensure_viewport_texture
        procedure, private :: ensure_overlay_depth
    end type scene_renderer

    interface
        module pure function camera_continues(a, b) result(joins)
            type(draw_batch), intent(in) :: a, b
            logical :: joins
        end function camera_continues

        module pure function camera_drawable(batch, capacity) result(valid)
            type(draw_batch), intent(in) :: batch
            integer, intent(in) :: capacity
            logical :: valid
        end function camera_drawable

        module pure function camera_run_last(batches, first, capacity) result(last)
            type(draw_batch), intent(in) :: batches(:)
            integer, intent(in) :: first, capacity
            integer :: last
        end function camera_run_last

        module pure subroutine camera_batch_counts(scene, capacity, before, possible)
            type(frame_scene), intent(in) :: scene
            integer, intent(in) :: capacity
            integer, intent(out) :: before, possible
        end subroutine camera_batch_counts

        module subroutine camera_report()
        end subroutine camera_report

        ! Zeichnet dieselbe Szene in eine Textur der Größe width x height und speichert sie als PNG, immer als
        ! Standbild: Nichts, was von Bild zu Bild stehen bleibt, zählt dabei weiter (die anpassende Belichtung). Das
        ! Foto zeigt so, was das Fenster zeigt, und die folgenden Bilder bleiben, wie sie ohne das Foto wären.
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
            logical :: ok
            type(secondary_ref), intent(in), optional :: secondary(:)
            ! Die Szene allein, bildfüllend mit dieser Kamera und ohne die Anordnung des Ansichtsrechtecks
            ! (Kleinbilder des Materialbrowsers). Ohne die Angabe ändert sich nichts.
            logical, intent(in), optional :: full_frame
        end function screenshot

        ! Innerhalb des laufenden Befehlspuffers, nach dessen gemeinsamem Schattenpass aufrufen; place ist der Platz der
        ! Ansicht (1 bis MAX_VIEWS) und wählt den Satz.
        module function draw_secondary(self, command_buffer, request, place) result(ok)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(secondary_request), intent(in) :: request
            integer, intent(in) :: place
            logical :: ok
        end function draw_secondary

        ! Gibt den Satz des Platzes place frei, ohne place alle.
        module subroutine release_secondary(self, place)
            class(scene_renderer), intent(inout) :: self
            integer, intent(in), optional :: place
        end subroutine release_secondary

        ! Lädt ausschließlich das fertige Bild des Platzes place (Vorgabe 1) herunter; zeichnet nichts und wartet auf die
        ! GPU.
        module function save_secondary(self, path, place) result(ok)
            class(scene_renderer), intent(in) :: self
            character(len=*), intent(in) :: path
            integer, intent(in), optional :: place
            logical :: ok
        end function save_secondary

        ! Reicht das Rücklesen des fertigen Bilds des Platzes place mit einem Zaun ein, ohne zu warten; take_view_save
        ! schreibt es später nach path. ticket und frame gibt take_view_save zurück. Sind alle MAX_VIEW_SAVES Plätze
        ! belegt, liefert es false (der Aufrufer holt vorher mit take_view_save(wait=.true.) das älteste ab).
        module function begin_view_save(self, path, place, ticket, frame) result(ok)
            class(scene_renderer), intent(inout) :: self
            character(len=*), intent(in) :: path
            integer, intent(in) :: place, ticket
            integer(int64), intent(in) :: frame
            logical :: ok
        end function begin_view_save

        ! Das älteste eingereichte Bild, wenn seine Karte fertig ist (mit wait: wartet darauf): umrechnen, als PNG
        ! schreiben, Zaun freigeben. Liefert false, wenn keines fertig ist; sonst found, und saved sagt, ob die Datei
        ! entstand.
        module function take_view_save(self, wait, ticket, frame, path, saved) result(found)
            class(scene_renderer), intent(inout) :: self
            logical, intent(in) :: wait
            integer, intent(out) :: ticket
            integer(int64), intent(out) :: frame
            character(len=:), allocatable, intent(out) :: path
            logical, intent(out) :: saved
            logical :: found
        end function take_view_save

        module function view_saves_pending(self) result(count)
            class(scene_renderer), intent(in) :: self
            integer :: count
        end function view_saves_pending

        ! Wartet auf offene Zäune und gibt Zäune und Transferpuffer frei, ohne zu schreiben (destroy).
        module subroutine release_view_saves(self)
            class(scene_renderer), intent(inout) :: self
        end subroutine release_view_saves

        ! Die Tiefe des zuletzt gezeichneten Bilds, verkleinert auf die Größe von depth (je Feld die fernste), im
        ! Hauptspeicher; step ist ihre Unsicherheit. Wartet auf die Karte: nur für Messungen (renderer_depth.f90).
        module function fetch_depth(self, window, depth, step) result(ok)
            class(scene_renderer), intent(inout) :: self
            type(game_window), intent(in) :: window
            real(c_float), intent(out) :: depth(:, :)
            real(c_float), intent(out) :: step
            logical :: ok
        end function fetch_depth

        ! Spezialisierte Pipelines der UV-Programme (renderer_uv_special.f90): vor dem Zeichnen für alle
        ! vorbereiteten Teile und alle Aufträge mit Programm anlegen; danach nachschlagen (c_null_ptr: Interpreter).
        ! depth_copy sagt, ob die Tiefenkopie dieses Bildes vorliegt; ohne sie entstehen keine Varianten mit dem
        ! Tiefensampler.
        module subroutine prepare_uv_specials(self, scene, use_air, depth_copy)
            class(scene_renderer), intent(inout) :: self
            type(frame_scene), intent(in) :: scene
            logical, intent(in) :: use_air, depth_copy
        end subroutine prepare_uv_specials

        module function uv_special_of(self, batch, use_air, depth_copy) result(pipeline)
            class(scene_renderer), intent(in) :: self
            type(draw_batch), intent(in) :: batch
            logical, intent(in) :: use_air, depth_copy
            type(c_ptr) :: pipeline
        end function uv_special_of

        ! Spezialisierte Schattenpipeline eines Auftrags mit Programm der Maske (Variante SHADOW_SPECIAL_VARIANT, starr
        ! oder Haut) aus demselben Pool; angelegt beim ersten Bedarf, außerhalb eines Render-Pass. c_null_ptr: der
        ! Interpreter (shadow_mask.frag).
        module function shadow_special_of(self, scene, batch) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            type(frame_scene), intent(in) :: scene
            type(draw_batch), intent(in) :: batch
            type(c_ptr) :: pipeline
        end function shadow_special_of

        module subroutine release_uv_specials(self, device)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
        end subroutine release_uv_specials

        ! Mehrfachabtastung (renderer_msaa.f90). Wie viele Abtastungen ab dem nächsten Bild gelten sollen (1, 2, 4;
        ! anderes: eine); die Prüfung des Geräts macht zuvor multisampling_refusal.
        module subroutine set_multisampling(self, samples)
            class(scene_renderer), intent(inout) :: self
            integer, intent(in) :: samples
        end subroutine set_multisampling

        ! Ziele mit mehreren Abtastungen in Szenengröße für self%samples (oder keine bei 1); bei einer anderen Zahl als
        ! zuvor fallen die Pipelines mit. Scheitert die Anlage, eine Zeile, und es bleibt bei einer Abtastung.
        module subroutine prepare_msaa(self)
            class(scene_renderer), intent(inout) :: self
        end subroutine prepare_msaa

        module subroutine ensure_msaa_targets(self, device, width, height)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
            integer, intent(in) :: width, height
        end subroutine ensure_msaa_targets

        ! Gibt die Ziele mit mehreren Abtastungen frei, mit pipelines auch alle Pipelines dafür.
        module subroutine release_msaa(self, device, pipelines)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
            logical, intent(in) :: pipelines
        end subroutine release_msaa

        ! Beginnt den Durchgang mit mehreren Abtastungen (Himmel, Deckendes): Farbe, Oberfläche und Tiefe als Bits,
        ! aufgelöst am Ende des Durchgangs. keep: noch nicht auflösen, sondern die Ziele für weitere Durchgänge
        ! stehen lassen; stencil: die Schablone der Tiefe löschen und aufbewahren. compress_weight: Gewicht der
        ! Kompression heller Werte; die Löschfarbe wird damit gestaucht, damit der Abschluss sie richtig entpackt.
        ! Mit view die Ziele dieser Bühne (gelöscht auf Alpha 0, linear aufgelöst nach view%scene_texture).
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
        end function begin_msaa_pass

        ! Beginnt den Durchgang einer Schablone mit mehreren Abtastungen: die Ziele der Szene werden geladen, die
        ! Schablone gelöscht (clear) oder von der vorigen Maske übernommen. Alle Durchgänge dazwischen speichern ohne
        ! Auflösen; das tut der Auflöse-Durchgang danach.
        module function begin_msaa_mask_pass(self, command_buffer, clear) result(render_pass)
            class(scene_renderer), intent(in) :: self
            type(c_ptr), intent(in) :: command_buffer
            logical, intent(in) :: clear
            type(c_ptr) :: render_pass
        end function begin_msaa_mask_pass

        ! Durchgang ohne Zeichnen, der die Abtastungen der Szene und der Masken in ihre Ziele auflöst (die
        ! Anhänge mit Auflösezielen). Danach übernimmt settle_samples wie ohne Masken.
        module function begin_msaa_resolve_pass(self, command_buffer) result(render_pass)
            class(scene_renderer), intent(in) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(c_ptr) :: render_pass
        end function begin_msaa_resolve_pass

        ! Beendet den Durchgang mit mehreren Abtastungen, schreibt Oberfläche und Tiefe in ihre gewöhnlichen Ziele
        ! (msaa_settle.frag) und beginnt den Durchgang mit einer Abtastung für Durchsichtiges und Partikel, der das
        ! Aufgelöste lädt.
        ! Mit copy_depth kopiert sie nach dem Abschluss die aufgelöste Tiefe in die Tiefenkopie des Hauptziels
        ! (Platz 1; Tiefe der Szene vor dem Durchscheinenden), bevor der Durchgang mit einer Abtastung beginnt.
        ! Mit view die Ziele dieser Bühne (Abschluss ohne Entpacken, Tiefenkopie 2).
        module function settle_samples(self, command_buffer, render_pass, copy_depth, view) result(next_pass)
            class(scene_renderer), intent(in) :: self
            type(c_ptr), intent(in) :: command_buffer, render_pass
            logical, intent(in), optional :: copy_depth
            type(view_resources), intent(in), optional :: view
            type(c_ptr) :: next_pass
        end function settle_samples

        ! Wie viele Abtastungen eine Bühne bekommt, die samples wünscht (1 oder 4): 4 nur, wenn das Gerät es kann
        ! (einmal geprüft, eine Zeile sonst) und der Abschluss der Abtastungen angelegt ist.
        module function stage_samples(self, samples) result(granted)
            class(scene_renderer), intent(inout) :: self
            integer, intent(in) :: samples
            integer :: granted
        end function stage_samples

        ! Tauscht die Pipelines mit mehreren Abtastungen (und target_samples) des Renderers mit denen der Bühnen;
        ! zweimal gerufen ist alles wie vorher.
        module subroutine swap_stage_msaa(self)
            class(scene_renderer), intent(inout) :: self
        end subroutine swap_stage_msaa

        ! Gibt die Pipelines der Bühnen mit mehreren Abtastungen frei (destroy).
        module subroutine release_stage_msaa(self, device)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
        end subroutine release_stage_msaa

        ! Die Fassung einer Pipeline des Himmels mit mehreren Abtastungen: which 1 Himmel, 2 Atmosphäre. c_null_ptr,
        ! wenn sie sich nicht anlegen lässt (Meldung).
        module function msaa_sky_of(self, which) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            integer, intent(in) :: which
            type(c_ptr) :: pipeline
        end function msaa_sky_of

        ! Die Pipeline mit mehreren Abtastungen für einen deckenden Auftrag (angelegt beim ersten Gebrauch);
        ! c_null_ptr, wenn es keine gibt (der Auftrag entfällt dann wie ohne Pipeline).
        module function msaa_pipeline_of(self, batch, use_air) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            type(draw_batch), intent(in) :: batch
            logical, intent(in) :: use_air
            type(c_ptr) :: pipeline
        end function msaa_pipeline_of

        ! Die spezialisierte Pipeline eines Auftrags mit Programm in der Fassung mit mehreren Abtastungen;
        ! c_null_ptr, wenn der Teil keine spezialisierte hat (dann der Interpreter).
        module function uv_special_msaa(self, batch, use_air) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            type(draw_batch), intent(in) :: batch
            logical, intent(in) :: use_air
            type(c_ptr) :: pipeline
        end function uv_special_msaa

        ! Gezielte Flares im Hauptbild und in Fotos: projiziert die Quellen des Auftrags, misst ihre Sichtbarkeit gegen
        ! die Tiefe der Szene und legt die Elemente für den Abschluss in settings. Ohne Quelle im Bild geschieht nichts.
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
        end subroutine prepare_flares

        module subroutine release_flares(self, device)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
        end subroutine release_flares

        ! Bänder (renderer_ribbons.f90): Buffer beim ersten Band, Hochladen je Bild vor dem ersten Durchgang; falsch, wenn
        ! es nichts zu zeichnen gibt.
        module function prepare_ribbons(self, command_buffer, scene) result(ready)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(frame_scene), intent(in) :: scene
            logical :: ready
        end function prepare_ribbons

        ! Zeichnet die Bänder im laufenden Durchgang mit einer Abtastung (nach dem Welttext), ein Aufruf für alle.
        ! eye: Ort der Kamera (w 1) oder bei orthografischer Kamera die Richtung zu ihr (w 0); up: oben im Bild.
        module subroutine draw_ribbons(self, command_buffer, render_pass, scene, view_projection, eye, up)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer, render_pass
            type(frame_scene), intent(in) :: scene
            real(c_float), intent(in) :: view_projection(4, 4), eye(4), up(3)
        end subroutine draw_ribbons

        module subroutine release_ribbons(self, device)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
        end subroutine release_ribbons

        ! Zeichnet die Tiefe der Szene aus Sicht der Sonne in die Schattenkarte. Durchsichtiges wirft keinen Schatten.
        module subroutine draw_shadow_map(self, command_buffer, scene)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(frame_scene), intent(in) :: scene
        end subroutine draw_shadow_map

        module subroutine shadow_mask_pipelines(self, scene, specials)
            class(scene_renderer), intent(inout) :: self
            type(frame_scene), intent(in) :: scene
            type(c_ptr), allocatable, intent(out) :: specials(:)
        end subroutine shadow_mask_pipelines

        ! Legt vor dem Holen der Swapchain-Textur an, was das Bild braucht (renderer_prepare.f90).
        module subroutine prepare_frame(self, camera, scene, overlay, secondary)
            class(scene_renderer), intent(inout) :: self
            type(camera_view), intent(in) :: camera
            type(frame_scene), intent(in) :: scene
            type(text_layer), intent(inout) :: overlay
            type(secondary_ref), intent(in), optional :: secondary(:)
        end subroutine prepare_frame

        module function setup_secondary(self, request, place, ok, quiet) result(ready)
            class(scene_renderer), intent(inout) :: self
            type(secondary_request), intent(in) :: request
            integer, intent(in) :: place
            logical, intent(out) :: ok
            logical, intent(in), optional :: quiet
            logical :: ready
        end function setup_secondary

        module function secondary_scene(request) result(scene)
            type(secondary_request), intent(in) :: request
            type(frame_scene) :: scene
        end function secondary_scene

        module function secondary_swapped(self, scene, place) result(swapped)
            class(scene_renderer), intent(in) :: self
            type(frame_scene), intent(in) :: scene
            integer, intent(in) :: place
            logical :: swapped
        end function secondary_swapped

        module subroutine prepare_decal_pipelines(self, scene, use_air, layered)
            class(scene_renderer), intent(inout) :: self
            type(frame_scene), intent(in) :: scene
            logical, intent(in) :: use_air, layered
        end subroutine prepare_decal_pipelines

        module function ensure_ribbon_resources(self) result(ok)
            class(scene_renderer), intent(inout) :: self
            logical :: ok
        end function ensure_ribbon_resources

        module subroutine prepare_world_text_pipelines(self, scene, use_air)
            class(scene_renderer), intent(inout) :: self
            type(frame_scene), intent(in) :: scene
            logical, intent(in) :: use_air
        end subroutine prepare_world_text_pipelines

        ! Gibt es im Bild Decals mit Schichten vor dem Licht, zeichnet dies die Tiefe vorweg und die Schichten und
        ! liefert true; sonst false ohne einen Durchgang (renderer_decals.f90).
        module function draw_decal_layers(self, command_buffer, scene, view, slot, view_projection, lighting, lens) &
            result(active)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(frame_scene), intent(in) :: scene
            type(view_resources), intent(in) :: view
            integer, intent(in) :: slot
            real(c_float), intent(in) :: view_projection(4, 4)
            type(lighting_uniforms), intent(in), target :: lighting
            type(decal_uniforms), intent(in), target :: lens
            logical :: active
        end function draw_decal_layers

        ! Pipeline einer Gruppe von Decals mit Material im Nachgang (angelegt beim ersten Gebrauch).
        module function decal_material_pipeline(self, multiply, air) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            logical, intent(in) :: multiply, air
            type(c_ptr) :: pipeline
        end function decal_material_pipeline

        ! Sampler, Speicher-Buffer und Block DecalLook einer Gruppe mit Material (Nachgang und Schichten).
        module subroutine bind_decal_material(self, command_buffer, render_pass, scene, group, depth, surface, air, &
                                              glow_only, buffers)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer, render_pass
            type(frame_scene), intent(in) :: scene
            type(decal_draw), intent(in) :: group
            type(c_ptr), intent(in) :: depth, surface
            logical, intent(in) :: air, glow_only
            type(c_ptr), intent(in) :: buffers(2)
        end subroutine bind_decal_material

        ! Die leere Schicht für mesh.frag ohne Decals vor dem Licht.
        module function empty_decal_layers(self, command_buffer) result(texture)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(c_ptr) :: texture
        end function empty_decal_layers

        module function empty_probe_field(self) result(texture)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr) :: texture
        end function empty_probe_field

        module subroutine release_world_text(self, device)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
        end subroutine release_world_text

        module function prepare_world_text(self, command_buffer, scene) result(ready)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(frame_scene), intent(in) :: scene
            logical :: ready
        end function prepare_world_text

        module subroutine draw_world_texts(self, command_buffer, render_pass, scene, view_projection, use_air, air_bindings, &
                                           world_buffers, air_parameters, width, height)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: command_buffer, render_pass
            type(frame_scene), intent(in) :: scene
            real(c_float), intent(in) :: view_projection(4, 4)
            logical, intent(in) :: use_air
            type(sdl_gpu_texture_sampler_binding), intent(in) :: air_bindings(2)
            type(c_ptr), intent(in) :: world_buffers(1)
            type(atmosphere_uniforms), intent(in), target :: air_parameters
            integer, intent(in) :: width, height
        end subroutine draw_world_texts

        module subroutine release_stencil_pipelines(self, device)
            class(scene_renderer), intent(inout) :: self
            type(c_ptr), intent(in) :: device
        end subroutine release_stencil_pipelines

        module function stencil_volume_of(self, batch, samples, increment) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            type(draw_batch), intent(in) :: batch
            integer, intent(in) :: samples
            logical, intent(in) :: increment
            type(c_ptr) :: pipeline
        end function stencil_volume_of

        module function gate_pipeline(self, batch, use_air, samples) result(pipeline)
            class(scene_renderer), intent(inout) :: self
            type(draw_batch), intent(in) :: batch
            logical, intent(in) :: use_air
            integer, intent(in) :: samples
            type(c_ptr) :: pipeline
        end function gate_pipeline

        module function begin_stencil_pass(self, command_buffer, view, clear) result(render_pass)
            class(scene_renderer), intent(in) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(view_resources), intent(in) :: view
            logical, intent(in) :: clear
            type(c_ptr) :: render_pass
        end function begin_stencil_pass

        module function begin_stencil_continue(self, command_buffer, view) result(render_pass)
            class(scene_renderer), intent(in) :: self
            type(c_ptr), intent(in) :: command_buffer
            type(view_resources), intent(in) :: view
            type(c_ptr) :: render_pass
        end function begin_stencil_continue

        ! Gibt Pipelines und Ziele der Decals mit Material frei (destroy).
        module subroutine release_decal_layers(self)
            class(scene_renderer), intent(inout) :: self
        end subroutine release_decal_layers
    end interface

contains

    ! Legt Pipelines, Sampler und die Buffer an: Platz für transform_capacity Matrizen und instance_capacity
    ! Einträge in der Liste der Exemplare. Bei Fehlern wird die Ursache ausgegeben.
    function init(self, window, transform_capacity, instance_capacity) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window
        integer, intent(in) :: transform_capacity, instance_capacity
        logical :: ok

        type(sdl_gpu_buffer_create_info) :: buffer_info
        type(sdl_gpu_sampler_create_info) :: exact_info
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(c_ptr) :: device

        self%uv_special_limit = MAX_UV_SPECIAL_PIPELINES
        camera_draw_counts = 0
        camera_counts_known = .false.
        camera_sums = 0_int64
        camera_frames = 0_int64
        device = window%gpu_device()
        self%device = device
        ! Gezeichnet wird immer in ein sRGB-Format: Die Shader rechnen linear, die Karte wandelt beim Schreiben. Hat
        ! das Fenster keines, übernimmt das ein Zwischenbild im passenden sRGB-Format (siehe present_texture).
        self%present_format = sdl_get_gpu_swapchain_texture_format(device, window%sdl_window())
        self%color_format = self%present_format
        if (self%present_format == SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM) &
            self%color_format = SDL_GPU_TEXTUREFORMAT_B8G8R8A8_UNORM_SRGB
        if (self%present_format == SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM) &
            self%color_format = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM_SRGB
        ! Mit angefragter Maske hat die Tiefe der Szene eine Schablone (ensure_stencil legt dann neu an); die
        ! Schattenkarte behält ihr Format ohne Schablone, damit die Schatten unverändert bleiben.
        if (self%stencil_on .and. self%stencil_depth_format /= 0) then
            self%depth_format = self%stencil_depth_format
        else
            self%depth_format = supported_depth_format(device)
        end if
        self%shadow_format = supported_depth_format(device)
        if (self%stencil_depth_format == 0) self%stencil_depth_format = supported_depth_format(device, .true.)
        if (self%color_format /= self%present_format) then
            self%present_pipeline = create_screen_pipeline(device, "build/shaders/present.frag.spv", self%present_format, &
                                                           self%depth_format, samplers=1, with_depth=.false., uniform_buffers=0)
        end if

        ! Die Szene entsteht in einem Zwischenbild mit großem Wertebereich; erst am Ende bringt eine Tonwertkurve
        ! sie in den Bereich des Bildschirms.
        self%pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, blended=.false., skinned=.false.)
        self%blend_pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, blended=.true., &
                                              skinned=.false.)
        self%skinned_pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, blended=.false., &
                                                skinned=.true.)
        self%skinned_blend_pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, blended=.true., &
                                                      skinned=.true.)
        self%add_pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, blended=.true., &
                                            skinned=.false., additive=.true.)
        self%skinned_add_pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, blended=.true., &
                                                    skinned=.true., additive=.true.)
        self%sampler = create_sampler(device)
        self%skinned_multiply_pipeline = create_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
            blended=.true., skinned=.true., multiply=.true.)
        self%sky_pipeline = create_screen_pipeline(device, "build/shaders/sky.frag.spv", SCENE_FORMAT, self%depth_format, &
                                                   samplers=0, untouched_format=SCENE_FORMAT)
        self%reflect_pipeline = create_screen_pipeline(device, "build/shaders/reflect.frag.spv", SCENE_FORMAT, &
                                                       self%depth_format, samplers=3, with_depth=.false., uniform_buffers=2)
        self%reflect_apply_pipeline = create_screen_pipeline(device, "build/shaders/volume_apply.frag.spv", SCENE_FORMAT, &
                                                             self%depth_format, samplers=1, with_depth=.false., &
                                                             additive=.true.)
        call create_shadow_objects(device, self%shadow_format, self%shadow_map, self%shadow_sampler, self%shadow_height)
        self%shadow_pipeline = create_shadow_pipeline(device, self%shadow_format, skinned=.false., cutout=.false.)
        self%skinned_shadow_pipeline = create_shadow_pipeline(device, self%shadow_format, skinned=.true., cutout=.false.)
        self%cutout_shadow_pipeline = create_shadow_pipeline(device, self%shadow_format, skinned=.false., cutout=.true.)
        self%cutout_uv_shadow_pipeline = create_shadow_pipeline(device, self%shadow_format, skinned=.false., &
                                                                cutout=.true., material_uvs=.true.)
        self%volume_pipeline = create_screen_pipeline(device, "build/shaders/volume.frag.spv", SCENE_FORMAT, self%depth_format, &
                                                      samplers=2, with_depth=.false., uniform_buffers=2, storage_buffers=1)
        self%volume_apply_pipeline = create_screen_pipeline(device, "build/shaders/volume_apply.frag.spv", SCENE_FORMAT, &
                                                            self%depth_format, samplers=1, with_depth=.false., veiling=.true.)
        self%occlusion_apply_pipeline = create_screen_pipeline(device, "build/shaders/cortao_apply.frag.spv", SCENE_FORMAT, &
                                                               self%depth_format, samplers=1, with_depth=.false., &
                                                               veiling=.true.)
        ! Liest die Tiefe genau am Bildpunkt, ohne zu mischen.
        exact_info%min_filter = SDL_GPU_FILTER_NEAREST
        exact_info%mag_filter = SDL_GPU_FILTER_NEAREST
        exact_info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        exact_info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        exact_info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        exact_info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        self%exact_sampler = sdl_create_gpu_sampler(device, exact_info)

        self%capacity = transform_capacity
        self%instance_capacity = instance_capacity
        buffer_info%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
        buffer_info%size = int(transform_capacity * MATRIX_BYTES, uint32)
        self%transform_buffer = sdl_create_gpu_buffer(device, buffer_info)
        buffer_info%size = 64_uint32
        self%no_extras = sdl_create_gpu_buffer(device, buffer_info)
        self%no_cube = create_cube_texture(device, reshape([integer(c_int8_t) :: -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, &
                                                            -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1], &
                                                           [4, 1, 6]), .true., counted=.false.)
        self%no_layers = create_empty_layers(device)
        buffer_info%size = int(LIGHT_GPU_WORDS * FLOAT_BYTES, uint32)
        self%light_buffer = sdl_create_gpu_buffer(device, buffer_info)
        buffer_info%size = int(MAX_PARTICLES * SPRITE_FLOATS * FLOAT_BYTES, uint32)
        self%sprite_buffer = sdl_create_gpu_buffer(device, buffer_info)
        self%sprite_pipeline = create_sprite_pipeline(device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format)
        buffer_info%size = int(MAX_SHOWN * DECAL_FLOATS * FLOAT_BYTES, uint32)
        self%decal_buffer = sdl_create_gpu_buffer(device, buffer_info)
        self%decal_pipeline = create_decal_pipeline(device, SCENE_FORMAT, .false.)
        self%decal_multiply_pipeline = create_decal_pipeline(device, SCENE_FORMAT, .true.)
        buffer_info%usage = SDL_GPU_BUFFERUSAGE_VERTEX
        buffer_info%size = int(instance_capacity * INSTANCE_BYTES, uint32)
        self%instance_buffer = sdl_create_gpu_buffer(device, buffer_info)
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(transform_capacity * MATRIX_BYTES, uint32)
        self%transform_transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        transfer_info%size = int(LIGHT_GPU_WORDS * FLOAT_BYTES, uint32)
        self%light_transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        transfer_info%size = int(MAX_PARTICLES * SPRITE_FLOATS * FLOAT_BYTES, uint32)
        self%sprite_transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        transfer_info%size = int(MAX_SHOWN * DECAL_FLOATS * FLOAT_BYTES, uint32)
        self%decal_transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        transfer_info%size = int(instance_capacity * INSTANCE_BYTES, uint32)
        self%instance_transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)

        ok = c_associated(self%skinned_multiply_pipeline) .and. c_associated(self%pipeline) .and. c_associated(self%blend_pipeline) .and. c_associated(self%sampler) &
             .and. c_associated(self%shadow_map) .and. c_associated(self%shadow_sampler) &
             .and. c_associated(self%shadow_pipeline) .and. c_associated(self%cutout_shadow_pipeline) .and. c_associated(self%skinned_pipeline) &
             .and. c_associated(self%cutout_uv_shadow_pipeline) &
             .and. c_associated(self%sky_pipeline) &
             .and. c_associated(self%skinned_blend_pipeline) .and. c_associated(self%skinned_shadow_pipeline) &
             .and. c_associated(self%add_pipeline) .and. c_associated(self%skinned_add_pipeline) &
             .and. c_associated(self%transform_buffer) .and. c_associated(self%instance_buffer) &
             .and. c_associated(self%light_buffer) .and. c_associated(self%light_transfer) &
             .and. c_associated(self%sprite_buffer) .and. c_associated(self%sprite_transfer) &
             .and. c_associated(self%sprite_pipeline) &
             .and. c_associated(self%decal_buffer) .and. c_associated(self%decal_transfer) &
             .and. c_associated(self%decal_pipeline) .and. c_associated(self%decal_multiply_pipeline) &
             .and. c_associated(self%volume_pipeline) .and. c_associated(self%volume_apply_pipeline) &
             .and. c_associated(self%occlusion_apply_pipeline) &
             .and. c_associated(self%exact_sampler) &
             .and. (self%color_format == self%present_format .or. c_associated(self%present_pipeline)) &
             .and. c_associated(self%reflect_pipeline) .and. c_associated(self%reflect_apply_pipeline) &
             .and. c_associated(self%transform_transfer) .and. c_associated(self%instance_transfer)
        if (ok) ok = self%effects%init(device, self%color_format, self%depth_format)
        if (ok) ok = self%lines%init(device, self%color_format, self%depth_format)
        if (.not. ok) print '(2a)', "Renderer: ", sdl_get_error()
    end function init

    ! Gibt alle GPU-Objekte frei; vor game_window%close aufrufen.
    subroutine destroy(self, window)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window

        type(c_ptr) :: device
        integer :: variant, air_index, tangent_index, map_index, emission_index, uv_index, k

        device = window%gpu_device()
        if (.not. c_associated(device)) return
        do uv_index = 1, UV_AXIS
            do emission_index = 1, 2
                do map_index = 1, 2
                    do tangent_index = 1, 3
                        do air_index = 1, 2
                            do variant = 1, MATERIAL_SLOTS
                                if (c_associated(self%material_pipelines(variant, air_index, tangent_index, map_index, &
                                                                         emission_index, uv_index))) &
                                    call sdl_release_gpu_graphics_pipeline(device, self%material_pipelines(variant, &
                                        air_index, tangent_index, map_index, emission_index, uv_index))
                            end do
                        end do
                    end do
                end do
            end do
        end do
        self%material_pipelines = c_null_ptr
        self%material_pipeline_tried = .false.
        call release_stencil_pipelines(self, device)
        if (c_associated(self%uv_program_buffer)) call sdl_release_gpu_buffer(device, self%uv_program_buffer)
        self%uv_program_buffer = c_null_ptr
        self%uv_program_version = -1
        call release_msaa(self, device, .true.)
        call release_stage_msaa(self, device)
        call release_uv_specials(self, device)
        call self%release_view_saves()
        call self%release_secondary()
        do k = 1, size(self%reflect_variants)
            if (c_associated(self%reflect_variants(k))) call sdl_release_gpu_graphics_pipeline(device, self%reflect_variants(k))
        end do
        self%reflect_variants = c_null_ptr
        if (c_associated(self%probe_apply_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%probe_apply_pipeline)
        self%probe_apply_pipeline = c_null_ptr
        self%reflect_variant_tried = .false.
        if (c_associated(self%transform_buffer)) call sdl_release_gpu_buffer(device, self%transform_buffer)
        if (c_associated(self%light_buffer)) call sdl_release_gpu_buffer(device, self%light_buffer)
        if (c_associated(self%light_transfer)) call sdl_release_gpu_transfer_buffer(device, self%light_transfer)
        self%light_buffer = c_null_ptr
        self%light_transfer = c_null_ptr
        self%light_capacity = LIGHT_GPU_WORDS
        if (c_associated(self%sprite_buffer)) call sdl_release_gpu_buffer(device, self%sprite_buffer)
        if (c_associated(self%sprite_transfer)) call sdl_release_gpu_transfer_buffer(device, self%sprite_transfer)
        if (c_associated(self%sprite_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%sprite_pipeline)
        call release_decal_layers(self)
        if (c_associated(self%decal_buffer)) call sdl_release_gpu_buffer(device, self%decal_buffer)
        if (c_associated(self%decal_transfer)) call sdl_release_gpu_transfer_buffer(device, self%decal_transfer)
        if (c_associated(self%decal_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%decal_pipeline)
        if (c_associated(self%decal_multiply_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%decal_multiply_pipeline)
        end if
        self%decal_buffer = c_null_ptr
        self%decal_transfer = c_null_ptr
        self%decal_pipeline = c_null_ptr
        self%decal_multiply_pipeline = c_null_ptr
        self%sprite_buffer = c_null_ptr
        self%sprite_transfer = c_null_ptr
        self%sprite_pipeline = c_null_ptr
        call release_world_text(self, device)
        call release_ribbons(self, device)
        if (c_associated(self%instance_buffer)) call sdl_release_gpu_buffer(device, self%instance_buffer)
        if (c_associated(self%transform_transfer)) call sdl_release_gpu_transfer_buffer(device, self%transform_transfer)
        if (c_associated(self%instance_transfer)) call sdl_release_gpu_transfer_buffer(device, self%instance_transfer)
        self%transform_buffer = c_null_ptr
        if (c_associated(self%present_texture)) call sdl_release_gpu_texture(self%device, self%present_texture)
        if (c_associated(self%present_pipeline)) call sdl_release_gpu_graphics_pipeline(self%device, self%present_pipeline)
        self%present_texture = c_null_ptr
        self%present_pipeline = c_null_ptr
        if (c_associated(self%no_extras)) call sdl_release_gpu_buffer(self%device, self%no_extras)
        self%no_extras = c_null_ptr
        if (c_associated(self%no_cube)) call sdl_release_gpu_texture(self%device, self%no_cube)
        self%no_cube = c_null_ptr
        if (c_associated(self%no_layers)) call sdl_release_gpu_texture(self%device, self%no_layers)
        self%no_layers = c_null_ptr
        self%instance_buffer = c_null_ptr
        self%transform_transfer = c_null_ptr
        self%instance_transfer = c_null_ptr
        if (c_associated(self%depth_texture)) call sdl_release_gpu_texture(device, self%depth_texture)
        ! Die Tiefenkopien vor dem Durchscheinenden.
        do k = 1, 2
            if (c_associated(self%scene_depth_copy(k))) call sdl_release_gpu_texture(device, self%scene_depth_copy(k))
            self%scene_depth_copy(k) = c_null_ptr
            self%scene_depth_source(k) = c_null_ptr
            self%scene_depth_size(:, k) = 0
        end do
        if (c_associated(self%sampler)) call sdl_release_gpu_sampler(device, self%sampler)
        call release_dependent_samplers(self, device)
        if (c_associated(self%shadow_sampler)) call sdl_release_gpu_sampler(device, self%shadow_sampler)
        if (c_associated(self%shadow_map)) call sdl_release_gpu_texture(device, self%shadow_map)
        if (c_associated(self%shadow_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%shadow_pipeline)
        self%shadow_sampler = c_null_ptr
        self%shadow_map = c_null_ptr
        self%shadow_pipeline = c_null_ptr
        if (c_associated(self%cutout_shadow_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%cutout_shadow_pipeline)
        end if
        self%cutout_shadow_pipeline = c_null_ptr
        if (c_associated(self%cutout_uv_shadow_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%cutout_uv_shadow_pipeline)
        end if
        self%cutout_uv_shadow_pipeline = c_null_ptr
        do k = 1, 2
            if (c_associated(self%mask_shadow_pipelines(k))) &
                call sdl_release_gpu_graphics_pipeline(device, self%mask_shadow_pipelines(k))
        end do
        self%mask_shadow_pipelines = c_null_ptr
        self%mask_shadow_tried = .false.
        if (c_associated(self%shadow_param_buffer)) call sdl_release_gpu_buffer(device, self%shadow_param_buffer)
        if (c_associated(self%shadow_param_transfer)) call sdl_release_gpu_transfer_buffer(device, self%shadow_param_transfer)
        self%shadow_param_buffer = c_null_ptr
        self%shadow_param_transfer = c_null_ptr
        self%shadow_param_capacity = 0
        if (c_associated(self%pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%pipeline)
        if (c_associated(self%blend_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%blend_pipeline)
        if (c_associated(self%skinned_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%skinned_pipeline)
        if (c_associated(self%skinned_blend_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%skinned_blend_pipeline)
        end if
        if (c_associated(self%skinned_shadow_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%skinned_shadow_pipeline)
        end if
        if (c_associated(self%add_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%add_pipeline)
        if (c_associated(self%skinned_multiply_pipeline)) &
            call sdl_release_gpu_graphics_pipeline(device, self%skinned_multiply_pipeline)
        self%skinned_multiply_pipeline = c_null_ptr
        if (c_associated(self%skinned_add_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%skinned_add_pipeline)
        self%add_pipeline = c_null_ptr
        self%skinned_add_pipeline = c_null_ptr
        if (c_associated(self%sky_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%sky_pipeline)
        self%sky_pipeline = c_null_ptr
        if (c_associated(self%volume_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%volume_pipeline)
        if (c_associated(self%volume_apply_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%volume_apply_pipeline)
        end if
        if (c_associated(self%occlusion_apply_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%occlusion_apply_pipeline)
        end if
        self%occlusion_apply_pipeline = c_null_ptr
        if (c_associated(self%exact_sampler)) call sdl_release_gpu_sampler(device, self%exact_sampler)
        if (c_associated(self%depth_far_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%depth_far_pipeline)
        self%depth_far_pipeline = c_null_ptr
        if (c_associated(self%volume_texture)) call sdl_release_gpu_texture(device, self%volume_texture)
        self%volume_pipeline = c_null_ptr
        self%volume_apply_pipeline = c_null_ptr
        self%exact_sampler = c_null_ptr
        self%volume_texture = c_null_ptr
        if (c_associated(self%reflect_pipeline)) call sdl_release_gpu_graphics_pipeline(device, self%reflect_pipeline)
        if (c_associated(self%reflect_apply_pipeline)) then
            call sdl_release_gpu_graphics_pipeline(device, self%reflect_apply_pipeline)
        end if
        if (c_associated(self%surface_texture)) call sdl_release_gpu_texture(device, self%surface_texture)
        if (c_associated(self%reflect_texture)) call sdl_release_gpu_texture(device, self%reflect_texture)
        self%reflect_pipeline = c_null_ptr
        self%reflect_apply_pipeline = c_null_ptr
        self%surface_texture = c_null_ptr
        self%reflect_texture = c_null_ptr
        ! Ziele der Zusatzplätze vor der Nachbearbeitung (deren Zwischenbilder gehören zu den Sätzen).
        do k = 1, 3
            call release_viewport_targets(self, self%viewport_sets(k))
        end do
        ! Die kleinen Ziele eines Bilds der Szene allein gehören ebenfalls zu den Sätzen.
        call release_viewport_targets(self, self%photo_set)
        self%viewport_enabled = .false.
        call self%effects%destroy(device)
        call release_flares(self, device)
        call self%lines%destroy()
        if (c_associated(self%scene_texture)) call sdl_release_gpu_texture(device, self%scene_texture)
        self%scene_texture = c_null_ptr
        if (c_associated(self%viewport_texture)) call sdl_release_gpu_texture(device, self%viewport_texture)
        self%viewport_texture = c_null_ptr
        self%viewport_texture_width = 0
        self%viewport_texture_height = 0
        if (c_associated(self%view_depth)) call sdl_release_gpu_texture(device, self%view_depth)
        self%view_depth = c_null_ptr
        self%view_depth_width = 0
        self%view_depth_height = 0
        if (c_associated(self%overlay_depth)) call sdl_release_gpu_texture(device, self%overlay_depth)
        self%overlay_depth = c_null_ptr
        self%overlay_depth_width = 0
        self%overlay_depth_height = 0
        self%skinned_pipeline = c_null_ptr
        self%skinned_blend_pipeline = c_null_ptr
        self%skinned_shadow_pipeline = c_null_ptr
        self%blend_pipeline = c_null_ptr
        self%depth_texture = c_null_ptr
        self%sampler = c_null_ptr
        self%pipeline = c_null_ptr
        self%depth_width = 0
        self%depth_height = 0
        call self%air%release(device)
    end subroutine destroy

    ! Farbformat der Ziele, in die gezeichnet wird; für weitere Pipelines, die in denselben Render-Pass zeichnen.
    pure function color_target_format(self) result(format)
        class(scene_renderer), intent(in) :: self
        integer(c_int) :: format

        format = self%color_format
    end function color_target_format

    pure function depth_target_format(self) result(format)
        class(scene_renderer), intent(in) :: self
        integer(c_int) :: format

        format = self%depth_format
    end function depth_target_format

    ! In welcher Auflösung die Szene gerechnet wird: share ist der Anteil an Breite und Höhe des Ziels
    ! (SCENE_SHARE_LEAST bis 1; 1 ist die Vorgabe und heißt: wie das Ziel), lines eine feste Höhe in Bildpunkten
    ! (0: keine; sonst gilt sie statt des Anteils, höchstens die Höhe des Fensters). Gilt ab dem nächsten Bild; Text,
    ! Flächen und Linien bleiben in der Auflösung des Ziels.
    subroutine set_scene_resolution(self, share, lines, pixels, border)
        class(scene_renderer), intent(inout) :: self
        real(c_float), intent(in) :: share
        integer, intent(in) :: lines
        integer, intent(in), optional :: pixels(3)
        real(c_float), intent(in), optional :: border(3)

        self%scene_pixels = 0
        if (present(pixels)) self%scene_pixels = pixels
        if (present(border)) self%scene_border = border
        self%scene_share = 1.0_c_float
        ! Was keine Zahl ist, fällt durch beide Vergleiche und lässt die Vorgabe stehen.
        if (share >= SCENE_SHARE_LEAST .and. share < 1.0_c_float) self%scene_share = share
        if (share < SCENE_SHARE_LEAST) self%scene_share = SCENE_SHARE_LEAST
        self%scene_lines = 0
        if (lines > 0) self%scene_lines = max(lines, SCENE_LINES_LEAST)
    end subroutine set_scene_resolution

    ! Rechteck der Szene in Einheiten der Zeichenfläche (720 hoch, y nach unten); width oder height 0 schaltet
    ! es ab. Gilt ab dem nächsten Bild und gehört zum Fenster. Die Umrechnung in Bildpunkte geschieht je Ziel, damit
    ! ein Foto anderer Größe dasselbe Verhältnis bekommt.
    subroutine set_scene_viewport(self, x, y, width, height)
        class(scene_renderer), intent(inout) :: self
        real(c_float), intent(in) :: x, y, width, height

        self%viewport_active = any(self%viewport_enabled)
        self%viewport_rect = 0.0_c_float
        if (width <= 0.0_c_float .or. height <= 0.0_c_float) return
        if (.not. all(abs([x, y, width, height]) <= huge(x))) return
        self%viewport_rect = [x, y, width, height]
        self%viewport_active = .true.
    end subroutine set_scene_viewport

    ! Ob dieses Bild Schablonenmasken braucht. Das Hauptprogramm gibt es je Bild weiter (frame_scene%stencil_active,
    ! aus den markierten Modellen der Welt). Beim ersten Bild mit Masken bekommt die Tiefe der Szene eine Schablone;
    ! ohne Masken bleibt alles unverändert, Bilder ohne Wahl also bytegleich.
    subroutine set_stencil_masks(self, requested, window)
        class(scene_renderer), intent(inout) :: self
        logical, intent(in) :: requested
        ! Mit Fenster geschieht die einmalige Neuanlage schon hier, damit das Hauptprogramm das neue Tiefenformat
        ! vor dem ersten Bild sieht (die Textschicht legt sich danach neu an).
        type(game_window), intent(in), optional :: window

        self%stencil_requested = requested
        if (requested .and. present(window)) call self%ensure_stencil(window)
    end subroutine set_stencil_masks

    ! Sorgt dafür, dass die Tiefe der Szene eine Schablone hat, bevor eine Maske gebraucht wird. Das geschieht
    ! einmal: Der Renderer gibt dann alle Objekte frei und legt sie mit dem Schablonenformat neu an (D32_FLOAT_S8_UINT,
    ! also dieselbe Tiefe wie ohne Schablone). Die Schattenkarte behält ihr Format ohne Schablone. Kann das Gerät kein
    ! Tiefenformat mit Schablone, bleibt es bei einer Zeile bei dem ohne.
    subroutine ensure_stencil(self, window)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window

        type(c_ptr) :: device
        integer(c_int) :: format
        integer :: capacity, instance_capacity
        logical :: ok

        if (self%stencil_on .or. .not. self%stencil_requested) return
        device = window%gpu_device()
        if (.not. c_associated(device) .or. self%depth_format == 0) return
        format = self%stencil_depth_format
        if (self%stencil_depth_format == 0) format = supported_depth_format(device, .true.)
        self%stencil_depth_format = format
        if (format == 0 .or. .not. stencil_format_supported(device, format)) then
            print '(a)', "Schablonenmaske: das Gerät bietet kein Tiefenformat mit Schablone; Volumen und Beiträge bleiben wirkungslos."
            ! Nicht jedes Bild neu versuchen.
            self%stencil_requested = .false.
            return
        end if
        capacity = self%capacity
        instance_capacity = self%instance_capacity
        call self%destroy(window)
        self%depth_format = format
        self%stencil_on = .true.
        ok = self%init(window, capacity, instance_capacity)
        if (.not. ok) then
            self%stencil_on = .false.
            print '(a)', "Schablonenmaske: der Renderer ließ sich mit dem Schablonenformat nicht neu anlegen."
        end if
    end subroutine ensure_stencil

    ! Verlangt das Bild Felder für Punktlichter, die unter den Strahlern keinen Platz haben, bekommt die
    ! Schattenkarte einmal die nötige Höhe (Sonne und Strahler behalten ihre Lage in Texeln). Sie wächst nur; ohne
    ! set-point-shadows bleibt sie, wie sie war.
    subroutine ensure_point_atlas(self, window, scene)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window
        type(frame_scene), intent(in) :: scene

        type(c_ptr) :: device
        integer :: wanted

        wanted = SHADOW_ATLAS_HEIGHT + scene%point_height
        if (wanted <= self%shadow_height) return
        device = window%gpu_device()
        if (.not. c_associated(device) .or. self%shadow_format == 0) return
        if (c_associated(self%shadow_sampler)) call sdl_release_gpu_sampler(device, self%shadow_sampler)
        if (c_associated(self%shadow_map)) call sdl_release_gpu_texture(device, self%shadow_map)
        self%shadow_height = wanted
        call create_shadow_objects(device, self%shadow_format, self%shadow_map, self%shadow_sampler, self%shadow_height)
    end subroutine ensure_point_atlas

    ! Das fertige Bild des Rechtecks in Bildpunkten für ein Ziel der Höhe target_height; die Umrechnung aus den
    ! Einheiten der Zeichenfläche, begrenzt auf das Ziel.
    pure function viewport_pixels(rect, target_width, target_height, scene_texture) result(area)
        real(c_float), intent(in) :: rect(4)
        integer, intent(in) :: target_width, target_height
        logical, optional, intent(in) :: scene_texture
        integer :: area(4), full(2), target(2)

        real(c_float) :: scale

        scale = real(target_height, c_float) / CANVAS_HEIGHT
        ! Lagen und Größen werden vor nint begrenzt: nint einer riesigen Zahl läuft über.
        area(1) = nint(max(min(rect(1) * scale, VIEWPORT_PIXEL_LIMIT), -VIEWPORT_PIXEL_LIMIT))
        area(2) = nint(max(min(rect(2) * scale, VIEWPORT_PIXEL_LIMIT), -VIEWPORT_PIXEL_LIMIT))
        ! Auch Lage plus Größe bleibt im Ziel (gerundet ragte ein Rechteck bis zur Unterkante sonst einen
        ! Bildpunkt hinaus, etwa nach dem Wechsel zwischen Fenstern verschiedener Höhe: Fehler der Prüfschicht).
        target = [target_width, target_height]
        full = min(nint(min(rect(3:4) * scale, VIEWPORT_PIXEL_LIMIT)), target)
        area(3:4) = max(1, min(full, target - max(area(1:2), 0)))
        if (present(scene_texture)) then
            if (scene_texture) then
                ! Bei mehr als einem Rundungspixel Überstand zeichnet die Szene in voller Größe.
                ! Erst die Kopie aus der Textur beschneidet das Bild am Fensterrand.
                if (max(area(1), 0) + full(1) > target_width + 1) area(3) = full(1)
                if (max(area(2), 0) + full(2) > target_height + 1) area(4) = full(2)
            end if
        end if
    end function viewport_pixels

    ! Das Zwischenbild, in das die Szene bei aktivem Rechteck gezeichnet wird (Größe des Rechtecks in Bildpunkten).
    subroutine ensure_viewport_texture(self, device, width, height)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: width, height

        type(sdl_gpu_texture_create_info) :: info

        if (c_associated(self%viewport_texture) .and. self%viewport_texture_width == width .and. &
            self%viewport_texture_height == height) return
        if (c_associated(self%viewport_texture)) call sdl_release_gpu_texture(device, self%viewport_texture)
        self%viewport_texture = c_null_ptr
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = self%color_format
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        self%viewport_texture = sdl_create_gpu_texture(device, info)
        self%viewport_texture_width = width
        self%viewport_texture_height = height
    end subroutine ensure_viewport_texture

    ! Tiefe in der Größe des Ziels für den Durchgang der Oberfläche; die Pipelines von Text und Kästen nennen ein
    ! Tiefenformat, ohne die Tiefe zu prüfen oder zu schreiben.
    subroutine ensure_overlay_depth(self, device, width, height)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: width, height

        type(sdl_gpu_texture_create_info) :: info

        if (c_associated(self%overlay_depth) .and. self%overlay_depth_width == width .and. &
            self%overlay_depth_height == height) return
        if (c_associated(self%overlay_depth)) call sdl_release_gpu_texture(device, self%overlay_depth)
        self%overlay_depth = c_null_ptr
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = self%depth_format
        info%usage = SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        self%overlay_depth = sdl_create_gpu_texture(device, info)
        self%overlay_depth_width = width
        self%overlay_depth_height = height
    end subroutine ensure_overlay_depth

    ! Größe der Szene in Bildpunkten für ein Ziel width x height. reference_height ist die Höhe des Fensters, auf
    ! die sich eine feste Höhe bezieht (für das Fenster selbst seine eigene; ein Foto anderer Größe nennt die des
    ! Fensters und bekommt so dasselbe Verhältnis). Mit Anteil 1 und ohne feste Höhe genau width und height.
    pure function scene_extent(share, lines, width, height, reference_height) result(extent)
        real(c_float), intent(in) :: share
        integer, intent(in) :: lines, width, height, reference_height
        integer :: extent(2)

        real(c_float) :: factor

        factor = share
        if (lines > 0) factor = real(lines, c_float) / real(max(reference_height, 1), c_float)
        extent = [width, height]
        if (factor >= 1.0_c_float) return
        factor = max(factor, 1.0_c_float / real(max(height, 1), c_float))
        extent = [max(nint(real(width, c_float) * factor), 1), max(nint(real(height, c_float) * factor), 1)]
    end function scene_extent

    ! Platz eines Auftrags im ersten Index von material_pipelines: deckend, durchsichtig, addierend, je ohne und mit
    ! Haut, und 7 für gehäutetes Abdunkeln; 8..11 dieselben Hautmischarten mit gewichteten Normalen; 12..23
    ! Zielfarbmischung.
    pure function material_slot_of(batch) result(slot)
        type(draw_batch), intent(in) :: batch
        integer :: slot

        slot = 1
        if (batch%transparent) slot = 3
        if (batch%additive) slot = 5
        if (batch%skinned) slot = slot + 1
        if (batch%skinned .and. batch%surface(4) == -2.0_c_float) slot = 7
        if (batch%skinned .and. batch%mesh%weighted_skin_normals) then
            select case (slot)
            case (2); slot = 8
            case (4); slot = 9
            case (6); slot = 10
            case (7); slot = 11
            end select
        end if
        ! Je neue Mischart: starr, Haut, Haut mit direkten gewichteten Normalen.
        if (batch%destination_blend > 0) then
            slot = 12 + 3 * (batch%destination_blend - 1)
            if (batch%skinned) then
                slot = slot + 1
                if (batch%mesh%weighted_skin_normals) slot = slot + 1
            end if
        end if
    end function material_slot_of

    ! Ob ein Auftrag mit Parallax gezeichnet wird: nur mit Höhe, deckend, beleuchtet, starr, ohne Verformungen,
    ! Bewuchs, eigene UV je Karte, UV-Programme oder Luftbild. Was sich nach dem Bestimmen der Teile ändert
    ! (Mischart, unbeleuchtet), fällt hier still auf den Weg ohne Parallax zurück.
    pure function parallax_active(batch) result(active)
        type(draw_batch), intent(in) :: batch
        logical :: active

        active = .false.
        if (.not. c_associated(batch%parallax%height)) return
        if (batch%transparent .or. batch%additive .or. batch%skinned) return
        if (batch%surface(4) /= 0.0_c_float .or. batch%specular(5) > 0.5_c_float) return
        if (batch%mesh%morph_count /= 0 .or. batch%mesh%uv_maps .or. uv_programmed(batch)) return
        if (batch%separate_camera .or. batch%sway /= 0.0_c_float .or. batch%fade_far /= 0.0_c_float) return
        active = .true.
    end function parallax_active

    ! Ob ein Auftrag UV- oder Farbprogramme hat (Wort 9 nennt das Farbprogramm) und damit eine *_uvprog- oder
    ! *_uvspec-Pipeline braucht.
    pure logical function uv_programmed(batch) result(yes)
        type(draw_batch), intent(in) :: batch
        yes = any(batch%uv_program(1:3) /= 0) .or. batch%uv_program(9) /= 0
    end function uv_programmed

    ! Der Auftrag liest die Tiefenkopie (scene-depth, scene-distance; clip und projection brauchen sie nicht). Nur
    ! durchscheinend gezeichnete Teile haben sie: Ein deckender Teil kann die Tiefe, in die er schreibt, nicht zugleich
    ! lesen; das Laden weist solche Teile ab, und ein erst im Lauf auf deckend umgestellter Teil fällt hier auf den
    ! gewöhnlichen Weg zurück (die Operationen liefern dann ihr Fehlerergebnis).
    pure logical function scene_depth_active(batch) result(active)
        type(draw_batch), intent(in) :: batch
        active = batch%transparent .and. btest(batch%uv_program(9), SCENE_DEPTH_BIT)
    end function scene_depth_active

    ! Platz eines Auftrags in der UV-Achse von material_pipelines. 1 ohne eigene UV-Lage, 2 mit, 3 und 5
    ! UV-Programme (Stufe des Interpreters 0 und 1), 4 Parallax, 6 und 7 dieselben Programmfälle mit Szenentiefe. Ob
    ! POM gilt, entscheidet der Aufrufer (parallax_active schließt Programmautfräge aus).
    pure integer function program_pipeline_index(batch, depth_available) result(index)
        type(draw_batch), intent(in) :: batch
        ! Ob die Tiefenkopie dieses Bildes vorliegt; ohne sie gibt es keine Variante mit dem Tiefensampler.
        logical, intent(in) :: depth_available
        logical :: extended

        index = merge(2, 1, batch%mesh%uv_maps)
        if (.not. uv_programmed(batch)) return
        extended = btest(batch%uv_program(9), 21)
        if (depth_available .and. scene_depth_active(batch)) then
            index = merge(7, 6, extended)
            if (btest(batch%uv_program(9), PROCEDURAL_BIT)) index = 9
        else
            index = merge(5, 3, extended)
            if (btest(batch%uv_program(9), PROCEDURAL_BIT)) index = 8
        end if
    end function program_pipeline_index

    ! Stufe des Interpreters (SpecId 0 der *_uvprog-Shader) zum Platz der UV-Achse: 1 für 5 und 7, 2 für 8 und 9,
    ! sonst 0 (ungepatcht).
    pure integer function program_level(index) result(level)
        integer, intent(in) :: index
        level = 0
        if (index == 5 .or. index == 7) level = 1
        if (index == 8 .or. index == 9) level = 2
    end function program_level

    ! Sampler des Abhängigkeitsplatzes aus dem Vorrat: wrap_u, wrap_v 1 wiederholen, 2 Rand, 3 spiegeln; nearest
    ! nächster Nachbar statt linear; mips mit Mipmaps, sonst nur Stufe 0; mip_nearest wählt die Mipstufe
    ! unabhängig vom Filter (sonst folgt sie dem Filter). Parallax nimmt (1, 1, linear, mit Mips); die abhängige
    ! Abtastung der UV-Programme wählt je Karte.
    function dependent_sampler(self, wrap_u, wrap_v, nearest, mips, mip_nearest, anisotropy) result(sampler)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: wrap_u, wrap_v
        logical, intent(in) :: nearest, mips, mip_nearest
        integer, intent(in), optional :: anisotropy
        type(c_ptr) :: sampler
        type(sdl_gpu_sampler_create_info) :: info
        integer :: f, m, n, a, requested

        f = merge(2, 1, nearest)
        m = merge(1, 2, mips)
        n = merge(2, 1, mip_nearest)
        requested = 0
        if (present(anisotropy)) requested = anisotropy
        a = 1
        select case (requested)
        case (2); a = 2
        case (4); a = 3
        case (8); a = 4
        case (16); a = 5
        case (0)
        case default
            error stop 'Ungültige Anisotropie im Materialauftrag'
        end select
        sampler = self%dependent_samplers(wrap_u, wrap_v, f, m, n, a)
        if (c_associated(sampler)) return
        info = map_sampler_info(wrap_u, wrap_v, nearest, mips, requested, mip_nearest)
        sampler = sdl_create_gpu_sampler(self%device, info)
        if (.not. c_associated(sampler)) then
            print '(2a)', "Abhängigkeitsplatz: Sampler fehlt: ", sdl_get_error()
            if (requested > 0) error stop 'Materialkarten-Sampler konnte nicht angelegt werden'
        end if
        self%dependent_samplers(wrap_u, wrap_v, f, m, n, a) = sampler
        if (a > 1) then
            if (.not. self%anisotropy_reported(a - 1)) then
                print '(a,i0,a)', 'Materialkarten-Sampler: Anisotropie angefordert ', requested, &
                    '; wirksam: unbekannt, von Vulkan begrenzt.'
                self%anisotropy_reported(a - 1) = .true.
            end if
        end if
    end function dependent_sampler

    subroutine release_dependent_samplers(self, device)
        type(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer :: a, b, f, m, n, level

        do level = 1, 5
            do n = 1, 2
                do m = 1, 2
                    do f = 1, 2
                        do b = 1, 4
                            do a = 1, 4
                                if (c_associated(self%dependent_samplers(a, b, f, m, n, level))) &
                                    call sdl_release_gpu_sampler(device, self%dependent_samplers(a, b, f, m, n, level))
                            end do
                        end do
                    end do
                end do
            end do
        end do
        self%dependent_samplers = c_null_ptr
        self%anisotropy_reported = .false.
    end subroutine release_dependent_samplers

    ! Platz eines Netzes im dritten Index von material_pipelines: 1 ohne Tangenten, 2 mit, 3 mit interpoliertem w.
    pure function tangent_slot(mesh) result(slot)
        type(gpu_mesh), intent(in) :: mesh
        integer :: slot

        slot = 1
        if (mesh%tangented) slot = 2
        if (mesh%tangented .and. mesh%tangent_interpolated) slot = 3
    end function tangent_slot

    ! Einstellungen des Abschlusses für Szene und Kamera eines Bildes, ohne die Lage der Pixelansicht (draw_scene) und
    ! ohne Flares (prepare_flares). vision_in_window: Der Fensterdurchgang filtert und rechnet dann auch das Gamma.
    function post_settings_of(self, camera, scene, vision_in_window) result(settings)
        class(scene_renderer), intent(in) :: self
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        logical, intent(in) :: vision_in_window
        type(post_settings) :: settings

        settings%border = scene%border
        settings%view_blur = scene%view_blur
        settings%afterimage = scene%afterimage
        settings%afterimage_stamp = scene%afterimage_stamp
        settings%exposure = scene%lights%exposure
        settings%tone_mapping = scene%lights%tone_mapping
        settings%tone_look = scene%lights%tone_look
        settings%color = scene%lights%color
        settings%looks = scene%looks
        settings%simulation_step = scene%simulation_step
        settings%pixel_mode = self%scene_pixels(3)
        settings%pixel_border = self%scene_border
        settings%edge_filter = scene%lights%edge_filter
        settings%sharpening = scene%lights%sharpening
        ! Filtert der Fensterdurchgang, rechnet er nach dem Filter auch das Gamma (vision_window).
        settings%display_gamma = merge(1.0_c_float, scene%display_gamma, vision_in_window)
        settings%display_gamma_ui = scene%display_gamma_ui
        settings%color_vision = merge(0, scene%color_vision, vision_in_window)
        settings%color_vision_mode = scene%color_vision_mode
        settings%color_vision_strength = scene%color_vision_strength
        settings%color_vision_ui = scene%color_vision_ui
        settings%bloom_strength = scene%lights%bloom_strength
        settings%bloom_threshold = scene%lights%bloom_threshold
        ! Die Maske wird erst hier nachgesehen: Der Auftrag trägt keinen Zeiger, der veralten könnte.
        settings%lens_dirt = scene%lights%lens_dirt
        settings%lens_dirt_mask = lens_dirt_mask%texture
        settings%lens_dirt_sampler = lens_dirt_mask%sampler
        settings%occlusion_strength = scene%lights%occlusion_strength
        settings%exposure_adaptation=scene%lights%exposure_adaptation
        settings%auto_exposure = scene%lights%auto_exposure
        settings%exposure_least = scene%lights%exposure_least
        settings%exposure_most = scene%lights%exposure_most
        settings%frame_seconds = scene%frame_seconds
        settings%still = self%still
        if (camera%ortho .or. any(self%viewport_enabled)) then
            settings%auto_exposure = .false.
            settings%exposure_adaptation%enabled = .false.
            settings%afterimage = 0.0_c_float
        end if
        if (camera%ortho) then
            settings%occlusion_strength = 0.0_c_float
            settings%view_blur = 0.0_c_float
            settings%afterimage = 0.0_c_float
        end if
    end function post_settings_of

    ! Legt die Pipeline erweiterter Materialien eines Auftrags beim ersten Gebrauch an (Interpreter der UV-Programme,
    ! wenn er keine spezialisierte hat; mit Mehrfachabtastung nur für Durchsichtiges), dazu den Vorrat der Programme
    ! nach einer Änderung. draw_scene und prepare_frame rufen es in derselben Reihenfolge.
    subroutine batch_material_pipeline(self, scene, batch, use_air, depth_copy, msaa)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene
        type(draw_batch), intent(in) :: batch
        logical, intent(in) :: use_air, depth_copy, msaa

        logical :: use_maps, programmed, parallax
        integer :: material_slot, tangent_index, map_index, emission_index, uv_index, air_index

        use_maps = batch%specular_mapped .or. batch%specular_color_mapped
        programmed = uv_programmed(batch)
        parallax = parallax_active(batch)
        if (.not. use_maps .and. .not. batch%mesh%tangented .and. .not. batch%emissive_mapped &
            .and. .not. batch%mesh%uv_maps .and. .not. programmed .and. .not. parallax &
            .and. .not. (batch%skinned .and. batch%mesh%weighted_skin_normals) &
            .and. batch%destination_blend == 0) return
        ! Der Vorrat der UV-Programme: nur, wenn ein Auftrag ihn braucht, und nur nach einer Änderung.
        if (programmed .and. self%uv_program_version /= scene%uv_program_version) &
            call upload_uv_programs(self, scene)
        ! Mit spezialisierter Pipeline (oben angelegt) braucht der Auftrag den Interpreter nicht.
        if (programmed) then
            if (c_associated(uv_special_of(self, batch, use_air, depth_copy))) return
        end if
        material_slot = material_slot_of(batch)
        tangent_index = tangent_slot(batch%mesh)
        map_index = merge(2, 1, use_maps)
        emission_index = merge(2, 1, batch%emissive_mapped)
        uv_index = program_pipeline_index(batch, depth_copy)
        if (parallax) uv_index = 4
        air_index = merge(2, 1, use_air)
        ! Mit Mehrfachabtastung zeichnet Deckendes mit seiner Fassung dafür (msaa_pipeline_of, beim ersten Gebrauch).
        if (msaa .and. .not. batch%transparent) return
        if (.not. self%material_pipeline_tried(material_slot, air_index, tangent_index, map_index, emission_index, &
                                               uv_index)) then
            self%material_pipeline_tried(material_slot, air_index, tangent_index, map_index, emission_index, &
                                         uv_index) = .true.
            self%material_pipelines(material_slot, air_index, tangent_index, map_index, emission_index, uv_index) = &
                create_pipeline(self%device, SCENE_FORMAT, SCENE_FORMAT, self%depth_format, &
                    batch%transparent, batch%skinned, additive=batch%additive, atmosphere=use_air, &
                    destination_blend=batch%destination_blend, &
                    multiply=material_slot == 7 .or. material_slot == 11, &
                    tangents=batch%mesh%tangented, specular_maps=use_maps, &
                    emissive_map=batch%emissive_mapped, interpolated_handedness=batch%mesh%tangent_interpolated, &
                    map_uvs=batch%mesh%uv_maps, uv_programs=programmed, parallax=parallax, &
                    weighted_skin_normals=batch%mesh%weighted_skin_normals, &
                    uv_level=program_level(uv_index), &
                    scene_depth=uv_index == 6 .or. uv_index == 7 .or. uv_index == 9)
            if (.not. c_associated(self%material_pipelines(material_slot, air_index, tangent_index, map_index, &
                                                           emission_index, uv_index))) &
                print '(a)', "Renderer: Pipeline für erweiterte glTF-Materialien fehlt; betroffene Aufträge entfallen."
        end if
    end subroutine batch_material_pipeline

    ! Zeichnet einen Frame ins Fenster: die Aufträge der Szene und darüber die Beschriftungen aus overlay.
    function draw(self, window, camera, scene, clear_color, overlay, secondary) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(game_window), intent(in) :: window
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(inout) :: overlay
        type(secondary_ref), intent(in), optional :: secondary(:)
        logical :: ok
        logical :: secondary_ok

        type(c_ptr) :: command_buffer, swapchain_texture, target, pass, canvas
        type(sdl_gpu_color_target_info) :: window_target
        type(sdl_gpu_texture_sampler_binding) :: shown(1)
        type(sdl_gpu_texture_create_info) :: info
        integer(uint32) :: width, height
        integer(c_int64_t) :: shadow_started, shadow_finished, clock_rate
        logical :: main_viewport

        swapchain_texture = c_null_ptr
        camera_draw_counts = 0
        camera_counts_known = .false.
        secondary_ok = .true.
        ok = .false.
        ! Mit 3D-Rechteck bereitet draw_viewport die Oberfläche erst nach dem Zeichnen der Rechtecke auf: Dann stehen
        ! die fertigen Bilder der Rechtecke schon als Textur fest, die Kästen mit Ansicht zeigen.
        main_viewport = self%viewport_active
        ! Vor dem Holen der Swapchain-Textur legt das Bild an, was es braucht; dauert das, steht der Ladehinweis.
        call hint_prepare_begin()
        ! Beim ersten Bild mit einer Maske bekommt die Tiefe ihre Schablone (einmalige Neuanlage).
        call self%ensure_stencil(window)
        call self%ensure_point_atlas(window, scene)
        call prepare_frame(self, camera, scene, overlay, secondary)
        call hint_prepare_end()
        call hint_frame_begin()
        command_buffer = sdl_acquire_gpu_command_buffer(window%gpu_device())
        self%gpu_wait_seconds = 0.0_c_double
        if (c_associated(command_buffer)) then
            call system_clock(shadow_started, clock_rate)
            ok = sdl_wait_and_acquire_gpu_swapchain_texture(command_buffer, window%sdl_window(), swapchain_texture, &
                                                            width, height)
            call system_clock(shadow_finished)
            self%gpu_wait_seconds = real(shadow_finished - shadow_started, c_double) / real(clock_rate, c_double)
            ! Bei minimiertem Fenster gibt es keine Swapchain-Textur; der Frame wird dann leer abgeschickt.
            if (ok .and. c_associated(swapchain_texture)) then
                self%window_height = int(height)
                ! Mit Rechteck legt draw_viewport die Zwischenbilder in dessen Größe an; ohne Rechteck in der des Ziels.
                if (.not. self%viewport_active) &
                    ok = self%ensure_depth_texture(window%gpu_device(), int(width), int(height),scene%pixel_scroll)
                if (ok .and. .not. present(secondary) .and. .not. main_viewport) call overlay%prepare(command_buffer)
                if (ok) call self%prepare_instances(command_buffer, scene)
                self%shadow_seconds = 0.0_c_double
                if (ok) then
                    call system_clock(shadow_started, clock_rate)
                    call self%draw_shadow_map(command_buffer, scene)
                    call system_clock(shadow_finished)
                    self%shadow_seconds = real(shadow_finished - shadow_started, c_double) / real(clock_rate, c_double)
                end if
                if (ok .and. present(secondary)) then
                    secondary_ok = draw_views(self, command_buffer, secondary, overlay)
                    ! Mit 3D-Rechteck im Hauptfenster bereitet draw_viewport die Oberfläche auf; eine zweite
                    ! Aufbereitung hier setzte die Zähler von box-stat auf null zurück.
                    if (ok .and. .not. main_viewport) call overlay%prepare(command_buffer)
                end if
                target = swapchain_texture
                if (ok .and. c_associated(self%present_pipeline)) then
                    ! Fenster ohne lineare Swapchain: erst in ein Zwischenbild, dessen Format die Farben umrechnet.
                    if (.not. c_associated(self%present_texture) .or. self%present_width /= int(width) &
                        .or. self%present_height /= int(height)) then
                        if (c_associated(self%present_texture)) call sdl_release_gpu_texture(self%device, self%present_texture)
                        info%type = SDL_GPU_TEXTURETYPE_2D
                        info%format = self%color_format
                        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
                        info%width = width
                        info%height = height
                        info%layer_count_or_depth = 1
                        info%num_levels = 1
                        self%present_texture = sdl_create_gpu_texture(self%device, info)
                        self%present_width = int(width)
                        self%present_height = int(height)
                    end if
                    target = self%present_texture
                    ok = c_associated(target)
                end if
                if (ok) then
                    ! Mit Szenenrechteck und Farbfilter samt Oberfläche entsteht das Fenster erst im Zwischenbild
                    ! des Filters, der es danach ins Ziel filtert (im Vollbild filtert der Abschluss selbst).
                    canvas = target
                    self%vision_in_window = .false.
                    if (self%viewport_active .and. scene%color_vision > 0 .and. scene%color_vision_ui .and. &
                        scene%color_vision_strength > 0.0_c_float) then
                        canvas = self%effects%window_canvas(int(width), int(height))
                        self%vision_in_window = c_associated(canvas)
                        if (.not. self%vision_in_window) canvas = target
                    end if
                    if (self%viewport_active) then
                        ok = self%draw_viewport(command_buffer, canvas, int(width), int(height), camera, scene, &
                                                clear_color, overlay)
                    else
                        call self%draw_scene(command_buffer, target, int(width), int(height), camera, scene, &
                                             clear_color, overlay)
                    end if
                    if (ok .and. self%vision_in_window) call self%effects%vision_window(command_buffer, target, &
                        scene%color_vision, scene%color_vision_mode, scene%color_vision_strength, scene%display_gamma)
                    self%vision_in_window = .false.
                end if
                if (ok .and. c_associated(self%present_pipeline)) then
                    window_target%texture = swapchain_texture
                    window_target%load_op = SDL_GPU_LOADOP_DONT_CARE
                    window_target%store_op = SDL_GPU_STOREOP_STORE
                    shown(1)%texture = self%present_texture
                    shown(1)%sampler = self%exact_sampler
                    pass = begin_render_pass(command_buffer, window_target, 1_uint32, c_null_ptr)
                    call sdl_bind_gpu_graphics_pipeline(pass, self%present_pipeline)
                    call bind_fragment_samplers(pass, 0_uint32, shown, 1_uint32)
                    call sdl_draw_gpu_primitives(pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
                    call sdl_end_gpu_render_pass(pass)
                end if
            end if
            if (ok) ok = sdl_submit_gpu_command_buffer(command_buffer)
        end if
        call hint_frame_end()
        ok = ok .and. secondary_ok
        if (.not. ok .and. present(secondary)) call drop_views(self, secondary, overlay)
        if (.not. ok) print '(2a)', "Frame: ", sdl_get_error()
    end function draw

    ! Zeichnet die Szene in das Rechteck des Ziels und die Oberfläche darüber in der Auflösung des ganzen Ziels.
    ! Die Zwischenbilder der Szene entstehen in der Größe des Rechtecks, die Kamera mit dessen Seitenverhältnis (der
    ! Aufrufer hat engine_collect_scene schon mit diesem Seitenverhältnis fahren lassen). Das fertige Bild wird 1:1 in
    ! das Rechteck kopiert; so gleicht es dem Bild eines Fensters genau dieser Größe. Danach kommt die Oberfläche,
    ! einschließlich des Rechtecks selbst, über das ganze Fenster. Zeigt ein Kasten das Bild eines Rechtecks, entfällt
    ! die Kopie; der Kasten zeichnet es an seiner Stelle in der Reihenfolge der Oberfläche, und die Oberfläche wird erst
    ! danach aufbereitet (die Texturen stehen dann fest).
    function draw_viewport(self, command_buffer, target, target_width, target_height, camera, scene, clear_color, overlay) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, target
        integer, intent(in) :: target_width, target_height
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(inout) :: overlay
        logical :: ok

        ok = self%render_viewport(command_buffer, target, target_width, target_height, camera, scene, clear_color, &
                                  overlay)
        if (.not. ok) return
        call overlay%prepare(command_buffer)
        ok = self%draw_surface(command_buffer, target, target_width, target_height, overlay)
    end function draw_viewport

    subroutine set_extra_viewports(self, rects, cameras, scenes, active)
        class(scene_renderer), intent(inout) :: self
        real(c_float), intent(in) :: rects(4, 3)
        type(camera_view), intent(in) :: cameras(3)
        type(frame_scene), intent(in) :: scenes(3)
        logical, intent(in) :: active(3)

        integer :: i

        ! Ein abgeschalteter Zusatzplatz gibt seine Ziele sofort frei.
        do i = 1, 3
            if (.not. active(i)) call release_viewport_targets(self, self%viewport_sets(i))
        end do
        self%viewport_rects = rects
        self%viewport_cameras = cameras
        self%viewport_scenes = scenes
        self%viewport_enabled = active
        self%viewport_active = any(active) .or. all(self%viewport_rect(3:4) > 0.0_c_float)
    end subroutine set_extra_viewports

    function render_viewport(self, command_buffer, target, target_width, target_height, camera, scene, &
                             clear_color, overlay) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, target
        integer, intent(in) :: target_width, target_height
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(inout) :: overlay
        logical :: ok
        real(c_float) :: saved_rect(4)
        integer :: i

        if (any(self%viewport_enabled)) then
            call self%prepare_instances(command_buffer, scene)
            call self%draw_shadow_map(command_buffer, scene)
        end if
        ! Plätze, die diesmal nicht gezeichnet werden, zeigen kein Bild; ein unveränderter Zeiger kostet nichts.
        if (.not. all(self%viewport_rect(3:4) > 0.0_c_float)) call overlay%boxes%set_viewport_image(1, c_null_ptr)
        do i = 1, 3
            if (.not. self%viewport_enabled(i)) call overlay%boxes%set_viewport_image(i + 1, c_null_ptr)
        end do
        ok = .true.
        if (all(self%viewport_rect(3:4) > 0.0_c_float)) &
            ok = render_one_viewport(self, command_buffer, target, target_width, target_height, camera, scene, &
                                     clear_color, overlay, 1)
        if (.not. ok) return
        if (.not. any(self%viewport_enabled)) return
        saved_rect = self%viewport_rect
        do i = 1, 3
            if (.not. self%viewport_enabled(i)) cycle
            self%viewport_rect = self%viewport_rects(:, i)
            call self%prepare_instances(command_buffer, self%viewport_scenes(i))
            call self%draw_shadow_map(command_buffer, self%viewport_scenes(i))
            call enter_viewport_targets(self, self%viewport_sets(i))
            ok = render_one_viewport(self, command_buffer, target, target_width, target_height, &
                self%viewport_cameras(i), self%viewport_scenes(i), clear_color, overlay, i + 1)
            call swap_viewport_targets(self, self%viewport_sets(i))
            if (.not. ok) exit
        end do
        self%viewport_rect = saved_rect
    end function render_viewport

    ! Tauscht die Ziele des Renderers (die von Platz 1) mit einem Satz eines Zusatzplatzes; zweimal gerufen ist
    ! alles wie vorher.
    subroutine swap_viewport_targets(self, set)
        class(scene_renderer), intent(inout) :: self
        type(viewport_targets), intent(inout) :: set

        call swap_pointer(self%viewport_texture, set%viewport_texture)
        call swap_integer(self%viewport_texture_width, set%viewport_texture_width)
        call swap_integer(self%viewport_texture_height, set%viewport_texture_height)
        call swap_pointer(self%depth_texture, set%depth_texture)
        call swap_pointer(self%scene_texture, set%scene_texture)
        call swap_pointer(self%volume_texture, set%volume_texture)
        call swap_pointer(self%reflect_texture, set%reflect_texture)
        call swap_pointer(self%surface_texture, set%surface_texture)
        call swap_integer(self%depth_width, set%depth_width)
        call swap_integer(self%depth_height, set%depth_height)
        call swap_integer(self%target_width, set%target_width)
        call swap_integer(self%target_height, set%target_height)
        call swap_pointer(self%msaa_color, set%msaa_color)
        call swap_pointer(self%msaa_surface, set%msaa_surface)
        call swap_pointer(self%msaa_depth_bits, set%msaa_depth_bits)
        call swap_pointer(self%msaa_depth, set%msaa_depth)
        call swap_pointer(self%settled_surface, set%settled_surface)
        call swap_pointer(self%settled_depth, set%settled_depth)
        call swap_pointer(self%msaa_packed, set%msaa_packed)
        call swap_integer(self%msaa_made, set%msaa_made)
        call swap_pointer(self%scene_depth_copy(1), set%depth_copy)
        call swap_pointer(self%scene_depth_source(1), set%depth_source)
        call swap_integer(self%scene_depth_size(1, 1), set%depth_size(1))
        call swap_integer(self%scene_depth_size(2, 1), set%depth_size(2))
        call self%effects%swap_targets(set%post)
    end subroutine swap_viewport_targets

    ! Setzt den Satz eines Zusatzplatzes ein. Wurde er mit anderen Abtastungen oder einem anderen Tiefenformat
    ! angelegt, wird er vorher freigegeben, damit ensure_depth_texture ihn in diesem Bild neu anlegt.
    subroutine enter_viewport_targets(self, set)
        class(scene_renderer), intent(inout) :: self
        type(viewport_targets), intent(inout) :: set

        if (set%samples /= self%target_samples .or. set%depth_format /= self%depth_format) &
            call release_viewport_targets(self, set)
        set%samples = self%target_samples
        set%depth_format = self%depth_format
        call swap_viewport_targets(self, set)
    end subroutine enter_viewport_targets

    ! Gibt alle Ziele eines Satzes frei (die von Platz 1 bleiben).
    subroutine release_viewport_targets(self, set)
        class(scene_renderer), intent(inout) :: self
        type(viewport_targets), intent(inout) :: set

        if (.not. c_associated(self%device)) return
        call drop(set%viewport_texture)
        call drop(set%depth_texture)
        call drop(set%scene_texture)
        call drop(set%volume_texture)
        call drop(set%reflect_texture)
        call drop(set%surface_texture)
        call drop(set%msaa_color)
        call drop(set%msaa_surface)
        call drop(set%msaa_depth_bits)
        call drop(set%msaa_depth)
        call drop(set%settled_surface)
        call drop(set%settled_depth)
        call drop(set%msaa_packed)
        set%msaa_made = 1
        call drop(set%depth_copy)
        set%depth_source = c_null_ptr
        set%depth_size = 0
        set%viewport_texture_width = 0
        set%viewport_texture_height = 0
        set%depth_width = 0
        set%depth_height = 0
        set%target_width = 0
        set%target_height = 0
        set%samples = 0
        set%depth_format = 0
        call self%effects%release_targets(set%post, self%device)
    contains
        subroutine drop(texture)
            type(c_ptr), intent(inout) :: texture
            if (c_associated(texture)) call sdl_release_gpu_texture(self%device, texture)
            texture = c_null_ptr
        end subroutine drop
    end subroutine release_viewport_targets

    pure subroutine swap_pointer(a, b)
        type(c_ptr), intent(inout) :: a, b
        type(c_ptr) :: held
        held = a
        a = b
        b = held
    end subroutine swap_pointer

    pure subroutine swap_integer(a, b)
        integer, intent(inout) :: a, b
        integer :: held
        held = a
        a = b
        b = held
    end subroutine swap_integer

    ! Die Szene in viewport_texture in der Größe des Rechtecks (in Bildpunkten eines Ziels target_width x
    ! target_height) und 1:1 in das Rechteck des Ziels.
    function render_one_viewport(self, command_buffer, target, target_width, target_height, camera, scene, clear_color, &
                             overlay, place) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, target
        integer, intent(in) :: target_width, target_height
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(inout) :: overlay
        integer, intent(in) :: place
        logical :: ok

        type(sdl_gpu_texture_location) :: source, destination
        type(c_ptr) :: copy_pass
        integer :: area(4), skip_x, skip_y, copy_x, copy_y, copy_width, copy_height

        area = viewport_pixels(self%viewport_rect, target_width, target_height, scene_texture=.true.)
        ! Liegt das Rechteck (ganz oder teilweise) außerhalb des Ziels, wird nur der Teil im Ziel kopiert; liegt nichts
        ! im Ziel, entfällt auch das Zeichnen (vkCmdCopyImage verlangt Ziellagen innerhalb des Bildes).
        skip_x = max(0, -area(1))
        skip_y = max(0, -area(2))
        copy_x = max(area(1), 0)
        copy_y = max(area(2), 0)
        copy_width = min(area(3) - skip_x, target_width - copy_x)
        copy_height = min(area(4) - skip_y, target_height - copy_y)
        ! Liegt das Rechteck ganz außerhalb des Ziels, entfällt die Kopie — aber nur, wenn auch kein Kasten das Bild
        ! zeigt: Der Kasten steht im Ziel und braucht die Textur, sonst fiele sie aus (beim ersten Aufbau schwarz).
        if ((copy_width <= 0 .or. copy_height <= 0) .and. &
            .not. viewport_box_shown(overlay, place, target_width, target_height)) then
            ok = .true.
            return
        end if
        call self%ensure_viewport_texture(self%device, area(3), area(4))
        ok = c_associated(self%viewport_texture)
        if (ok) ok = self%ensure_depth_texture(self%device, area(3), area(4),scene%pixel_scroll)
        if (ok) call self%draw_scene(command_buffer, self%viewport_texture, area(3), area(4), camera, scene, &
                                     clear_color, overlay, draw_overlay=.false.)
        if (.not. ok) return

        ! Ein Kasten zeigt das fertige Bild an seiner Stelle in der Reihenfolge der Oberfläche; dann entfällt die Kopie ins
        ! Ziel (sonst stünde es doppelt und vor der Oberfläche).
        call overlay%boxes%set_viewport_image(place, self%viewport_texture)
        if (overlay%boxes%viewport_shown(place, overlay%surface_units(target_width, target_height))) return
        ! Nichts von der Textur liegt im Ziel (der Kasten allein zeigt sie): keine Kopie.
        if (copy_width <= 0 .or. copy_height <= 0) then
            ok = .true.
            return
        end if

        ! Das fertige Bild des Rechtecks 1:1 in das Ziel kopieren; keine Abtastung, kein Umrechnen.
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        source%texture = self%viewport_texture
        source%mip_level = 0
        source%layer = 0
        source%x = int(skip_x, uint32)
        source%y = int(skip_y, uint32)
        source%z = 0
        destination%texture = target
        destination%mip_level = 0
        destination%layer = 0
        destination%x = int(copy_x, uint32)
        destination%y = int(copy_y, uint32)
        destination%z = 0
        call sdl_copy_gpu_texture_to_texture(copy_pass, source, destination, int(copy_width, uint32), &
                                             int(copy_height, uint32), 1_uint32, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
    end function render_one_viewport

    ! Ob ein Kasten das Bild dieses Rechtecks zeigt (nur dann bindet der Renderer es an Kästen statt zu kopieren).
    ! Liegt das Rechteck ganz außerhalb des Ziels, braucht der Kasten die Textur trotzdem.
    logical function viewport_box_shown(overlay, place, width, height) result(shown)
        type(text_layer), intent(in) :: overlay
        integer, intent(in) :: place, width, height

        shown = overlay%boxes%viewport_shown(place, overlay%surface_units(width, height))
    end function viewport_box_shown

    ! Die Oberfläche (Text, Kästen, Zeichnungen) über dem ganzen Ziel, über das Vorhandene. Ihre Pipelines nennen ein
    ! Tiefenformat, prüfen und schreiben die Tiefe aber nicht; die Tiefe dient nur der Verträglichkeit des Durchgangs.
    function draw_surface(self, command_buffer, target, target_width, target_height, overlay) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, target
        integer, intent(in) :: target_width, target_height
        type(text_layer), intent(inout) :: overlay
        logical :: ok

        type(sdl_gpu_color_target_info) :: color_target
        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(c_ptr) :: render_pass

        call self%ensure_overlay_depth(self%device, target_width, target_height)
        ok = c_associated(self%overlay_depth)
        if (.not. ok) return
        color_target%texture = target
        color_target%load_op = SDL_GPU_LOADOP_LOAD
        color_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%texture = self%overlay_depth
        depth_target%load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        render_pass = sdl_begin_gpu_render_pass(command_buffer, color_target, 1_uint32, depth_target)
        ok = c_associated(render_pass)
        if (ok) then
            call overlay%draw(command_buffer, render_pass, target_width, target_height)
            call sdl_end_gpu_render_pass(render_pass)
        end if
    end function draw_surface

    ! Sorgt für die Zwischenbilder der Szene (Farbe, Tiefe und alles daraus) zu einem Ziel der Größe
    ! target_width x target_height: in dessen Größe oder, mit einer Auflösung der Szene, kleiner. Ändert sich die
    ! Größe des Ziels oder die Auflösung, werden sie neu angelegt.
    function ensure_depth_texture(self, device, target_width, target_height,scroll) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: target_width, target_height
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info
        integer :: extent(2), width, height
        logical, optional, intent(in) :: scroll

        extent = scene_extent(self%scene_share, self%scene_lines, target_width, target_height, &
                              merge(self%window_height, target_height, self%window_height > 0))
        if (self%scene_pixels(3) > 0) then
            extent = pixel_extent(self%scene_pixels,[target_width,target_height])
            if (present(scroll)) then
                if (scroll .and. maxval(extent)<=PIXEL_LIMIT-2) extent=extent+2
            end if
        end if
        width = extent(1)
        height = extent(2)
        ok = c_associated(self%depth_texture) .and. width == self%depth_width .and. height == self%depth_height &
             .and. target_width == self%target_width .and. target_height == self%target_height
        ! Mehrfachabtastung: Ändert sich nur die Zahl der Abtastungen, kommen nur deren Ziele neu.
        if (ok) then
            ! Auch wenn ein anderer Platz die Pipelines schon umgestellt hat (target_samples): Die Ziele dieses Platzes
            ! gehören zu msaa_made.
            if (self%samples /= self%target_samples .or. self%samples /= self%msaa_made) &
                call ensure_msaa_targets(self, device, width, height)
            return
        end if
        self%target_width = target_width
        self%target_height = target_height

        if (c_associated(self%depth_texture)) call sdl_release_gpu_texture(device, self%depth_texture)
        if (c_associated(self%scene_texture)) call sdl_release_gpu_texture(device, self%scene_texture)
        if (c_associated(self%volume_texture)) call sdl_release_gpu_texture(device, self%volume_texture)
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = SCENE_FORMAT
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_COLOR_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
        info%width = int(max(width / 2, 1), uint32)
        info%height = int(max(height / 2, 1), uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        self%volume_texture = sdl_create_gpu_texture(device, info)
        if (c_associated(self%reflect_texture)) call sdl_release_gpu_texture(device, self%reflect_texture)
        self%reflect_texture = sdl_create_gpu_texture(device, info)
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        self%scene_texture = sdl_create_gpu_texture(device, info)
        if (c_associated(self%surface_texture)) call sdl_release_gpu_texture(device, self%surface_texture)
        self%surface_texture = sdl_create_gpu_texture(device, info)
        ! Die Tiefe wird nach dem Zeichnen noch gelesen (Umgebungsverdeckung).
        info%format = self%depth_format
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
        info%width = int(width, uint32)
        info%height = int(height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        self%depth_texture = sdl_create_gpu_texture(device, info)
        self%depth_width = width
        self%depth_height = height
        ok = c_associated(self%depth_texture) .and. c_associated(self%scene_texture) .and. c_associated(self%volume_texture) &
             .and. c_associated(self%surface_texture) .and. c_associated(self%reflect_texture)
        if (ok) ok = self%effects%resize(device, width, height, target_width, target_height)
        if (ok .and. (self%samples > 1 .or. self%target_samples > 1)) call ensure_msaa_targets(self, device, width, height)
    end function ensure_depth_texture

    ! Die eigene Tiefe der POV-Modelle in der Größe der Szenentiefe (dasselbe Format, damit die gewöhnlichen
    ! Pipelines passen). Sie entsteht erst beim ersten POV-Modell und nur einmal je Größe; ohne POV-Modelle kostet sie
    ! nichts. Ihre Größe folgt der der Tiefentextur, also auch einem Foto anderer Größe.
    function ensure_view_depth(self, device) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info

        ok = c_associated(self%view_depth) .and. self%view_depth_width == self%depth_width .and. &
             self%view_depth_height == self%depth_height
        if (ok) return
        if (self%depth_width <= 0 .or. self%depth_height <= 0) return
        if (c_associated(self%view_depth)) call sdl_release_gpu_texture(device, self%view_depth)
        self%view_depth = c_null_ptr
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = self%depth_format
        info%usage = SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET
        info%width = int(self%depth_width, uint32)
        info%height = int(self%depth_height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        self%view_depth = sdl_create_gpu_texture(device, info)
        self%view_depth_width = self%depth_width
        self%view_depth_height = self%depth_height
        ok = c_associated(self%view_depth)
    end function ensure_view_depth

    ! Durchgang der POV-Modelle: Farbe und Oberfläche bleiben stehen, die Tiefe ist die eigene und beginnt leer.
    ! So steht ein POV-Modell nie hinter einer Wand; die Szenentiefe bleibt unberührt (Verdeckung, Spiegelungen,
    ! Decals und Umgebungsverdeckung sehen nur die Welt).
    function begin_view_model_pass(self, command_buffer, view) result(render_pass)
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
        depth_target%texture = self%view_depth
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%cycle = .true._c_bool
        render_pass = sdl_begin_gpu_render_pass(command_buffer, targets(1), 2_uint32, depth_target)
    end function begin_view_model_pass

    ! Sorgt für die Tiefenkopie der Ansicht (1: Haupt- und Fotobild, 2: Ansichten mit eigenen Zielen) in der Größe
    ! ihrer Tiefentextur. Schlüssel ist die Größe (der Zeiger der Quelle wird nur gemerkt; ihr Format wechselt nur
    ! mit destroy/init, das die Kopie freigibt); ändert sie sich, entsteht die Kopie neu. Sie ist nur zum Lesen da (scene-depth) und trägt das Format der Tiefe. Scheitert das Anlegen, bleibt ok falsch;
    ! die markierten Teile zeichnen dann mit der gewöhnlichen Pipeline und liefern das Fehlerergebnis ihrer Operationen.
    function ensure_scene_depth_copy(self, view, slot) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(view_resources), intent(in) :: view
        integer, intent(in) :: slot
        logical :: ok

        type(sdl_gpu_texture_create_info) :: info

        ok = .false.
        if (view%depth_width <= 0 .or. view%depth_height <= 0) return
        if (.not. c_associated(view%depth_texture)) return
        if (c_associated(self%scene_depth_copy(slot)) .and. &
            c_associated(self%scene_depth_source(slot)) .and. &
            self%scene_depth_size(1, slot) == view%depth_width .and. &
            self%scene_depth_size(2, slot) == view%depth_height) then
            ok = .true.
            return
        end if
        if (c_associated(self%scene_depth_copy(slot))) call sdl_release_gpu_texture(self%device, self%scene_depth_copy(slot))
        self%scene_depth_copy(slot) = c_null_ptr
        self%scene_depth_source(slot) = c_null_ptr
        self%scene_depth_size(:, slot) = 0
        info%type = SDL_GPU_TEXTURETYPE_2D
        info%format = self%depth_format
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET)
        info%width = int(view%depth_width, uint32)
        info%height = int(view%depth_height, uint32)
        info%layer_count_or_depth = 1
        info%num_levels = 1
        info%sample_count = SDL_GPU_SAMPLECOUNT_1
        self%scene_depth_copy(slot) = sdl_create_gpu_texture(self%device, info)
        ok = c_associated(self%scene_depth_copy(slot))
        if (ok) then
            self%scene_depth_source(slot) = view%depth_texture
            self%scene_depth_size(1, slot) = view%depth_width
            self%scene_depth_size(2, slot) = view%depth_height
        else
            print '(a)', 'Szenentiefe: Die Tiefenkopie lässt sich nicht anlegen; markierte Teile liefern das ' // &
                'Fehlerergebnis ihrer Operationen.'
        end if
    end function ensure_scene_depth_copy

    ! Kopiert die Tiefe der Ansicht in ihre Kopie (eigener Kopierdurchgang, zwischen zwei Zeichendurchgängen). Die Quelle
    ! ist die Tiefe nach dem deckenden Durchgang: ohne Mehrfachabtastung die Tiefentextur selbst, mit ihr die aufgelöste.
    subroutine copy_scene_depth(self, command_buffer, view, slot, source)
        class(scene_renderer), intent(in) :: self
        type(c_ptr), intent(in) :: command_buffer, source
        type(view_resources), intent(in) :: view
        integer, intent(in) :: slot

        type(sdl_gpu_texture_location) :: from, to
        type(c_ptr) :: copy_pass

        if (.not. c_associated(source)) return
        if (.not. c_associated(self%scene_depth_copy(slot))) return
        from%texture = source
        from%mip_level = 0
        from%layer = 0
        from%x = 0
        from%y = 0
        from%z = 0
        to%texture = self%scene_depth_copy(slot)
        to%mip_level = 0
        to%layer = 0
        to%x = 0
        to%y = 0
        to%z = 0
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        call sdl_copy_gpu_texture_to_texture(copy_pass, from, to, int(view%depth_width, uint32), &
                                             int(view%depth_height, uint32), 1_uint32, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
    end subroutine copy_scene_depth

    ! Projektion mal Blick für diese Kamera und dieses Seitenverhältnis (Breite durch Höhe).
    pure function camera_matrix(camera, aspect) result(view_projection)
        type(camera_view), intent(in) :: camera
        real(c_float), intent(in) :: aspect
        real(c_float) :: view_projection(4, 4)

        if (camera%ortho) then
            view_projection = matmul(orthographic(camera%ortho_height * aspect * 0.5_c_float, &
                camera%ortho_height * 0.5_c_float, camera%near, camera%far), camera_look(camera))
        else
            view_projection = matmul(perspective(camera%fov_y, aspect, camera%near, camera%far), camera_look(camera))
        end if
    end function camera_matrix

    ! Die Blickmatrix (Welt zu Kamera) ohne Projektion; camera_matrix setzt die Projektion davor. Was der Kamera
    ! folgt (engine_camera_attach), nimmt ihren Kehrwert als Lage der Kamera, mit genau denselben Achsen.
    pure function camera_look(camera) result(view)
        type(camera_view), intent(in) :: camera
        real(c_float) :: view(4, 4)

        real(c_float) :: forward(3), right(3), up(3)

        if (any(camera%up /= 0.0_c_float)) then
            ! Gesetzter Oben-Vektor; ohne ihn bleibt jeder Weg unten Zeile für Zeile der alte.
            forward = normalize(camera%target - camera%eye)
            call hinted_axes(forward, camera%up, right, up)
            if (camera%roll /= 0.0_c_float) call roll_axes(camera%roll, right, up)
            view = look_at(camera%eye, camera%target, up)
            return
        end if

        if (camera%ortho) then
            forward = normalize(camera%target - camera%eye)
            right = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
            if (norm2(right) < 1.0e-6_c_float) right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
            right = normalize(right)
            up = cross(right, forward)
            call roll_axes(camera%roll, right, up)
            view = look_at(camera%eye, camera%target, up)
            return
        end if

        if (camera%roll == 0.0_c_float) then
            ! Senkrechter Blick ohne Oben-Vektor: +x als Querachse, sonst entartete die Blickmatrix (dieselbe Wahl wie
            ! die Abfrage der Bildachsen); sonst bleibt es Zeile für Zeile der alte Weg.
            forward = normalize(camera%target - camera%eye)
            up = [0.0_c_float, 1.0_c_float, 0.0_c_float]
            if (norm2(cross(forward, up)) < 1.0e-6_c_float) up = cross([1.0_c_float, 0.0_c_float, 0.0_c_float], forward)
            view = look_at(camera%eye, camera%target, up)
        else
            ! Geneigt: dieselbe Blickmatrix mit der gedrehten Hochachse. Sichtkegel, Culling, Decals, Verdeckung und
            ! Linien folgen ihr von selbst, weil sie alle von dieser Matrix ausgehen.
            forward = normalize(camera%target - camera%eye)
            right = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
            if (norm2(right) < 1.0e-6_c_float) right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
            right = normalize(right)
            up = cross(right, forward)
            call roll_axes(camera%roll, right, up)
            view = look_at(camera%eye, camera%target, up)
        end if
    end function camera_look

    ! Wie ui_draw%ensure_gpu: verdoppeln, beide Puffer ersetzen und im selben Bild neu füllen.
    ! SDL hält bereits abgegebene Verwendungen alter Puffer bis zu deren Abschluss am Leben.
    subroutine grow_light_buffers(device, view, needed)
        type(c_ptr), intent(in) :: device
        type(view_resources), intent(inout) :: view
        integer, intent(in) :: needed
        type(sdl_gpu_buffer_create_info) :: buffer
        type(sdl_gpu_transfer_buffer_create_info) :: transfer
        type(c_ptr) :: next_buffer, next_transfer
        integer :: capacity

        if (needed <= view%light_capacity) return
        capacity = view%light_capacity
        do while (capacity < needed)
            capacity = 2 * capacity
        end do
        buffer%usage = SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ
        buffer%size = int(capacity * FLOAT_BYTES, uint32)
        transfer%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer%size = buffer%size
        next_buffer = sdl_create_gpu_buffer(device, buffer)
        next_transfer = sdl_create_gpu_transfer_buffer(device, transfer)
        if (.not. c_associated(next_buffer) .or. .not. c_associated(next_transfer)) then
            if (c_associated(next_buffer)) call sdl_release_gpu_buffer(device, next_buffer)
            if (c_associated(next_transfer)) call sdl_release_gpu_transfer_buffer(device, next_transfer)
            print '(2a)', 'Lichtpuffer nicht anlegbar: ', sdl_get_error()
            error stop 1
        end if
        call sdl_release_gpu_buffer(device, view%light_buffer)
        call sdl_release_gpu_transfer_buffer(device, view%light_transfer)
        view%light_buffer = next_buffer
        view%light_transfer = next_transfer
        view%light_capacity = capacity
    end subroutine grow_light_buffers

    ! Wo die Sätze der Bereiche im Lichtpuffer beginnen (Wort ab 0, hinter den Lichtern); -1 ohne Sätze.
    pure function area_set_start(scene) result(start)
        type(frame_scene), intent(in) :: scene
        integer :: start

        start = -1
        if (.not. allocated(scene%lights%area_sets)) return
        if (size(scene%lights%area_sets, 2) == 0) return
        start = 0
        if (associated(scene%light_data)) then
            if (scene%lights%point_count > 0) start = light_data_used(scene%light_data)
        end if
    end function area_set_start

    ! Lädt Lichtlisten, Modellmatrizen und Exemplare vor dem Render-Pass. Lichtlisten wachsen vollständig;
    ! für Matrizen und Exemplare gelten weiterhin die bestehenden Rendererreserven.
    subroutine prepare_instances(self, command_buffer, scene, resources, uploaded)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(frame_scene), intent(in) :: scene

        type(view_resources), intent(inout), optional :: resources
        logical, intent(out), optional :: uploaded
        type(view_resources) :: view

        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: mapped_address, copy_pass, device
        real(c_float), pointer :: mapped_transforms(:, :, :), mapped_lights(:)
        integer(c_int32_t), pointer :: mapped_order(:)
        integer :: transform_count, instance_count, sprite_values, light_words, light_records, area_words, set
        logical :: sparse_lights, light_lists

        if (present(uploaded)) uploaded = .false.
        view = main_resources(self)
        if (present(resources)) view = resources

        ! Die Lichter zuerst: Sie werden auch gebraucht, wenn es nichts zu zeichnen gibt als den Himmel.
        light_words = 0
        if (associated(scene%light_data)) then
            if (scene%lights%point_count > 0) light_words = light_data_used(scene%light_data)
        end if
        ! Die Sätze der Bereiche hinter den Lichtern (ihr Anfang steht in Lighting.ambient.w, area_set_start).
        area_words = 0
        if (area_set_start(scene) >= 0) area_words = size(scene%lights%area_sets)
        if (light_words + area_words > 0) then
            call grow_light_buffers(self%device, view, light_words + area_words)
            if (present(resources)) then
                resources%light_buffer = view%light_buffer
                resources%light_transfer = view%light_transfer
                resources%light_capacity = view%light_capacity
            else
                self%light_buffer = view%light_buffer
                self%light_transfer = view%light_transfer
                self%light_capacity = view%light_capacity
            end if
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, view%light_transfer, .true._c_bool)
            if (present(resources) .and. .not. c_associated(mapped_address)) return
            if (c_associated(mapped_address)) then
                call c_f_pointer(mapped_address, mapped_lights, [light_words + area_words])
                sparse_lights = .false.
                light_lists = .false.
                if (light_words > 0) then
                    sparse_lights = light_layout(scene%light_data) == 0 .or. light_layout(scene%light_data) == 2
                    light_records = light_word(scene%light_data, 2)
                    if (light_layout(scene%light_data) == 2) light_records = light_records - CELL_WORDS
                    ! Ohne gelistete Lichter (alle Lampen außerhalb des Gitters) steht nur der Kopf; dann gibt
                    ! es hinter light_records keinen Bereich zu übertragen.
                    light_lists = light_words > light_records
                    if (sparse_lights) then
                        mapped_lights(:LIGHT_HEADER_WORDS) = scene%light_data(:LIGHT_HEADER_WORDS)
                        if (light_lists) mapped_lights(light_records + 1:light_words) = &
                            scene%light_data(light_records + 1:light_words)
                    else
                        ! Zyklische GPU-Puffer können ältere Köpfe enthalten: vollständige definierte Tabelle.
                        mapped_lights(:light_words) = scene%light_data(:light_words)
                    end if
                end if
                do set = 1, area_words / AREA_SET_WORDS
                    mapped_lights(light_words + (set - 1) * AREA_SET_WORDS + 1:light_words + set * AREA_SET_WORDS) = &
                        scene%lights%area_sets(:, set)
                end do
                call sdl_unmap_gpu_transfer_buffer(self%device, view%light_transfer)
                copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
                source%transfer_buffer = view%light_transfer
                destination%buffer = view%light_buffer
                if (light_words > 0) then
                    destination%size = int(light_words * FLOAT_BYTES, uint32)
                    if (sparse_lights) destination%size = int(LIGHT_HEADER_WORDS * FLOAT_BYTES, uint32)
                    call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
                    if (sparse_lights .and. light_lists) then
                        ! Teilbereiche behalten ihre absoluten Adressen; nur der erste Upload wechselt den GPU-Puffer.
                        source%offset = int(light_records * FLOAT_BYTES, uint32)
                        destination%offset = source%offset
                        destination%size = int((light_words - light_records) * FLOAT_BYTES, uint32)
                        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .false._c_bool)
                        source%offset = 0
                        destination%offset = 0
                    end if
                end if
                if (area_words > 0) then
                    ! Ohne Lichter ist dies der erste Upload und wechselt den GPU-Puffer.
                    source%offset = int(light_words * FLOAT_BYTES, uint32)
                    destination%offset = source%offset
                    destination%size = int(area_words * FLOAT_BYTES, uint32)
                    call sdl_upload_to_gpu_buffer(copy_pass, source, destination, logical(light_words == 0, c_bool))
                    source%offset = 0
                    destination%offset = 0
                end if
                call sdl_end_gpu_copy_pass(copy_pass)
            end if
        end if
        if (associated(scene%decal_data) .and. scene%decal_count > 0) then
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, view%decal_transfer, .true._c_bool)
            if (present(resources) .and. .not. c_associated(mapped_address)) return
            if (c_associated(mapped_address)) then
                sprite_values = min(scene%decal_count, MAX_SHOWN) * DECAL_FLOATS
                call c_f_pointer(mapped_address, mapped_lights, [sprite_values])
                mapped_lights = scene%decal_data(:sprite_values)
                call sdl_unmap_gpu_transfer_buffer(self%device, view%decal_transfer)
                copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
                source%transfer_buffer = view%decal_transfer
                destination%buffer = view%decal_buffer
                destination%size = int(sprite_values * FLOAT_BYTES, uint32)
                call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
                call sdl_end_gpu_copy_pass(copy_pass)
            end if
        end if
        if (associated(scene%sprite_data) .and. scene%sprite_count > 0) then
            mapped_address = sdl_map_gpu_transfer_buffer(self%device, view%sprite_transfer, .true._c_bool)
            if (present(resources) .and. .not. c_associated(mapped_address)) return
            if (c_associated(mapped_address)) then
                sprite_values = min(scene%sprite_count, MAX_PARTICLES) * SPRITE_FLOATS
                call c_f_pointer(mapped_address, mapped_lights, [sprite_values])
                mapped_lights = scene%sprite_data(:sprite_values)
                call sdl_unmap_gpu_transfer_buffer(self%device, view%sprite_transfer)
                copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
                source%transfer_buffer = view%sprite_transfer
                destination%buffer = view%sprite_buffer
                destination%size = int(sprite_values * FLOAT_BYTES, uint32)
                call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
                call sdl_end_gpu_copy_pass(copy_pass)
            end if
        end if
        if (.not. present(resources)) then
            if (associated(scene%line_data)) call self%lines%prepare(command_buffer, scene%line_data, scene%line_count)
        end if
        transform_count = min(size(scene%transforms, 3), view%capacity)
        instance_count = min(size(scene%order), view%instance_capacity)
        if (transform_count == 0 .or. instance_count == 0) then
            if (present(uploaded)) uploaded = .true.
            return
        end if
        device = self%device

        mapped_address = sdl_map_gpu_transfer_buffer(device, view%transform_transfer, .true._c_bool)
        if (.not. c_associated(mapped_address)) return
        call c_f_pointer(mapped_address, mapped_transforms, [4, 4, transform_count])
        mapped_transforms = scene%transforms(:, :, :transform_count)
        call sdl_unmap_gpu_transfer_buffer(device, view%transform_transfer)

        if (instance_count > 0) then
            mapped_address = sdl_map_gpu_transfer_buffer(device, view%instance_transfer, .true._c_bool)
            if (.not. c_associated(mapped_address)) return
            call c_f_pointer(mapped_address, mapped_order, [instance_count])
            mapped_order = scene%order(:instance_count)
            call sdl_unmap_gpu_transfer_buffer(device, view%instance_transfer)
        end if

        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        source%transfer_buffer = view%transform_transfer
        destination%buffer = view%transform_buffer
        destination%size = int(transform_count * MATRIX_BYTES, uint32)
        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
        if (instance_count > 0) then
            source%transfer_buffer = view%instance_transfer
            destination%buffer = view%instance_buffer
            destination%size = int(instance_count * INSTANCE_BYTES, uint32)
            call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
        end if
        call sdl_end_gpu_copy_pass(copy_pass)
        if (present(uploaded)) uploaded = .true.
    end subroutine prepare_instances

    ! Zeichnet die Szene in ihre Zwischenbilder und bringt sie fertig ins angegebene Farbziel der Größe
    ! width x height; ensure_depth_texture muss für diese Größe gelaufen sein. Die Szene selbst hat die Größe
    ! depth_width x depth_height (kleiner, wenn eine Auflösung der Szene gesetzt ist): Alles, was in Bildpunkten der
    ! Szene rechnet, nimmt diese; Seitenverhältnis und Sichtkegel bleiben die des Ziels.
    subroutine draw_scene(self, command_buffer, color_texture, width, height, camera, scene, clear_color, overlay, resources, draw_overlay)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, color_texture
        integer, intent(in) :: width, height
        type(camera_view), intent(in) :: camera
        type(frame_scene), intent(in) :: scene
        real(c_float), intent(in) :: clear_color(3)
        type(text_layer), intent(in) :: overlay

        type(view_resources), intent(in), optional :: resources
        ! False lässt die Oberfläche (Text, Kästen, Zeichnungen) im Abschluss weg, damit sie der Aufrufer über
        ! das ganze Fenster zeichnet; Vorgabe true, Linien der Debug-Ansichten bleiben immer.
        logical, intent(in), optional :: draw_overlay
        type(view_resources) :: view

        type(sdl_gpu_color_target_info) :: color_target, scene_targets(2)
        type(reflect_uniforms), target :: mirror
        type(sprite_uniforms), target :: sprite_view
        type(c_ptr) :: sprite_buffers(1), decal_buffers(2)
        type(decal_uniforms), target :: decal_lens
        type(sdl_gpu_texture_sampler_binding) :: decal_bindings(4)
        integer :: group
        ! Schichten der Decals vor dem Licht in diesem Bild (layers_on) und die Textur, die mesh.frag liest.
        logical :: layers_on
        type(c_ptr) :: layer_texture(1)
        ! Dazu bei den Fassungen *_field die Atlastextur des Tiefenfelds (beide hinter den Samplern).
        type(c_ptr) :: field_textures(2)
        type(sdl_gpu_depth_stencil_target_info) :: depth_target
        type(sdl_gpu_buffer_binding) :: vertex_bindings(3), index_binding
        type(sdl_gpu_texture_sampler_binding) :: sampler_bindings(15)
        type(sdl_gpu_texture_sampler_binding) :: sprite_image(1)
        type(draw_uniforms), target :: uniforms
        type(lighting_uniforms), target :: lighting
        type(material_uniforms), target :: material
        type(post_settings) :: settings
        type(c_ptr) :: render_pass, storage_buffers(3), light_buffers(1), program_buffers(1)
        real(c_float), target :: morph(8)
        type(volume_uniforms), target :: volume
        type(sdl_gpu_color_target_info) :: veil_target
        type(sdl_gpu_texture_sampler_binding) :: veil_bindings(5), mirror_bindings(8)
        ! Fassung von reflect.frag (0 die einfache, Bit 1 Halbierungen, Bit 2 Proben) und ihre Zahl der Sampler.
        integer :: reflect_variant, reflect_samplers
        type(probe_uniforms), target :: probed
        logical :: probes_on
        logical, save :: probes_without_field_told = .false.
        integer :: i, last, next_batch, indices, view_index, before, possible, calls
        ! Schablonenmasken dieses Bildes (nur mit einer Tiefe, die eine Schablone hat), die Nummer der letzten
        ! und der Ablauf der Durchgänge (1 deckend, je Maske 3, 2 durchsichtig).
        logical :: masks, mask_used(MAX_STENCIL_MASKS), mask_clear(MAX_STENCIL_MASKS)
        integer :: mask, last_mask, sample_count, k, run, runs, kind
        integer :: run_kind(MAX_STENCIL_MASKS + 5), run_mask(MAX_STENCIL_MASKS + 5)
        logical :: any_instances, use_air
        type(atmosphere_uniforms), target :: air_parameters
        type(sdl_gpu_texture_sampler_binding) :: air_bindings(2)
        integer :: air_slot, material_slot, tangent_index, map_index, emission_index, uv_index, air_index, material_bytes, sampler_count
        integer :: map_slot, program_slot
        logical :: use_maps, programmed, parallax, scene_depth, depth_copy
        type(c_ptr) :: height_sampler, model_sampler
        integer :: pixel_pad
        type(uv_draw_uniforms), target :: program_draw
        ! Near, far, aspect und 0 für `projection` des Materialprogramms, einmal je Bild (keine Array-Kopie je Auftrag).
        real(c_float) :: program_projection(4)
        ! Größe des Bildes für screen-uv (Breite, Höhe, 0, 0), einmal je Bild.
        real(c_float) :: program_screen(4)
        type(c_ptr) :: wanted, bound, world_buffers(1)
        integer(uint32) :: draw_bytes
        real(c_float) :: view_forward(3), view_right(3), view_up(3), half_height, tilted_right(3), tilted_up(3)
        ! Verdeckung im Bildraum (occlusion_cortao.f90): Achsen der gezeichneten Kamera in der Welt, einmal je Bild
        ! gerechnet und an der Stelle der Welt gültig.
        real(c_float) :: occlusion_axes(3, 3)
        integer :: dither_extent(2)
        logical :: occlusion_done
        ! Decals schon gezeichnet (vor der Bildraumverdeckung, draw_decals).
        logical :: decals_done
        ! Mehrfachabtastung: Himmel und Deckendes in einem Durchgang mit mehreren Abtastungen, danach der Abschluss
        ! der Abtastungen und Durchsichtiges samt Partikeln mit einer. Im Hauptbild, allen
        ! Ansichtsrechtecken und Fotos (ohne resources); Bühnen mit eigenen Zielen, Weltansichten nie.
        logical :: msaa, settled
        ! Eine Bühne mit eigenen Zielen der Mehrfachabtastung (view%samples); dann ohne Kompression heller Werte.
        logical :: stage_msaa, plain
        ! Welttext: nur im Hauptbild und in Fotos, nicht in der Nebenansicht.
        logical :: world_ready
        ! Bänder: ohne resources, also im Hauptbild, allen Ansichtsrechtecken und Fotos.
        logical :: ribbon_ready
        ! Gibt es POV-Modelle in diesem Bild? Dann folgt nach der Szene ein eigener Durchgang mit eigener Tiefe.
        logical :: any_view, view_open
        ! Himmelsmodelle vor der Szene (Läufe 5 deckend, 6 durchsichtig) mit eigener Blickmatrix, eigenem
        ! Licht (ohne Nebel, Lampen, Schatten, Messpunkte) und eigener Tiefe; pipe_kind wählt die Pipelines wie 1 und 2.
        logical :: any_sky, sky_open
        integer :: pipe_kind
        type(lighting_uniforms), target :: sky_lighting
        type(camera_view) :: sky_camera
        real(c_float) :: scene_projection(4, 4)

        view = main_resources(self)
        if (present(resources)) view = resources
        msaa = .not. present(resources) .and. self%target_samples > 1 .and. c_associated(self%msaa_color)
        stage_msaa = .false.
        settled = .false.
        ! Ohne Gerät mit Schablone geschieht nichts von alldem: Volumen entfallen, Beiträge zeichnen dann
        ! ungeprüft (wie ohne Wahl). Rechteck, Nebenansicht und Fotos laufen mit; die Nebenansicht hat eigene
        ! Ziele und damit eigene Durchgänge der Maske.
        masks = scene%stencil_active .and. self%stencil_on .and. self%depth_format == self%stencil_depth_format
        mask_used = .false.
        mask_clear = .true.
        last_mask = 0
        if (masks) then
            mask_used = scene%stencil_mask_used
            mask_clear = scene%stencil_mask_clear
            do mask = MAX_STENCIL_MASKS, 1, -1
                if (mask_used(mask)) then
                    last_mask = mask
                    exit
                end if
            end do
        end if
        ! Bühne mit 4 Abtastungen (draw_secondary hat Ziele und Pipelines bereitgestellt; Masken nie zugleich).
        if (present(resources)) stage_msaa = view%stage .and. view%samples > 1 .and. c_associated(view%msaa_color) &
                                             .and. .not. masks
        if (stage_msaa) msaa = .true.
        plain = stage_msaa
        sample_count = 1
        if (msaa) sample_count = self%target_samples
        if (stage_msaa) sample_count = view%samples
        view_index = 1
        if (present(resources)) view_index = 2
        call camera_batch_counts(scene, view%instance_capacity, before, possible)
        calls = 0
        world_ready = .false.
        if (.not. present(resources)) world_ready = prepare_world_text(self, command_buffer, scene)
        ribbon_ready = .false.
        if (.not. present(resources) .and. scene%ribbon_count > 0) ribbon_ready = prepare_ribbons(self, command_buffer, scene)
        ! POV-Modelle zeichnen nur im Spielbild (Hauptbild und Fotos), nicht in der Nebenansicht und nicht in
        ! einer orthografischen Ansicht. Ohne sie entsteht weder Tiefe noch Durchgang; das Bild bleibt bitgleich.
        any_view = .false.
        if (scene%has_view_model .and. .not. present(resources) .and. .not. camera%ortho) then
            do i = 1, size(scene%batches)
                if (scene%batches(i)%view_model .and. camera_drawable(scene%batches(i), view%instance_capacity)) then
                    any_view = .true.
                    exit
                end if
            end do
        end if
        if (any_view) any_view = ensure_view_depth(self, self%device)
        view_open = .false.
        ! Himmelsmodelle in jedem Bild einer Kamera der Welt (Hauptbild, Fotos, Ansichtsrechtecke, Weltansichten
        ! mit resources; nur deren Sammler kennzeichnet sie), nicht in Bühnen und orthografischen Ansichten.
        any_sky = .false.
        sky_open = .false.
        if (scene%has_sky_model .and. .not. view%stage .and. .not. camera%ortho) then
            do i = 1, size(scene%batches)
                if (scene%batches(i)%sky_model .and. camera_drawable(scene%batches(i), view%instance_capacity)) then
                    any_sky = .true.
                    exit
                end if
            end do
        end if

        ! Gibt es durchscheinend gezeichnete Teile mit :scene-depth im Bild, entsteht (einmal je Zielgröße) die
        ! Tiefenkopie; sonst kostet das Bild weder eine Textur noch eine Kopie. Ohne sie zeichnen die markierten Teile
        ! mit der gewöhnlichen Pipeline, und ihre Operationen liefern das Fehlerergebnis.
        depth_copy = .false.
        do i = 1, size(scene%batches)
            ! Nur Teile, die auch im Durchgang des Durchsichtigen zeichnen: ein geprüfter Beitrag einer Schablonenmaske
            ! (kind 3) liest die Tiefe nicht.
            if (scene_depth_active(scene%batches(i)) .and. scene%batches(i)%stencil_mask == 0) then
                depth_copy = .true.
                exit
            end if
        end do
        if (depth_copy) depth_copy = ensure_scene_depth_copy(self, view, merge(2, 1, present(resources)))

        program_projection = 0.0_c_float
        program_projection(1) = camera%near
        program_projection(2) = camera%far
        program_projection(3) = real(width, c_float) / real(height, c_float)
        if (.not. present(resources) .and. self%scene_pixels(3) > 0) &
            program_projection(3) = real(view%depth_width,c_float) / view%depth_height
        uniforms%view_projection = camera_matrix(camera, program_projection(3))
        program_screen = [real(view%depth_width, c_float), real(view%depth_height, c_float), 0.0_c_float, 0.0_c_float]
        pixel_pad = 0
        if (.not.present(resources) .and. scene%pixel_scroll .and. self%scene_pixels(3)>0 .and. &
            view%depth_height==self%scene_pixels(2)+2) then
            pixel_pad = 1
            ! Der zusätzliche Rand wird mit derselben Weltstrecke je Texel aufgenommen.
            uniforms%view_projection(:2,:)=uniforms%view_projection(:2,:)*real(self%scene_pixels(2),c_float)/view%depth_height
        end if
        uniforms%wind = scene%wind
        uniforms%sway = 0.0_c_float
        uniforms%nature = 0.0_c_float
        uniforms%eye = [camera%eye, 1.0_c_float]
        draw_bytes = int(c_sizeof(uniforms), uint32)

        color_target%texture = view%scene_texture
        color_target%clear_color = sdl_fcolor(clear_color(1), clear_color(2), clear_color(3), 1.0_c_float)
        ! Eine Bühne beginnt durchsichtig; was sie deckt, schreibt seine Deckung ins Alpha.
        if (view%stage) color_target%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        color_target%load_op = SDL_GPU_LOADOP_CLEAR
        color_target%store_op = SDL_GPU_STOREOP_STORE
        ! Daneben das Ziel für Normale und Glätte; leer heißt: nichts, was spiegelt.
        scene_targets(1) = color_target
        scene_targets(2) = color_target
        scene_targets(2)%texture = view%surface_texture
        scene_targets(2)%clear_color = sdl_fcolor(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)

        ! Die Tiefe bleibt nach dem Durchgang stehen: Die Nachbearbeitung liest sie.
        depth_target%texture = view%depth_texture
        depth_target%clear_depth = 1.0_c_float
        depth_target%load_op = SDL_GPU_LOADOP_CLEAR
        depth_target%store_op = SDL_GPU_STOREOP_STORE
        ! Mit Masken beginnt die Schablone bei null und bleibt für die Durchgänge der Masken stehen.
        depth_target%stencil_load_op = SDL_GPU_LOADOP_DONT_CARE
        depth_target%stencil_store_op = SDL_GPU_STOREOP_DONT_CARE
        depth_target%clear_stencil = 0
        if (masks) then
            depth_target%stencil_load_op = SDL_GPU_LOADOP_CLEAR
            depth_target%stencil_store_op = SDL_GPU_STOREOP_STORE
        end if
        depth_target%cycle = .true._c_bool

        lighting%camera_position = [camera%eye, 1.0_c_float]
        lighting%sun_direction = [normalize(scene%lights%sun_direction), 0.0_c_float]
        lighting%sun_color = [scene%lights%sun_color, 0.0_c_float]
        lighting%ambient = [scene%lights%ambient, 0.0_c_float]
        lighting%light_cells = scene%lights%light_cells
        ! Y > 0 heißt, der Dunst hat eine eigene Farbe (fog.rgb), auch bei eingeschaltetem Himmel.
        lighting%light_wave = [scene%lights%light_wave_time, merge(1.0_c_float, 0.0_c_float, scene%lights%fog_color_on), &
                               0.0_c_float, 0.0_c_float]
        ! Anfang der Sätze der Bereiche im Lichtpuffer plus 1 (0: keine Bereiche); mit orthografischer Kamera
        ! gilt wie für die Szene kein Nebel (light_wave.z).
        if (area_set_start(scene) >= 0) then
            lighting%ambient(4) = real(area_set_start(scene) + 1, c_float)
            if (camera%ortho) lighting%light_wave(3) = 1.0_c_float
        end if
        lighting%counts = [int(merge(scene%lights%point_count, 0, associated(scene%light_data)), c_int), &
                           int(scene%lights%diffuse_model, c_int), 0_c_int, 0_c_int]
        if (lighting%counts(1) > 0) then
            ! Freie vorhandene Uniformwörter sparen Metadaten- und Zusatzlistenlesungen je Fragment.
            lighting%light_cells(4) = scene%light_data(1)
            lighting%counts(3) = int(light_word(scene%light_data, 2), c_int)
            ! Bit 6: Ein Licht der Reihe lässt Lichtebenen aus; ohne es prüft mesh.frag keine Ebenen je Licht.
            lighting%counts(4) = int(light_word(scene%light_data, 5) + 16 * light_layout(scene%light_data) &
                                     + merge(64, 0, light_layers_listed(scene%light_data)), c_int)
        end if
        lighting%shadow_matrix = scene%shadow_matrix(:, :, :SHADOW_CASCADES)
        lighting%spot_matrix = scene%shadow_matrix(:, :, SHADOW_CASCADES + 1:)
        ! Die Felder der Stufen belegen je die halbe Breite der Karte und SHADOW_MAP_SIZE ihrer Höhe.
        lighting%shadow_atlas = [0.5_c_float, real(SHADOW_MAP_SIZE, c_float) / self%shadow_height, &
                                 1.0_c_float / SHADOW_ATLAS_WIDTH, 1.0_c_float / self%shadow_height]
        do i = 1, SHADOW_CASCADES
            ! Der Vorhalt in der Tiefe wächst mit der Breite der Texel: Grobe Stufen brauchen mehr Abstand, damit
            ! Flächen sich nicht selbst beschatten.
            lighting%shadow_cascade(:, i) = [0.5_c_float * real(mod(i - 1, 2), c_float), &
                                             lighting%shadow_atlas(2) * real((i - 1) / 2, c_float), &
                                             scene%shadow_texel(i), SHADOW_BIAS_TEXELS * scene%shadow_texel(i) / scene%shadow_depth]
        end do
        lighting%shadow_settings = [merge(1.0_c_float, 0.0_c_float, scene%shadows .and. .not. scene%shadow_map_only), scene%shadow_strength, &
                                    scene%lights%wetness, scene%shadow_softness]
        lighting%sky_zenith = [scene%lights%sky_zenith, merge(1.0_c_float, 0.0_c_float, scene%lights%sky)]
        lighting%sky_horizon = [scene%lights%sky_horizon, cos(0.5_c_float * scene%lights%sky_sun_size)]
        lighting%sky_ground = [scene%lights%sky_ground, 0.0_c_float]
        ! Die Richtungen, aus denen der Himmel im Hintergrund den Blick durch jeden Bildpunkt bildet.
        view_forward = normalize(camera%target - camera%eye)
        view_right = cross(view_forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        if (norm2(view_right) < 1.0e-6_c_float) view_right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        view_right = normalize(view_right)
        view_up = cross(view_right, view_forward)
        half_height = tan(0.5_c_float * camera%fov_y)
        if (camera%ortho) half_height = 0.0_c_float
        lighting%view_forward = [view_forward, 0.0_c_float]
        lighting%view_right = [view_right * half_height * program_projection(3), 0.0_c_float]
        lighting%view_up = [view_up * half_height, 0.0_c_float]
        ! Geneigte Kamera: Die Strahlen durch die Bildpunkte (Himmel, Wolken, Spiegelungen, Nebel, Decals)
        ! folgen der Neigung. view_right und view_up selbst bleiben aufrecht: Partikel und Scheibchen stehen in der
        ! Welt aufrecht (eine Flamme zeigt nach oben, auch wenn der Kopf sich neigt).
        tilted_right = view_right
        tilted_up = view_up
        if (camera%roll /= 0.0_c_float .or. any(camera%up /= 0.0_c_float)) then
            ! Mit Oben-Vektor folgen die Strahlen der Basis der Blickmatrix (camera_matrix).
            if (any(camera%up /= 0.0_c_float)) call hinted_axes(view_forward, camera%up, tilted_right, tilted_up)
            call roll_axes(camera%roll, tilted_right, tilted_up)
            lighting%view_right = [tilted_right * half_height * program_projection(3), 0.0_c_float]
            lighting%view_up = [tilted_up * half_height, 0.0_c_float]
        end if
        ! Achsen der Kamera für die Verdeckung im Bildraum: die Lighting-Achsen tragen die Neigung. Das Seitenverhältnis
        ! und half_height stecken nur in der Länge, die normalize nimmt. Orthografisch sind sie 0 (kein Sichtkegel);
        ! dort läuft keine Verdeckung, die aufrechten Achsen halten die Werte endlich.
        if (camera%ortho) then
            occlusion_axes(:, 1) = view_right
            occlusion_axes(:, 2) = view_up
            occlusion_axes(:, 3) = view_forward
        else
            occlusion_axes(:, 1) = normalize(lighting%view_right(1:3))
            occlusion_axes(:, 2) = normalize(lighting%view_up(1:3))
            occlusion_axes(:, 3) = normalize(lighting%view_forward(1:3))
        end if
        occlusion_done = .false.
        decals_done = .false.
        ! Bei der Sichtweite sind von einem Gegenstand noch 5 % zu sehen.
        lighting%fog = [clear_color, 0.0_c_float]
        if (scene%lights%fog_color_on) lighting%fog(1:3) = scene%lights%fog_color
        if (scene%lights%fog_visibility > 0.0_c_float) lighting%fog(4) = 3.0_c_float / scene%lights%fog_visibility
        lighting%fog_range = [scene%lights%fog_start, scene%lights%fog_end, 0.0_c_float, 0.0_c_float]
        if (camera%ortho) then
            lighting%fog(4) = 0.0_c_float
            lighting%fog_range = 0.0_c_float
        end if
        lighting%probe_origin = [scene%probe_origin, merge(1.0_c_float, 0.0_c_float, scene%probes)]
        ! Gelesen wird ein Stück vor der Fläche: Sonst mischt sich Licht von der Rückseite dünner Wände hinein.
        lighting%probe_spacing = [scene%probe_spacing, PROBE_LIFT * minval(scene%probe_spacing)]
        lighting%probe_counts = [real(scene%probe_counts, c_float), merge(1.0_c_float, 0.0_c_float, scene%probe_field)]
        lighting%probe_ring = [scene%probe_ring, 0_c_int]
        lighting%clouds = [merge(scene%lights%cloud_cover, 0.0_c_float, scene%lights%sky), scene%lights%cloud_height, &
                           max(scene%lights%cloud_size, 1.0_c_float), scene%lights%cloud_shadow]
        lighting%cloud_drift = [scene%lights%cloud_drift, 0.0_c_float]
        call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), int(c_sizeof(lighting), uint32))

        use_air = .false.
        if (scene%lights%atmosphere .and. .not. camera%ortho) then
            air_parameters%sun = [lighting%sun_direction(1:3), scene%lights%atmosphere_aerosol]
            air_parameters%source = [scene%lights%atmosphere_source,1.0_c_float]
            ! Lokaler Ursprung: nur y minus Meereshöhe, x/z bleiben unabhängig von der Entfernung zum Weltursprung.
            air_parameters%eye = [real(max(0.001_c_double,min(10.0_c_double, &
                (real(camera%eye(2),c_double)-real(scene%lights%atmosphere_sea_level,c_double))*0.001_c_double)),c_float), &
                32.0_c_float,0.1_c_float,1.0_c_float]
            air_parameters%forward = lighting%view_forward
            air_parameters%right = lighting%view_right
            air_parameters%up = lighting%view_up
            air_parameters%sky_diffuse=scene%lights%atmosphere_light%diffuse
            air_parameters%cloud_base=scene%lights%atmosphere_light%cloud_base
            call self%air%prepare(self%device,command_buffer,self%sampler,SCENE_FORMAT,self%depth_format, &
                                  view_index,air_parameters,use_air,scene%lights%atmosphere_light%radiance)
            if (use_air) then
                world_buffers(1)=self%air%world_sky
                air_bindings(1)%texture=self%air%views(2,view_index)
                air_bindings(2)%texture=self%air%views(3,view_index)
                air_bindings%sampler=self%sampler
                lighting%sun_color(1:3)=scene%lights%atmosphere_sun_color
                lighting%ambient(1:3)=0.0_c_float
                call sdl_push_gpu_fragment_uniform_data(command_buffer,0_uint32,c_loc(lighting),int(c_sizeof(lighting),uint32))
                call sdl_push_gpu_fragment_uniform_data(command_buffer,2_uint32,c_loc(air_parameters),int(c_sizeof(air_parameters),uint32))
            end if
        end if
        ! Helle Kanten (shaders/msaa_compress.glsl): Gewicht der Kompression vor dem Auflösen, die Belichtung vom
        ! gespeicherten Wert bis vor die Tonwertkurve (manuelle Belichtung mal 2^EV; die anpassende Belichtung kennt der
        ! Shader nicht). Alpha-to-Coverage in fog_range(4). Beides nur mit mehreren Abtastungen; sonst bleibt es 0.
        if (msaa) then
            if (.not. plain) lighting%fog_range(3) = real(real(scene%lights%exposure, c_double) &
                * 2.0_c_double**scene%lights%color%exposure_ev, c_float)
            lighting%fog_range(4) = 1.0_c_float
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), int(c_sizeof(lighting), uint32))
        end if

        model_sampler = self%sampler
        vertex_bindings(2)%buffer = view%instance_buffer
        sampler_bindings(1)%sampler = model_sampler
        sampler_bindings(2)%texture = self%shadow_map
        sampler_bindings(2)%sampler = self%shadow_sampler
        sampler_bindings(3)%sampler = model_sampler
        sampler_bindings(4)%sampler = model_sampler
        sampler_bindings(5)%texture = scene%probe_texture
        sampler_bindings(5)%sampler = scene%probe_sampler
        sampler_bindings(6)%sampler = model_sampler
        sampler_bindings(7)%sampler = model_sampler
        sampler_bindings(8)%sampler = model_sampler
        sampler_bindings(9)%sampler = model_sampler
        sampler_bindings(10)%sampler = model_sampler
        sampler_bindings(11)%sampler = model_sampler
        sampler_bindings(12:13)%sampler = model_sampler
        height_sampler = c_null_ptr
        call prepare_uv_specials(self, scene, use_air, depth_copy)
        do i = 1, size(scene%batches)
            if (parallax_active(scene%batches(i))) height_sampler = material_sampler(1, 1, .false., .true., .false.)
            call batch_material_pipeline(self, scene, scene%batches(i), use_air, depth_copy, msaa)
        end do
        storage_buffers(1) = view%transform_buffer
        light_buffers(1) = view%light_buffer
        any_instances = size(scene%order) > 0 .and. size(scene%transforms, 3) > 0

        ! Decals, die Rauheit, Metall oder Normale der Fläche ändern, zeichnen vor der Szene ihre Schichten
        ! (Tiefe vorweg, renderer_decals.f90); ohne solche Decals kein Durchgang und die leere Schicht.
        layers_on = .false.
        layer_texture(1) = empty_decal_layers(self, command_buffer)
        if (associated(scene%decal_groups) .and. scene%decal_count > 0 .and. .not. camera%ortho .and. &
            .not. view%stage) then
            decal_lens%lens = [camera%near, camera%far, real(view%depth_width, c_float), real(view%depth_height, c_float)]
            layers_on = draw_decal_layers(self, command_buffer, scene, view, merge(2, 1, present(resources)), &
                                          uniforms%view_projection, lighting, decal_lens)
            if (layers_on) layer_texture(1) = self%decal_layers(merge(2, 1, present(resources)))
        end if
        field_textures(1) = layer_texture(1)
        if (c_associated(scene%probe_field_texture)) then
            field_textures(2) = scene%probe_field_texture
        else
            field_textures(2) = empty_probe_field(self)
        end if

        if (msaa) then
            ! Mit Masken bleibt der Durchgang bis nach deren Durchgängen offen (keep: noch nicht auflösen) und die
            ! Schablone wird gelöscht und aufbewahrt.
            if (stage_msaa) then
                ! Eine Bühne hat weder Masken noch Himmelsmodelle (beide nur im Spielbild bzw. ohne Abtastungen).
                render_pass = begin_msaa_pass(self, command_buffer, clear_color, compress_weight=0.0_c_float, view=view)
            else
                ! Mit Himmelsmodellen bleiben die Abtastungen bis zum zweiten Beginn stehen (dort wird geladen).
                render_pass = begin_msaa_pass(self, command_buffer, clear_color, &
                                              keep=(masks .and. last_mask > 0) .or. any_sky, &
                                              stencil=masks, compress_weight=lighting%fog_range(3))
            end if
        else
            render_pass = sdl_begin_gpu_render_pass(command_buffer, scene_targets(1), 2_uint32, depth_target)
        end if

        ! Der Himmel zuerst, über das ganze Bild und ohne die Tiefe anzufassen; alles andere zeichnet darüber.
        if (msaa) then
            ! Dieselben Shader in der Fassung mit mehreren Abtastungen; fehlt sie, bleibt der Hintergrund leer.
            if (use_air .and. scene%lights%sky) then
                wanted = msaa_sky_of(self, 2)
                if (c_associated(wanted)) then
                    call sdl_bind_gpu_graphics_pipeline(render_pass, wanted)
                    call bind_fragment_storage_buffers(render_pass, 0_uint32, world_buffers, 1_uint32)
                    veil_bindings(1)%texture = self%air%views(1, view_index)
                    veil_bindings(2)%texture = self%air%transmission
                    veil_bindings(3:4) = air_bindings
                    veil_bindings%sampler = self%sampler
                    call bind_fragment_samplers(render_pass, 0_uint32, veil_bindings, 4_uint32)
                    call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(air_parameters), &
                                                            int(c_sizeof(air_parameters), uint32))
                    call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
                end if
            else if (scene%lights%sky .and. .not. view%stage .and. c_associated(self%sky_pipeline)) then
                wanted = msaa_sky_of(self, 1)
                if (c_associated(wanted)) then
                    call sdl_bind_gpu_graphics_pipeline(render_pass, wanted)
                    call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
                end if
            end if
        else if (use_air .and. scene%lights%sky) then
            call sdl_bind_gpu_graphics_pipeline(render_pass,self%air%graphics(7))
            call bind_fragment_storage_buffers(render_pass,0_uint32,world_buffers,1_uint32)
            veil_bindings(1)%texture=self%air%views(1,view_index)
            veil_bindings(2)%texture=self%air%transmission
            veil_bindings(3:4)=air_bindings
            veil_bindings%sampler=self%sampler
            call bind_fragment_samplers(render_pass,0_uint32,veil_bindings,4_uint32)
            call sdl_push_gpu_fragment_uniform_data(command_buffer,1_uint32,c_loc(air_parameters),int(c_sizeof(air_parameters),uint32))
            call sdl_draw_gpu_primitives(render_pass,3_uint32,1_uint32,0_uint32,0_uint32)
        else if (scene%lights%sky .and. .not. view%stage .and. c_associated(self%sky_pipeline)) then
            ! Eine Bühne nimmt die Himmelsfarben nur für Umgebungslicht und Glanz, ihr Grund bleibt durchsichtig.
            call sdl_bind_gpu_graphics_pipeline(render_pass, self%sky_pipeline)
            call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
        end if

        ! Ablauf der Durchgänge: 1 deckende Aufträge, danach je Schablonenmaske ihr Volumen und ihre geprüften
        ! Beiträge, zuletzt 2 die durchsichtigen mit Blending in der gegebenen Reihenfolge.
        runs = 0
        ! Zuerst die Himmelsmodelle, deckend und durchsichtig, über dem Himmel der Umgebung.
        if (any_sky) then
            run_kind(1:2) = [5, 6]
            run_mask(1:2) = 0
            runs = 2
        end if
        runs = runs + 1
        run_kind(runs) = 1
        run_mask(runs) = 0
        if (masks .and. last_mask > 0) then
            do mask = 1, MAX_STENCIL_MASKS
                if (.not. mask_used(mask)) cycle
                runs = runs + 1
                run_kind(runs) = 3
                run_mask(runs) = mask
            end do
        end if
        runs = runs + 1
        run_kind(runs) = 2
        run_mask(runs) = 0
        ! Zuletzt die POV-Modelle in einem eigenen Durchgang mit eigener Tiefe.
        if (any_view) then
            runs = runs + 1
            run_kind(runs) = 4
            run_mask(runs) = 0
        end if
        bound = c_null_ptr
        next_batch = 1
        do run = 1, runs
            kind = run_kind(run)
            mask = run_mask(run)
            pipe_kind = kind
            if (kind == 5) pipe_kind = 1
            if (kind == 6) pipe_kind = 2
            if (kind == 5) then
                call begin_sky_models()
            else if (kind == 6 .and. msaa) then
                ! Durchsichtiges zeichnet sonst erst nach dem Auflösen; Fassungen mit mehreren Abtastungen gibt es dafür
                ! nicht. Die deckenden Teile der Himmelsmodelle stehen im Bild.
                do i = 1, size(scene%batches)
                    if (batch_here(scene%batches(i), 6, 0, view%instance_capacity)) then
                        call note_sky_msaa()
                        exit
                    end if
                end do
                cycle
            else if (sky_open .and. kind /= 6) then
                call end_sky_models()
            end if
            if (kind == 3) then
                ! Eigener Durchgang: die bisherige Farbe und Tiefe bleiben, die Schablone wird gelöscht oder
                ! übernommen; mit Mehrfachabtastung auf deren Zielen, sonst auf dem aufgelösten Bild.
                call sdl_end_gpu_render_pass(render_pass)
                if (msaa) then
                    render_pass = begin_msaa_mask_pass(self, command_buffer, mask_clear(mask))
                else
                    render_pass = begin_stencil_pass(self, command_buffer, view, mask_clear(mask))
                end if
                call draw_stencil_volumes(mask)
                ! Vergleich GLEICH null: nur, wo kein Volumen den Zähler bewegt hat.
                call sdl_set_gpu_stencil_reference(render_pass, 0_c_int8_t)
            else if (kind == 2) then
                if (msaa) then
                    ! Mit Masken löst ein eigener Durchgang ohne Zeichnen auf (alle Zwischendurchgänge haben so
                    ! dieselbe Zahl von Anhängen); settle_samples beendet ihn und beginnt den mit einer Abtastung.
                    if (masks .and. last_mask > 0) then
                        call sdl_end_gpu_render_pass(render_pass)
                        render_pass = begin_msaa_resolve_pass(self, command_buffer)
                    end if
                    ! Mit Szenentiefe kopiert settle_samples die aufgelöste Tiefe nach dem Abschluss, bevor der
                    ! Durchgang des Durchsichtigen beginnt.
                    if (stage_msaa) then
                        render_pass = settle_samples(self, command_buffer, render_pass, depth_copy, view)
                    else
                        render_pass = settle_samples(self, command_buffer, render_pass, depth_copy)
                    end if
                    settled = .true.
                else if (masks .and. last_mask > 0) then
                    call sdl_end_gpu_render_pass(render_pass)
                    if (depth_copy) call copy_scene_depth(self, command_buffer, view, merge(2, 1, present(resources)), &
                                                          view%depth_texture)
                    render_pass = begin_stencil_continue(self, command_buffer, view)
                else if (depth_copy) then
                    ! Die Tiefe nach dem deckenden Durchgang kopieren und über das bisherige Bild weiterzeichnen.
                    call sdl_end_gpu_render_pass(render_pass)
                    call copy_scene_depth(self, command_buffer, view, merge(2, 1, present(resources)), &
                                          view%depth_texture)
                    render_pass = begin_stencil_continue(self, command_buffer, view)
                end if
            else if (kind == 4) then
                ! Eigener Durchgang der POV-Modelle; Farbe und Oberfläche bleiben, die Tiefe beginnt leer.
                call sdl_end_gpu_render_pass(render_pass)
                ! Die Verdeckung im Bildraum gehört der Welt: jetzt rechnen, solange Tiefe und Oberfläche der Welt
                ! unberührt sind. POV-Modelle schreiben ihre Normalen in die gemeinsame Oberfläche, ihre Tiefe aber
                ! getrennt; danach passten beide nicht mehr zusammen. Dann gleich in die Szene legen: Die POV-Modelle
                ! (deckend wie durchsichtig) kommen danach darüber und bleiben frei von ihr.
                if (.not. occlusion_done) call prepare_occlusion()
                call bake_occlusion()
                render_pass = begin_view_model_pass(self, command_buffer, view)
                view_open = .true.
            end if
            if (.not. any_instances) cycle
            bound = c_null_ptr
            next_batch = 1
            do i = 1, size(scene%batches)
                if (i < next_batch) cycle
                associate (batch => scene%batches(i))
                    ! Volumen und geprüfte Beiträge zeichnen nur in ihrem eigenen Durchgang.
                    if (batch%stencil_volume > 0) cycle
                    ! POV-Modelle nur im eigenen Durchgang, alles Übrige nie dort.
                    if ((kind == 4) .neqv. batch%view_model) cycle
                    ! Himmelsmodelle nur in ihren Läufen 5 und 6, alles Übrige nie dort.
                    if ((kind == 5 .or. kind == 6) .neqv. batch%sky_model) cycle
                    if (pipe_kind == 1 .and. batch%transparent) cycle
                    if (pipe_kind == 2 .and. .not. batch%transparent) cycle
                    if (kind /= 3 .and. batch%stencil_mask > 0) cycle
                    if (kind == 3 .and. batch%stencil_mask /= mask) cycle
                    ! Aufträge ohne gültiges Mesh (etwa nach einem Ladefehler) oder ohne Exemplare entfallen.
                    if (.not. camera_drawable(batch, view%instance_capacity)) cycle
                    last = camera_run_last(scene%batches, i, view%instance_capacity)
                    ! Keine Aufträge überspringen, die in einen anderen Durchgang gehören.
                    do k = i + 1, last
                        if (.not. batch_here(scene%batches(k), kind, mask, view%instance_capacity)) then
                            last = k - 1
                            exit
                        end if
                    end do
                    next_batch = last + 1
                    indices = scene%batches(last)%first_index + scene%batches(last)%index_count - batch%first_index

                    ! Die Pipeline wechselt nur zwischen Aufträgen mit und ohne Haut und, unter den durchsichtigen,
                    ! zwischen mischenden und addierenden.
                    if (kind == 3) then
                        wanted = gate_pipeline(self, batch, use_air, sample_count)
                        if (.not. c_associated(wanted)) cycle
                    else if (pipe_kind == 1 .or. (kind == 4 .and. .not. batch%transparent)) then
                        wanted = merge(self%skinned_pipeline, self%pipeline, batch%skinned)
                    else if (batch%surface(4) == -2.0_c_float .and. batch%skinned) then
                        wanted = self%skinned_multiply_pipeline
                    else if (batch%additive) then
                        wanted = merge(self%skinned_add_pipeline, self%add_pipeline, batch%skinned)
                    else
                        wanted = merge(self%skinned_blend_pipeline, self%blend_pipeline, batch%skinned)
                    end if
                    if (use_air .and. kind /= 3) then
                        air_slot=1
                        if (pipe_kind==2) air_slot=3
                        if (batch%additive) air_slot=5
                        if (batch%skinned) air_slot=air_slot+1
                        wanted=self%air%graphics(air_slot)
                    end if
                    use_maps = batch%specular_mapped .or. batch%specular_color_mapped
                    programmed = uv_programmed(batch)
                    parallax = parallax_active(batch)
                    ! Nur im Durchgang des Durchsichtigen gibt es die Tiefenkopie; ein geprüfter Beitrag einer
                    ! Schablonenmaske (kind 3) zeichnet davor und liest sie nicht.
                    scene_depth = scene_depth_active(batch) .and. kind == 2 .and. &
                                  c_associated(self%scene_depth_copy(merge(2, 1, present(resources))))
                    if (programmed .and. .not. c_associated(self%uv_program_buffer)) cycle
                    ! Der Abhängigkeitsplatz: Höhe für Parallax oder Karte für sample der UV-Programme; beides
                    ! zugleich gibt es nicht (parallax_active). Mit Programm dahinter die Programmkarten 1 und 2 und
                    ! der Würfel; mit Szenentiefe steht deren Kopie am Platz des Würfels, damit es bei 16 Samplern
                    ! je Stufe bleibt.
                    sampler_count = 10 + merge(1, 0, parallax .or. programmed) + merge(3, 0, programmed)
                    if (kind /= 3) then
                        if (use_maps .or. batch%mesh%tangented .or. batch%emissive_mapped .or. batch%mesh%uv_maps &
                            .or. programmed .or. parallax &
                            .or. (batch%skinned .and. batch%mesh%weighted_skin_normals) &
                            .or. batch%destination_blend > 0) then
                            material_slot = material_slot_of(batch)
                            wanted = c_null_ptr
                            ! UV-Programme: die spezialisierte Pipeline, sonst der Interpreter (gleiche Bindungen).
                            if (programmed) wanted = uv_special_of(self, batch, use_air, depth_copy)
                            if (.not. c_associated(wanted)) wanted = self%material_pipelines(material_slot, &
                                merge(2, 1, use_air), tangent_slot(batch%mesh), merge(2, 1, use_maps), &
                                merge(2, 1, batch%emissive_mapped), &
                                merge(4, program_pipeline_index(batch, depth_copy), parallax))
                            if (.not. c_associated(wanted) .and. .not. (msaa .and. pipe_kind == 1)) cycle
                        end if
                        ! Mehrfachabtastung: Deckendes mit der Fassung dafür (gleiche Shader, gleiche Bindungen).
                        if (msaa .and. pipe_kind == 1) then
                            wanted = msaa_pipeline_of(self, batch, use_air)
                            if (.not. c_associated(wanted)) cycle
                        end if
                    end if
                    if (.not. c_associated(bound, wanted)) then
                        call sdl_bind_gpu_graphics_pipeline(render_pass, wanted)
                        call bind_fragment_storage_buffers(render_pass, 0_uint32, light_buffers, 1_uint32)
                        ! Jede Fassung von mesh.frag bindet die Decalschichten und den Atlas des Tiefenfelds (ohne
                        ! Sichtbarkeit eine 1×1×1-Ersatztextur, gesteuert über lighting.probe_counts.w).
                        call bind_fragment_storage_textures(render_pass, 0_uint32, field_textures, 2_uint32)
                        bound = wanted
                    end if
                    ! Screen: Quellfaktor 1, S kommt aus mesh.frag.
                    if (batch%destination_blend == DESTINATION_SCREEN) call sdl_set_gpu_blend_constants(render_pass, &
                        sdl_fcolor(1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float))

                    vertex_bindings(1)%buffer = batch%mesh%vertex_buffer
                    vertex_bindings(3)%buffer = batch%mesh%skin_buffer
                    index_binding%buffer = batch%mesh%index_buffer
                    ! Jeder Auftrag setzt auch die Sampler zurück.
                    sampler_bindings(1)%sampler=model_sampler;sampler_bindings(3:4)%sampler=model_sampler
                    sampler_bindings(8:14)%sampler = model_sampler
                    sampler_bindings(1)%texture = batch%texture
                    sampler_bindings(3)%texture = batch%normal_texture
                    sampler_bindings(4)%texture = batch%surface_texture
                    ! Ohne Lichtkarte irgendein Bild: Der Shader liest es dann nicht.
                    sampler_bindings(6)%texture = batch%texture
                    if (c_associated(batch%lightmap)) sampler_bindings(6)%texture = batch%lightmap
                    ! Ebenso ohne Umgebungskarte: irgendein Bild, und die Stärke im Material ist 0.
                    sampler_bindings(7)%texture = batch%texture
                    if (c_associated(batch%environment)) sampler_bindings(7)%texture = batch%environment
                    call bind_vertex_buffers(render_pass, 0_uint32, vertex_bindings, merge(3_uint32, 2_uint32, batch%skinned))
                    call sdl_bind_gpu_index_buffer(render_pass, index_binding, SDL_GPU_INDEXELEMENTSIZE_32BIT)
                    sampler_bindings(8)%texture = batch%texture
                    sampler_bindings(9)%texture = batch%texture
                    sampler_bindings(10)%texture = batch%texture
                    if (batch%specular_mapped) sampler_bindings(8)%texture = batch%specular_texture
                    if (batch%specular_color_mapped) sampler_bindings(9)%texture = batch%specular_color_texture
                    if (batch%emissive_mapped) sampler_bindings(10)%texture = batch%emissive_texture
                    ! Nur ausdrücklich gewählte Teilkarten, mit demselben Samplervorrat und Geräthinweis.
                    do map_slot = 0, 5
                        if (batch%dependent%part_anisotropy(map_slot) == 0) cycle
                        select case (map_slot)
                        case (0); map_index = 1
                        case (1); map_index = 3
                        case (2); map_index = 4
                        case (3, 4)
                            if (.not. use_maps) cycle
                            map_index = map_slot + 5
                        case (5)
                            if (.not. batch%emissive_mapped) cycle
                            map_index = 10
                        end select
                        sampler_bindings(map_index)%sampler = material_sampler(1, 1, .false., .true., .false., &
                            batch%dependent%part_anisotropy(map_slot))
                    end do
                    ! Abhängigkeitsplatz (die Höhe) hinter Glanz- und Emissionskarten, vor den Luftsamplern.
                    if (parallax) then
                        sampler_bindings(sampler_count)%texture = batch%parallax%height
                        sampler_bindings(sampler_count)%sampler = height_sampler
                    else if (programmed) then
                        ! Der letzte Platz ist der Würfel bzw., mit Szenentiefe, deren Kopie.
                        program_slot = sampler_count
                        sampler_bindings(program_slot - 3)%texture = batch%texture
                        sampler_bindings(program_slot - 3)%sampler = model_sampler
                        if (c_associated(batch%dependent%texture)) then
                            sampler_bindings(program_slot - 3)%texture = batch%dependent%texture
                            sampler_bindings(program_slot - 3)%sampler = material_sampler( &
                                batch%dependent%wrap(1), batch%dependent%wrap(2), batch%dependent%nearest, &
                                batch%dependent%mips, batch%dependent%mip_nearest, batch%dependent%anisotropy)
                        end if
                        ! Programmkarten 1 und 2 (Schichtbilder); ohne Karte das leere Schichtbild, das
                        ! kein Programm liest.
                        do map_slot = 1, 2
                            sampler_bindings(program_slot - 3 + map_slot)%texture = self%no_layers
                            sampler_bindings(program_slot - 3 + map_slot)%sampler = model_sampler
                            if (c_associated(batch%dependent%program_texture(map_slot))) then
                                sampler_bindings(program_slot - 3 + map_slot)%texture = &
                                    batch%dependent%program_texture(map_slot)
                                sampler_bindings(program_slot - 3 + map_slot)%sampler = material_sampler( &
                                    batch%dependent%program_wrap(1, map_slot), batch%dependent%program_wrap(2, map_slot), &
                                    batch%dependent%program_nearest(map_slot), batch%dependent%program_mips(map_slot), &
                                    batch%dependent%program_mip_nearest(map_slot), &
                                    batch%dependent%program_anisotropy(map_slot))
                            end if
                        end do
                        if (scene_depth) then
                            ! Die Tiefenkopie vor dem Durchscheinenden, genau am Bildpunkt (nächster Nachbar), am
                            ! Platz des Würfels.
                            sampler_bindings(program_slot)%texture = &
                                self%scene_depth_copy(merge(2, 1, present(resources)))
                            sampler_bindings(program_slot)%sampler = self%exact_sampler
                        else
                            ! Der Würfel (Programmkarte 3), ohne Rand je Achse (Vulkan filtert über die Kanten); ohne
                            ! Würfel der leere, den kein Programm liest.
                            sampler_bindings(program_slot)%texture = self%no_cube
                            sampler_bindings(program_slot)%sampler = model_sampler
                            if (c_associated(batch%dependent%cube_texture)) then
                                sampler_bindings(program_slot)%texture = batch%dependent%cube_texture
                                sampler_bindings(program_slot)%sampler = material_sampler(2, 2, &
                                    batch%dependent%cube_nearest, batch%dependent%cube_mips, &
                                    batch%dependent%cube_mip_nearest, batch%dependent%cube_anisotropy)
                            end if
                        end if
                    end if
                    call bind_fragment_samplers(render_pass, 0_uint32, sampler_bindings, int(sampler_count, uint32))
                    if (use_air) then
                        call bind_fragment_samplers(render_pass,int(sampler_count,uint32),air_bindings,2_uint32)
                        call bind_fragment_storage_buffers(render_pass,1_uint32,world_buffers,1_uint32)
                        call sdl_push_gpu_fragment_uniform_data(command_buffer,2_uint32,c_loc(air_parameters),int(c_sizeof(air_parameters),uint32))
                    end if
                    if (programmed) then
                        program_buffers(1) = self%uv_program_buffer
                        call bind_fragment_storage_buffers(render_pass, merge(2_uint32, 1_uint32, use_air), &
                                                           program_buffers, 1_uint32)
                        ! Projektion mal Blick und die Größen der Projektion für clip und projection.
                        program_draw = uv_draw_of(batch, scene%uv_clocks, &
                            view_projection=uniforms%view_projection, projection=program_projection, screen=program_screen)
                        call sdl_push_gpu_fragment_uniform_data(command_buffer, merge(3_uint32, 2_uint32, use_air), &
                                                                c_loc(program_draw), int(c_sizeof(program_draw), uint32))
                    end if
                    ! Eckpunktfarben und Verformungen des Modells, oder der leere Ersatz.
                    storage_buffers(2) = self%no_extras
                    if (c_associated(batch%mesh%extras_buffer)) storage_buffers(2) = batch%mesh%extras_buffer
                    ! Auch der Eckpunkt liest UvDraw; eigene Werte nur bei anderer Uhrabbildung.
                    if (programmed) then
                        if (any(batch%uv_clock_route(:, 1) /= batch%uv_clock_route(:, 0))) &
                            program_draw = uv_draw_of(batch, scene%uv_clocks, 1, &
                                view_projection=uniforms%view_projection, projection=program_projection, &
                                screen=program_screen)
                        storage_buffers(3) = self%uv_program_buffer
                        call bind_vertex_storage_buffers(render_pass, 0_uint32, storage_buffers, 3_uint32)
                        call sdl_push_gpu_vertex_uniform_data(command_buffer, 2_uint32, c_loc(program_draw), &
                                                              int(c_sizeof(program_draw), uint32))
                    else
                        call bind_vertex_storage_buffers(render_pass, 0_uint32, storage_buffers, 2_uint32)
                    end if
                    morph = 0.0_c_float
                    morph(1:4) = extras_of(batch)
                    if (batch%skinned .and. (batch%mesh%weighted_skin_normals .or. batch%mesh%skin_directions)) &
                        morph(5) = real(batch%weights_offset - batch%mesh%skin_world_back, c_float)
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 1_uint32, c_loc(morph), &
                        merge(32_uint32, 16_uint32, batch%skinned .and. &
                              (batch%mesh%weighted_skin_normals .or. programmed)))

                    uniforms%base_color = batch%base_color
                    uniforms%eye(4) = real(batch%model_index, c_float)
                    uniforms%sway = [batch%sway, scene%flutter, batch%fade_far, 0.0_c_float]
                    uniforms%nature = [batch%nature, batch%sway_height]
                    if (batch%fade_far > 0.0_c_float) then
                        uniforms%sway(4) = 1.0_c_float / (batch%fade_far * (1.0_c_float - batch%fade_full))
                    end if
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), draw_bytes)
                    material%surface = batch%surface
                    ! Vierter Wert: das wirksame Diffusmodell (eigenes des Teils, sonst das der Welt).
                    material%emissive = [batch%emissive, merge(batch%specular(6), real(scene%lights%diffuse_model, c_float), &
                                                               batch%specular(6) >= 0.0_c_float)]
                    material%scatter = batch%scatter
                    material%coat = batch%coat
                    material%sheen = batch%sheen
                    material%lightmap = 0.0_c_float
                    if (batch%additive) material%lightmap(2) = 1.0_c_float
                    ! Screen: unbeleuchtet wie Addierendes, dazu S auf 0..1 begrenzt (mesh.frag).
                    if (batch%destination_blend == DESTINATION_SCREEN) material%lightmap(2) = 2.0_c_float
                    material%lightmap(3:4) = batch%uv_shift
                    if (c_associated(batch%lightmap) .and. batch%mesh%mapped) material%lightmap(1) = batch%lightmap_scale
                    material%environment = 0.0_c_float
                    if (c_associated(batch%environment)) then
                        material%environment(1) = batch%environment_strength
                        if (batch%environment_double) material%environment(2) = 1.0_c_float
                    end if
                    material%environment(3) = batch%specular(5)
                    material%environment(4) = batch%normal_scale
                    material%specular = [min(DIELECTRIC_F0 * batch%specular(1:3), 1.0_c_float) * batch%specular(4), &
                                         batch%specular(4)]
                    ! x ist frei, y nennt die Schichten der Decals, z die Verdeckung aus der Datei (glTF
                    ! occlusionTexture) und die interpolierte Händigkeit der Tangenten, w die Stärke der Verdeckung.
                    material%mirror = [0.0_c_float, 0.0_c_float, &
                                       merge(1.0_c_float, 0.0_c_float, batch%surface_ao) + &
                                       merge(2.0_c_float, 0.0_c_float, batch%mesh%tangent_interpolated), &
                                       batch%occlusion_strength]
                    ! Die Schichten der Decals gelten den deckenden Teilen der Welt (Lauf 1, wie die Tiefe vorweg).
                    if (layers_on .and. kind == 1) material%mirror(2) = 1.0_c_float
                    material_bytes = int(c_sizeof(material)) - PARALLAX_VALUES * FLOAT_BYTES
                    material%specular_maps = [merge(1.0_c_float, 0.0_c_float, batch%specular_mapped), &
                        merge(1.0_c_float, 0.0_c_float, batch%specular_color_mapped), &
                        merge(1.0_c_float, 0.0_c_float, batch%emissive_mapped), 0.0_c_float]
                    if (use_maps) material%specular = batch%specular(1:4)
                    if (parallax) then
                        material%parallax = batch%parallax%values
                        material_bytes = int(c_sizeof(material))
                    end if
                    call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(material), &
                                                            int(material_bytes, uint32))
                    call sdl_draw_gpu_indexed_primitives(render_pass, int(indices, uint32), &
                                                         int(batch%instance_count, uint32), int(batch%first_index, uint32), &
                                                         0_sint32, int(batch%first_instance, uint32))
                    calls = calls + 1
                end associate
            end do
        end do

        ! Fotos zeichnen gegebenenfalls erneut, gehören aber nicht zur Bild-/Laufsumme.
        if (.not. self%still) then
            camera_draw_counts(:, view_index) = [calls, before, possible]
            camera_counts_known(view_index) = .true.
            camera_sums(:, view_index) = camera_sums(:, view_index) + int([calls, before, possible], int64)
            camera_frames(view_index) = camera_frames(view_index) + 1_int64
        end if

        ! Ohne Durchsichtiges (oder ohne Exemplare) endet der Durchgang mit mehreren Abtastungen erst hier.
        if (msaa .and. .not. settled) then
            if (stage_msaa) then
                render_pass = settle_samples(self, command_buffer, render_pass, view=view)
            else
                render_pass = settle_samples(self, command_buffer, render_pass)
            end if
        end if
        ! Bildraumverdeckung ohne POV-Modelle: an derselben Stelle wie vor ihrem Durchgang, nach allem Deckenden und
        ! Durchsichtigen der Welt, vor Partikeln, Welttext, Spiegelungen und Nebel. In die Szene gelegt (bake_occlusion),
        ! damit Bilder mit und ohne POV-Modell gleich rechnen und nichts Späteres mit abgedunkelt wird.
        if (.not. occlusion_done .and. occlusion_baked()) then
            call sdl_end_gpu_render_pass(render_pass)
            call prepare_occlusion()
            call bake_occlusion()
            render_pass = begin_stencil_continue(self, command_buffer, view)
        end if
        ! Nach den POV-Modellen geht es in der Szenentiefe weiter: Partikel und Welttext folgen.
        if (view_open) then
            call sdl_end_gpu_render_pass(render_pass)
            render_pass = begin_stencil_continue(self, command_buffer, view)
            view_open = .false.
        end if

        ! Partikel zuletzt: über allem, was deckt und durchscheint, vom Tiefentest verdeckt, wo etwas davorsteht.
        if (associated(scene%sprite_data) .and. scene%sprite_count > 0) then
            sprite_view%view_projection = uniforms%view_projection
            sprite_view%right = [view_right, 0.0_c_float]
            sprite_view%up = [view_up, 0.0_c_float]
            sprite_view%eye = [camera%eye, 1.0_c_float]
            sprite_buffers(1) = view%sprite_buffer
            wanted=self%sprite_pipeline
            if(use_air) wanted=self%air%graphics(8)
            call sdl_bind_gpu_graphics_pipeline(render_pass,wanted)
            if(use_air) then
                call bind_fragment_samplers(render_pass,1_uint32,air_bindings,2_uint32)
                call bind_fragment_storage_buffers(render_pass,0_uint32,world_buffers,1_uint32)
                call sdl_push_gpu_fragment_uniform_data(command_buffer,1_uint32,c_loc(air_parameters),int(c_sizeof(air_parameters),uint32))
            end if
            call bind_vertex_storage_buffers(render_pass, 0_uint32, sprite_buffers, 1_uint32)
            call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(sprite_view), &
                                                  int(c_sizeof(sprite_view), uint32))
            do group = 1, scene%sprite_groups
                if (scene%sprite_group_count(group) <= 0) cycle
                sprite_image(1)%texture = scene%sprite_group_image(group)
                sprite_image(1)%sampler = self%sampler
                call bind_fragment_samplers(render_pass, 0_uint32, sprite_image, 1_uint32)
                call sdl_draw_gpu_primitives(render_pass, int(6 * scene%sprite_group_count(group), uint32), 1_uint32, &
                                             int(6 * scene%sprite_group_first(group), uint32), 0_uint32)
            end do
        end if
        ! Welttext nach den Partikeln: Tiefentest gegen alles, was deckt, ohne selbst Tiefe zu schreiben.
        if (world_ready) call draw_world_texts(self, command_buffer, render_pass, scene, uniforms%view_projection, use_air, &
                                               air_bindings, world_buffers, air_parameters, width, height)
        ! Bänder zuletzt: unbeleuchtet, vom Tiefentest verdeckt, ohne Tiefe zu schreiben.
        if (ribbon_ready) then
            if (camera%ortho) then
                call draw_ribbons(self, command_buffer, render_pass, scene, uniforms%view_projection, &
                                [-view_forward, 0.0_c_float], view_up)
            else
                call draw_ribbons(self, command_buffer, render_pass, scene, uniforms%view_projection, &
                                [camera%eye, 1.0_c_float], view_up)
            end if
        end if

        call sdl_end_gpu_render_pass(render_pass)

        ! Decals: über das fertige Bild der Szene (draw_decals). Mit Bildraumverdeckung schon vor ihr (bake_occlusion).
        if (.not. decals_done) call draw_decals()

        if (present(resources)) then
            ! Bühnen schließen mit Deckung im Alpha ab (STAGE_ALPHA); die Pipelines entstehen beim ersten Mal.
            if (view%stage) then
                if (.not. self%effects%ensure_stage()) return
            end if
            call self%effects%finish_secondary(command_buffer, view%scene_texture, view%depth_texture, &
                view%finished, view%image, width, height, scene%lights%exposure, scene%lights%tone_mapping, &
                scene%lights%edge_filter /= EDGE_OFF, scene%lights%tone_look, stage=view%stage)
            return
        end if

        ! Den Rest übernimmt die Nachbearbeitung: Sie bringt das Zwischenbild fertig ins Ziel, samt Text.
        settings = post_settings_of(self, camera, scene, self%vision_in_window)
        if (pixel_pad>0) then
            settings%pixel_pad=pixel_pad
            settings%pixel_rest=scene%pixel_rest
        end if
        settings%dither_origin = -real(settings%pixel_pad,c_float)
        if (camera%ortho .and. settings%color%dither_world .and. settings%color%dither_size > 0) then
            ! In der Pixelansicht läuft der Farbabschluss vor der Vergrößerung.
            dither_extent = [width,height]
            if (settings%pixel_mode > 0) dither_extent = [view%depth_width,view%depth_height]-2*settings%pixel_pad
            settings%dither_origin = modulo([dot_product(camera%eye,tilted_right), -dot_product(camera%eye,tilted_up)] &
                * real(dither_extent(2),c_float)/camera%ortho_height - 0.5_c_float*dither_extent, &
                real(settings%color%dither_size,c_float)) - settings%pixel_pad
        end if
        ! Spiegelungen im Bildraum: bei halber Auflösung gesucht, dann zum Bild dazugelegt; vor dem Nebel, der auch
        ! über ihnen liegt. Reflexionsproben brauchen den Durchgang auch ohne Spiegelungen im Bildraum (sie hängen nicht
        ! an set-reflections; mit Stärke 0 läuft dort kein Strahl).
        if ((scene%lights%reflection_strength > 0.0_c_float &
             .or. (c_associated(self%probe_array) .and. .not. present(resources))) .and. .not. camera%ortho) then
            wanted=self%reflect_pipeline
            ! Halbierungen nach dem Treffer (set-reflection-refine) und Reflexionsproben wählen eine eigene Fassung.
            reflect_variant = 0
            if (scene%lights%reflection_refine) reflect_variant = 1
            ! Reflexionsproben nur im Hauptbild; ohne Proben kein Unterschied.
            probes_on = c_associated(self%probe_array) .and. .not. present(resources)
            ! Der Atlas des Tiefenfelds gehört zur Szene (engine_scene setzt ihn). Fehlt er, wird sonst ein
            ! Nullzeiger gebunden; dann entfällt der Durchgang mit den Proben, einmal gemeldet statt je Bild.
            if (probes_on .and. .not. c_associated(scene%probe_field_texture)) then
                if (.not. probes_without_field_told) &
                    print '(a)', "Renderer: Atlas des Tiefenfelds fehlt; Bild ohne Reflexionsproben."
                probes_without_field_told = .true.
                probes_on = .false.
            end if
            if (probes_on) reflect_variant = reflect_variant + 2
            reflect_samplers = 3 + merge(2, 0, probes_on)
            if (reflect_variant > 0) wanted = reflect_variant_pipeline(self, reflect_variant, reflect_samplers)
            if(c_associated(wanted)) then
            mirror%view_projection = uniforms%view_projection
            mirror%lens = [camera%near, camera%far, scene%lights%reflection_strength, scene%lights%reflection_reach]
            veil_target%texture = self%reflect_texture
            veil_target%load_op = SDL_GPU_LOADOP_DONT_CARE
            veil_target%store_op = SDL_GPU_STOREOP_STORE
            mirror_bindings(1)%texture = view%depth_texture
            mirror_bindings(1)%sampler = self%exact_sampler
            mirror_bindings(2)%texture = view%scene_texture
            mirror_bindings(2)%sampler = self%sampler
            mirror_bindings(3)%texture = view%surface_texture
            mirror_bindings(3)%sampler = self%exact_sampler
            if (probes_on) then
                ! Ein Würfel kennt keine Wiederholung, der trilineare Sampler passt.
                mirror_bindings(4)%texture = self%probe_array
                mirror_bindings(4)%sampler = self%sampler
                ! Die Messpunkte wie in mesh.frag (immer gültig): Sie sagen, wie viel Himmel dort eingerechnet ist.
                mirror_bindings(5)%texture = scene%probe_texture
                mirror_bindings(5)%sampler = scene%probe_sampler
                probed%base%view_projection = mirror%view_projection
                probed%base%lens = mirror%lens
                probed%info = self%probe_info
                probed%rows = self%probe_rows
            end if
            render_pass = begin_render_pass(command_buffer, veil_target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(render_pass, wanted)
            call bind_fragment_samplers(render_pass, 0_uint32, mirror_bindings, int(reflect_samplers, uint32))
            if (probes_on) then
                ! Der Rückfall liest bei Sichtbarkeit dieselbe Atlastextur des Tiefenfelds wie mesh.frag; ohne
                ! Feld eine winzige Ersatztextur (die Abfrage liest sie dann nicht).
                field_textures(1) = scene%probe_field_texture
                call bind_fragment_storage_textures(render_pass, 0_uint32, field_textures, 1_uint32)
            end if
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), int(c_sizeof(lighting), uint32))
            if (probes_on) then
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(probed), int(c_sizeof(probed), uint32))
            else
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(mirror), int(c_sizeof(mirror), uint32))
            end if
            call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(render_pass)

            veil_target%texture = view%scene_texture
            veil_target%load_op = SDL_GPU_LOADOP_LOAD
            mirror_bindings(1)%texture = self%reflect_texture
            mirror_bindings(1)%sampler = self%sampler
            render_pass = begin_render_pass(command_buffer, veil_target, 1_uint32, c_null_ptr)
            if (probes_on) call ensure_probe_apply(self)
            if (probes_on .and. c_associated(self%probe_apply_pipeline)) then
                call sdl_bind_gpu_graphics_pipeline(render_pass, self%probe_apply_pipeline)
                ! Die Proben nächster Nachbar: Bilinear mischten sie schon vor der Auswahl über die Kante der Fläche.
                mirror_bindings(1)%sampler = self%exact_sampler
                mirror_bindings(2)%texture = view%depth_texture
                mirror_bindings(2)%sampler = self%exact_sampler
                mirror_bindings(3)%texture = view%surface_texture
                mirror_bindings(3)%sampler = self%exact_sampler
                call bind_fragment_samplers(render_pass, 0_uint32, mirror_bindings, 3_uint32)
                call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(mirror%lens), 16_uint32)
            else
            call sdl_bind_gpu_graphics_pipeline(render_pass, self%reflect_apply_pipeline)
            call bind_fragment_samplers(render_pass, 0_uint32, mirror_bindings, 1_uint32)
            end if
            call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(render_pass)
            end if
        end if
        ! Volumetrischer Nebel: erst bei halber Auflösung in sein eigenes Bild, dann über die Szene.
        if (.not. use_air .and. scene%lights%volume_density > 0.0_c_float .and. .not. camera%ortho) then
            volume%lens = [0.0_c_float, 0.0_c_float, camera%near, camera%far]
            volume%settings = [scene%lights%volume_density, scene%lights%volume_reach, scene%lights%volume_forward, 0.0_c_float]
            veil_target%texture = view%volume_texture
            veil_target%load_op = SDL_GPU_LOADOP_DONT_CARE
            veil_target%store_op = SDL_GPU_STOREOP_STORE
            veil_bindings(1)%texture = view%depth_texture
            veil_bindings(1)%sampler = self%exact_sampler
            veil_bindings(2)%texture = self%shadow_map
            veil_bindings(2)%sampler = self%shadow_sampler
            render_pass = begin_render_pass(command_buffer, veil_target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(render_pass, self%volume_pipeline)
            call bind_fragment_samplers(render_pass, 0_uint32, veil_bindings, 2_uint32)
            call bind_fragment_storage_buffers(render_pass, 0_uint32, light_buffers, 1_uint32)
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), int(c_sizeof(lighting), uint32))
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(volume), int(c_sizeof(volume), uint32))
            call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(render_pass)

            veil_target%texture = view%scene_texture
            veil_target%load_op = SDL_GPU_LOADOP_LOAD
            veil_bindings(1)%texture = view%volume_texture
            veil_bindings(1)%sampler = self%sampler
            render_pass = begin_render_pass(command_buffer, veil_target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(render_pass, self%volume_apply_pipeline)
            call bind_fragment_samplers(render_pass, 0_uint32, veil_bindings, 1_uint32)
            call sdl_draw_gpu_primitives(render_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(render_pass)
        end if
        if (scene%flares%count > 0 .and. .not. camera%ortho) call prepare_flares(self, command_buffer, scene, camera, uniforms%view_projection, &
            program_projection(3), view%depth_texture, view%depth_height, lighting, &
            air_parameters, use_air, settings)
        if (.not. occlusion_done) call prepare_occlusion()
        call self%effects%finish(command_buffer, view%scene_texture, view%depth_texture, color_texture, view%depth_width, &
                                 view%depth_height, width, height, settings, overlay, self%lines, &
                                 merge(scene%line_count, 0, associated(scene%line_data)), uniforms%view_projection, &
                                 camera%eye, draw_overlay)

    contains
        ! Modellkarten behalten die Wiederholung bzw. Klemmung ihres Materials.
        function material_sampler(wrap_u, wrap_v, nearest, mips, mip_nearest, anisotropy) result(sampler)
            integer, intent(in) :: wrap_u, wrap_v
            logical, intent(in) :: nearest, mips, mip_nearest
            integer, intent(in), optional :: anisotropy
            type(c_ptr) :: sampler

            sampler = dependent_sampler(self, wrap_u, wrap_v, nearest, mips, mip_nearest, anisotropy)
        end function material_sampler


        ! Bildraumverdeckung der Welt in den Befehlspuffer (post%occlude, occlusion_cortao.f90), einmal je Bild. Ohne
        ! perspektivische Kamera, ohne Verdeckungsstärke und für Ansichten mit eigenem Abschluss (resources) kostet
        ! sie nichts: dann bleibt der Abschluss ohne sie.
        subroutine prepare_occlusion()
            occlusion_done = .true.
            if (present(resources)) return
            call self%effects%occlude(command_buffer, view%depth_texture, view%surface_texture, view%depth_width, &
                view%depth_height, width, height, camera%fov_y, camera%near, camera%far, &
                merge(0.0_c_float, scene%lights%occlusion_strength, camera%ortho), scene%lights%occlusion_radius, &
                occlusion_axes)
        end subroutine prepare_occlusion

        ! Decals: über das Bild der Welt, mit ihrer Tiefe und ihren Normalen als Texturen (deshalb ein eigener Durchgang
        ! ohne Tiefenziel). Vor Spiegelungen und Nebel, die auch über ihnen liegen; mit Bildraumverdeckung auch vor ihr
        ! (bake_occlusion dunkelt dann Welt und übermalende Decals gemeinsam ab). Einmal je Bild.
        subroutine draw_decals()
            decals_done = .true.
            ! Decals: über das fertige Bild der Szene, mit ihrer Tiefe und ihren Normalen als Texturen (deshalb ein
            ! eigener Durchgang ohne Tiefenziel). Vor Spiegelungen und Nebel, die auch über ihnen liegen.
            if (associated(scene%decal_groups) .and. scene%decal_count > 0 .and. .not. camera%ortho) then
                decal_lens%lens = [camera%near, camera%far, real(view%depth_width, c_float), real(view%depth_height, c_float)]
                veil_target%texture = view%scene_texture
                veil_target%load_op = SDL_GPU_LOADOP_LOAD
                veil_target%store_op = SDL_GPU_STOREOP_STORE
                decal_bindings(1)%texture = view%depth_texture
                decal_bindings(1)%sampler = self%exact_sampler
                decal_bindings(2)%texture = view%surface_texture
                decal_bindings(2)%sampler = self%exact_sampler
                decal_bindings(3)%texture = self%shadow_map
                decal_bindings(3)%sampler = self%shadow_sampler
                decal_bindings(4)%sampler = self%sampler
                decal_buffers = [view%decal_buffer, view%light_buffer]
                render_pass = begin_render_pass(command_buffer, veil_target, 1_uint32, c_null_ptr)
                do group = 1, size(scene%decal_groups)
                    associate (g => scene%decal_groups(group))
                        if (g%count <= 0 .or. .not. c_associated(g%texture)) cycle
                        ! Decals mit Schichten sind schon in der Fläche; hier nur noch ihr Eigenleuchten.
                        ! Ohne Schichten in diesem Bild (Bühne, fehlende Pipeline) malt es wie ein übermalendes Decal.
                        if (g%layers .and. layers_on .and. .not. g%glow) cycle
                        if (g%material) then
                            wanted = decal_material_pipeline(self, g%multiply .and. .not. (g%layers .and. layers_on), use_air)
                            if (.not. c_associated(wanted)) cycle
                            call sdl_bind_gpu_graphics_pipeline(render_pass, wanted)
                            if (use_air) then
                                call bind_fragment_samplers(render_pass, 8_uint32, air_bindings, 2_uint32)
                                call bind_fragment_storage_buffers(render_pass, 2_uint32, world_buffers, 1_uint32)
                                call sdl_push_gpu_fragment_uniform_data(command_buffer, 2_uint32, c_loc(air_parameters), &
                                                                        int(c_sizeof(air_parameters), uint32))
                            end if
                            call bind_decal_material(self, command_buffer, render_pass, scene, g, view%depth_texture, &
                                                     view%surface_texture, use_air, g%layers .and. layers_on, decal_buffers)
                            call bind_vertex_storage_buffers(render_pass, 0_uint32, decal_buffers(1:1), 1_uint32)
                        else
                        wanted=merge(self%decal_multiply_pipeline,self%decal_pipeline,g%multiply)
                        if(use_air) wanted=merge(self%air%graphics(10),self%air%graphics(9),g%multiply)
                        call sdl_bind_gpu_graphics_pipeline(render_pass,wanted)
                        if(use_air) then
                            call bind_fragment_samplers(render_pass,4_uint32,air_bindings,2_uint32)
                            call bind_fragment_storage_buffers(render_pass,2_uint32,world_buffers,1_uint32)
                            call sdl_push_gpu_fragment_uniform_data(command_buffer,2_uint32,c_loc(air_parameters),int(c_sizeof(air_parameters),uint32))
                        end if
                        decal_bindings(4)%texture = g%texture
                        call bind_fragment_samplers(render_pass, 0_uint32, decal_bindings, 4_uint32)
                        call bind_vertex_storage_buffers(render_pass, 0_uint32, decal_buffers(1:1), 1_uint32)
                        call bind_fragment_storage_buffers(render_pass, 0_uint32, decal_buffers, 2_uint32)
                        end if
                        call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), &
                                                              int(16 * FLOAT_BYTES, uint32))
                        call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), &
                                                                int(c_sizeof(lighting), uint32))
                        call sdl_push_gpu_fragment_uniform_data(command_buffer, 1_uint32, c_loc(decal_lens), &
                                                                int(c_sizeof(decal_lens), uint32))
                        call sdl_draw_gpu_primitives(render_pass, 36_uint32, int(g%count, uint32), 0_uint32, int(g%first, uint32))
                    end associate
                end do
                call sdl_end_gpu_render_pass(render_pass)
            end if
        end subroutine draw_decals

        ! Ob die Bildraumverdeckung in diesem Bild läuft und in die Szene gelegt wird (dann kommen die Decals vorher).
        logical function occlusion_baked()
            occlusion_baked = .not. present(resources) .and. .not. camera%ortho &
                              .and. scene%lights%occlusion_strength > 0.0_c_float
        end function occlusion_baked

        ! Vor dem Durchgang der POV-Modelle: Die Verdeckung der Welt dunkelt die Szene gleich ab (cortao_apply.frag,
        ! Faktor mix(1, Verdeckung, Stärke) wie in tonemap.frag), der Abschluss wendet sie danach nicht noch einmal
        ! an (take_occlusion). Ohne Verdeckung in diesem Bild geschieht nichts.
        subroutine bake_occlusion()
            type(c_ptr) :: occlusion_texture, apply_pass
            type(sdl_gpu_color_target_info) :: apply_target
            type(sdl_gpu_texture_sampler_binding) :: apply_binding(1)
            real(c_float), target :: apply_values(4)

            occlusion_texture = self%effects%take_occlusion()
            if (.not. c_associated(occlusion_texture)) return
            if (.not. decals_done) call draw_decals()
            apply_target%texture = view%scene_texture
            apply_target%load_op = SDL_GPU_LOADOP_LOAD
            apply_target%store_op = SDL_GPU_STOREOP_STORE
            apply_binding(1)%texture = occlusion_texture
            apply_binding(1)%sampler = self%exact_sampler
            apply_values = [scene%lights%occlusion_strength, 0.0_c_float, 0.0_c_float, 0.0_c_float]
            apply_pass = begin_render_pass(command_buffer, apply_target, 1_uint32, c_null_ptr)
            call sdl_bind_gpu_graphics_pipeline(apply_pass, self%occlusion_apply_pipeline)
            call bind_fragment_samplers(apply_pass, 0_uint32, apply_binding, 1_uint32)
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(apply_values), &
                                                    int(c_sizeof(apply_values), uint32))
            call sdl_draw_gpu_primitives(apply_pass, 3_uint32, 1_uint32, 0_uint32, 0_uint32)
            call sdl_end_gpu_render_pass(apply_pass)
            ! Uniform-Daten gelten für den ganzen Befehlsbuffer: Platz 0 des Fragments gehört danach wieder dem
            ! Lighting-Block, den die POV-Modelle lesen.
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), int(c_sizeof(lighting), uint32))
        end subroutine bake_occlusion

        ! Ob ein Auftrag in diesen Durchgang gehört. Dieselben Bedingungen wie in der Schleife, damit das
        ! Zusammenfassen benachbarter Aufträge keinen überspringt.
        pure function batch_here(batch, run_kind_value, run_mask_value, capacity) result(here)
            type(draw_batch), intent(in) :: batch
            integer, intent(in) :: run_kind_value, run_mask_value, capacity
            logical :: here

            here = .false.
            if (batch%stencil_volume > 0) return
            select case (run_kind_value)
            case (1, 5)
                if (batch%transparent .or. batch%stencil_mask > 0) return
            case (2, 6)
                if (.not. batch%transparent .or. batch%stencil_mask > 0) return
            case (4)
                ! Eigener Durchgang, nur POV-Modelle.
            case default
                if (batch%stencil_mask /= run_mask_value) return
            end select
            ! POV-Modelle nur im eigenen Durchgang, alles Übrige nie dort.
            if ((run_kind_value == 4) .neqv. batch%view_model) return
            if ((run_kind_value == 5 .or. run_kind_value == 6) .neqv. batch%sky_model) return
            here = camera_drawable(batch, capacity)
        end function batch_here

        ! Beginn der Himmelsmodelle im Durchgang der Szene, gleich nach dem Himmel der Umgebung: Blick nur aus der
        ! Drehung der Kamera (sie steht im Ursprung, engine_sky_models nimmt den Ort aus den Matrizen), ohne ferne
        ! Schnittebene (SKY_MODEL_FAR), Licht ohne Nebel, Lampen, Schatten und Messpunkte.
        subroutine begin_sky_models()
            sky_camera = camera
            sky_camera%target = camera%target - camera%eye
            sky_camera%eye = 0.0_c_float
            sky_camera%far = max(camera%far, SKY_MODEL_FAR)
            ! Nah-Ebene mindestens SKY_MODEL_NEAR: Die Tiefe trennt dann auch in großer Ferne fein (bei 2.500 Einheiten
            ! etwa 0,4 statt 4 mit der Nah-Ebene 0,1 der Kamera); Himmelsmodelle liegen fern.
            sky_camera%near = max(camera%near, SKY_MODEL_NEAR)
            scene_projection = uniforms%view_projection
            uniforms%view_projection = camera_matrix(sky_camera, program_projection(3))
            uniforms%eye(1:3) = 0.0_c_float
            sky_lighting = lighting
            sky_lighting%camera_position = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            sky_lighting%fog(4) = 0.0_c_float
            sky_lighting%fog_range(1:2) = 0.0_c_float
            sky_lighting%counts(1) = 0_c_int
            sky_lighting%shadow_settings(1) = 0.0_c_float
            sky_lighting%probe_origin(4) = 0.0_c_float
            sky_lighting%clouds(4) = 0.0_c_float
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(sky_lighting), &
                                                    int(c_sizeof(sky_lighting), uint32))
            sky_open = .true.
        end subroutine begin_sky_models

        ! Ende der Himmelsmodelle: Die Szene beginnt einen neuen Durchgang über ihrer Farbe, mit leerer Tiefe und
        ! leerer Oberfläche (Normale und Glätte: Himmelsmodelle spiegeln nicht), und mit Kamera und Licht der Szene.
        subroutine end_sky_models()
            call sdl_end_gpu_render_pass(render_pass)
            uniforms%view_projection = scene_projection
            uniforms%eye(1:3) = camera%eye
            call sdl_push_gpu_fragment_uniform_data(command_buffer, 0_uint32, c_loc(lighting), &
                                                    int(c_sizeof(lighting), uint32))
            if (msaa) then
                render_pass = begin_msaa_pass(self, command_buffer, clear_color, keep=masks .and. last_mask > 0, &
                                              stencil=masks, compress_weight=lighting%fog_range(3), load_color=.true.)
            else
                scene_targets(1)%load_op = SDL_GPU_LOADOP_LOAD
                render_pass = sdl_begin_gpu_render_pass(command_buffer, scene_targets(1), 2_uint32, depth_target)
            end if
            bound = c_null_ptr
            sky_open = .false.
        end subroutine end_sky_models

        ! Einmal je Lauf sagen, dass durchsichtige Teile von Himmelsmodellen mit Mehrfachabtastung fehlen.
        subroutine note_sky_msaa()
            logical, save :: told = .false.
            if (told) return
            told = .true.
            print '(a)', "Himmelsmodell: Durchsichtige Teile fehlen mit Mehrfachabtastung (set-multisampling); " // &
                "die deckenden stehen im Bild."
        end subroutine note_sky_msaa

        ! Baut die Schablone der Maske mask_value auf: jedes Volumen dieses Auftrags gegen die vorhandene
        ! Szenentiefe, ohne Farbe und Tiefe zu schreiben. Erst alle Rückseiten (erhöhen), dann alle Vorderseiten
        ! (verringern): Nur so kann der sättigende Zähler bei null nicht unterlaufen, und ein Flächenpaar hinter der
        ! Szenenfläche hebt sich in jedem Fall auf. Der Fragment-Shader schreibt nichts; gebunden wird nur, was der
        ! Eckpunkt-Shader liest (Matrizen, Exemplarnummer, Pose und Haut wie bei jedem Modell).
        subroutine draw_stencil_volumes(mask_value)
            integer, intent(in) :: mask_value

            call draw_volume_side(mask_value, .true.)
            call draw_volume_side(mask_value, .false.)
        end subroutine draw_stencil_volumes

        subroutine draw_volume_side(mask_value, increment)
            integer, intent(in) :: mask_value
            logical, intent(in) :: increment

            integer :: j
            type(c_ptr) :: volume_pipeline

            do j = 1, size(scene%batches)
                associate (batch => scene%batches(j))
                    if (batch%stencil_volume /= mask_value) cycle
                    if (.not. camera_drawable(batch, view%instance_capacity)) cycle
                    volume_pipeline = stencil_volume_of(self, batch, sample_count, increment)
                    if (.not. c_associated(volume_pipeline)) cycle
                    call sdl_bind_gpu_graphics_pipeline(render_pass, volume_pipeline)
                    vertex_bindings(1)%buffer = batch%mesh%vertex_buffer
                    vertex_bindings(3)%buffer = batch%mesh%skin_buffer
                    index_binding%buffer = batch%mesh%index_buffer
                    call bind_vertex_buffers(render_pass, 0_uint32, vertex_bindings, &
                                             merge(3_uint32, 2_uint32, batch%skinned))
                    call sdl_bind_gpu_index_buffer(render_pass, index_binding, SDL_GPU_INDEXELEMENTSIZE_32BIT)
                    uniforms%base_color = 0.0_c_float
                    uniforms%eye(4) = real(batch%model_index, c_float)
                    uniforms%sway = 0.0_c_float
                    uniforms%nature = 0.0_c_float
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 0_uint32, c_loc(uniforms), draw_bytes)
                    morph = 0.0_c_float
                    morph(1:4) = extras_of(batch)
                    call sdl_push_gpu_vertex_uniform_data(command_buffer, 1_uint32, c_loc(morph), 16_uint32)
                    storage_buffers(1) = view%transform_buffer
                    storage_buffers(2) = self%no_extras
                    call bind_vertex_storage_buffers(render_pass, 0_uint32, storage_buffers, 2_uint32)
                    call sdl_draw_gpu_indexed_primitives(render_pass, int(batch%index_count, uint32), &
                                                         int(batch%instance_count, uint32), int(batch%first_index, uint32), &
                                                         0_sint32, int(batch%first_instance, uint32))
                end associate
            end do
        end subroutine draw_volume_side

    end subroutine draw_scene

    ! Eine geliehene Sicht auf die Hauptressourcen: keine Anlage, Freigabe oder Zustandsänderung.
    function main_resources(self) result(view)
        class(scene_renderer), intent(in) :: self
        type(view_resources) :: view

        view%scene_texture = self%scene_texture
        view%depth_texture = self%depth_texture
        view%volume_texture = self%volume_texture
        view%surface_texture = self%surface_texture
        view%transform_buffer = self%transform_buffer
        view%transform_transfer = self%transform_transfer
        view%instance_buffer = self%instance_buffer
        view%instance_transfer = self%instance_transfer
        view%light_buffer = self%light_buffer
        view%light_transfer = self%light_transfer
        view%light_capacity = self%light_capacity
        view%sprite_buffer = self%sprite_buffer
        view%sprite_transfer = self%sprite_transfer
        view%decal_buffer = self%decal_buffer
        view%decal_transfer = self%decal_transfer
        view%capacity = self%capacity
        view%instance_capacity = self%instance_capacity
        view%depth_width = self%depth_width
        view%depth_height = self%depth_height
    end function main_resources

    ! Pipeline, die die Reflexionsproben ins Bild legt; beim ersten Gebrauch angelegt.
    subroutine ensure_probe_apply(self)
        class(scene_renderer), intent(inout) :: self

        if (.not. c_associated(self%probe_apply_pipeline)) &
            self%probe_apply_pipeline = create_screen_pipeline(self%device, "build/shaders/reflect_apply_probes.frag.spv", &
                SCENE_FORMAT, self%depth_format, samplers=3, with_depth=.false., additive=.true.)
    end subroutine ensure_probe_apply

    ! Fassung variant von reflect.frag (1 Halbierungen, 2 Proben, 3 beides); beim ersten Gebrauch angelegt. Fehlt sie,
    ! eine Zeile und NULL (der Durchgang entfällt dann).
    function reflect_variant_pipeline(self, variant, samplers) result(pipeline)
        class(scene_renderer), intent(inout) :: self
        integer, intent(in) :: variant, samplers
        type(c_ptr) :: pipeline

        character(len=*), parameter :: SUFFIX(3) = [character(len=14) :: '_refine', '_probes', '_probes_refine']

        if (.not. self%reflect_variant_tried(variant)) then
            self%reflect_variant_tried(variant) = .true.
            self%reflect_variants(variant) = create_screen_pipeline(self%device, 'build/shaders/reflect' &
                // trim(SUFFIX(variant)) // '.frag.spv', &
                SCENE_FORMAT, self%depth_format, samplers=samplers, uniform_buffers=2, &
                storage_buffers=0, storage_textures=merge(1, 0, iand(variant, 2) /= 0), &
                with_depth=.false.)
            if (.not. c_associated(self%reflect_variants(variant))) &
                print '(2a)', 'Spiegelung nicht verfügbar: Pipeline fehlt für reflect', trim(SUFFIX(variant))
        end if
        pipeline = self%reflect_variants(variant)
    end function reflect_variant_pipeline

    ! Reflexionsproben für die nächsten Bilder: das Cube-Array, x Zahl der Proben und y höchste Stufe in info, die Tabelle
    ! (geliehen). Ohne Argumente (oder mit NULL): keine.
    subroutine set_reflection_probes(self, texture, info, rows)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: texture
        real(c_float), intent(in) :: info(4)
        real(c_float), intent(in), target :: rows(4, PROBE_ROWS, MAX_REFLECTION_PROBES)

        self%probe_array = texture
        self%probe_info = info
        self%probe_rows => rows
    end subroutine set_reflection_probes

    ! Das fertige Bild der Ansicht auf dem Platz place (Vorgabe 1). Der Zeiger ist geliehen, bis release_secondary,
    ! Größenwechsel oder destroy; vor dem ersten Bild NULL.
    function secondary_image(self, place) result(image)
        class(scene_renderer), intent(in) :: self
        integer, intent(in), optional :: place
        type(c_ptr) :: image

        integer :: k

        image = c_null_ptr
        k = 1
        if (present(place)) k = place
        if (k < 1 .or. k > MAX_VIEWS) return
        if (self%secondaries(k)%valid) image = self%secondaries(k)%image
    end function secondary_image

    ! Zeichnet im offenen Befehlspuffer jede Ansicht, deren Auftrag zugeordnet ist, in Folge der Plätze (fest,
    ! unabhängig von Threads), und bindet ihr Bild an die Textschicht. Wechselt die Größe eines Platzes, löst die
    ! Textschicht vorher den alten Zeiger (draw_secondary gibt den Satz dann frei). Falsch, wenn eine scheitert.
    function draw_views(self, command_buffer, secondary, overlay) result(ok)
        class(scene_renderer), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer
        type(secondary_ref), intent(in) :: secondary(:)
        type(text_layer), intent(inout) :: overlay
        logical :: ok

        integer :: k

        ok = .true.
        do k = 1, min(size(secondary), MAX_VIEWS)
            if (.not. associated(secondary(k)%request)) cycle
            associate (request => secondary(k)%request)
                if (request%width /= self%secondaries(k)%depth_width .or. &
                    request%height /= self%secondaries(k)%depth_height) call overlay%set_view_image(k, c_null_ptr)
                if (.not. self%draw_secondary(command_buffer, request, k)) ok = .false.
                ! Der Kasten einer Bühne mischt vormultipliziert (Spielbild scheint durch).
                call overlay%set_view_premultiplied(k, request%stage)
            end associate
            call overlay%set_view_image(k, self%secondary_image(k))
        end do
    end function draw_views

    ! Nach einem gescheiterten Bild: die Bilder der beteiligten Ansichten gelten nicht.
    subroutine drop_views(self, secondary, overlay)
        class(scene_renderer), intent(inout) :: self
        type(secondary_ref), intent(in) :: secondary(:)
        type(text_layer), intent(inout) :: overlay

        integer :: k

        do k = 1, min(size(secondary), MAX_VIEWS)
            if (.not. associated(secondary(k)%request)) cycle
            self%secondaries(k)%valid = .false.
            call overlay%set_view_image(k, c_null_ptr)
        end do
    end subroutine drop_views

    ! Der Uniform-Block Morph (shaders/morph.glsl) für einen Auftrag: ob sein Modell Eckpunktfarben hat, wie viele
    ! Verformungen und Eckpunkte, und wo hinter der Matrix des Exemplars die Gewichte stehen.
    pure function extras_of(batch) result(morph)
        type(draw_batch), intent(in) :: batch
        real(c_float) :: morph(4)

        morph = 0.0_c_float
        if (.not. c_associated(batch%mesh%extras_buffer)) return
        morph = [merge(1.0_c_float, 0.0_c_float, batch%mesh%colored) + merge(2.0_c_float, 0.0_c_float, batch%mesh%mapped) &
                 + merge(4.0_c_float, 0.0_c_float, batch%mesh%tangented) &
                 + merge(8.0_c_float, 0.0_c_float, batch%mesh%tangent_morphed) &
                 + merge(16.0_c_float, 0.0_c_float, batch%mesh%uv_maps) &
                 + merge(32.0_c_float, 0.0_c_float, batch%mesh%uv_inputs) &
                 + merge(64.0_c_float, 0.0_c_float, batch%mesh%attributes) &
                 + merge(128.0_c_float, 0.0_c_float, batch%mesh%skin_directions), &
                 real(batch%mesh%morph_count, c_float), &
                 real(batch%mesh%vertex_count, c_float), real(batch%weights_offset, c_float)]
    end function extras_of

    ! Vier Bits je 2D-Karte, null ohne neue Wahl.
    pure integer function border_flags(wrap, nearest, mips) result(flags)
        integer, intent(in) :: wrap(2)
        logical, intent(in) :: nearest, mips
        flags = 0
        if (.not. any(wrap == 4)) return
        flags = merge(1, 0, wrap(1) == 4) + merge(2, 0, wrap(2) == 4) &
            + merge(4, 0, nearest) + merge(8, 0, mips)
    end function border_flags

    pure function uv_draw_of(batch, clocks, stage, view_projection, projection, screen) result(block)
        type(draw_batch), intent(in) :: batch
        real(c_float), intent(in) :: clocks(16)
        type(uv_draw_uniforms) :: block
        integer, optional, intent(in) :: stage
        ! Projektion mal Blick und die Größen der Projektion (near, far, aspect, 0); ohne Angabe null. Sie lesen
        ! clip und projection auf jedem Teil mit Programm, dazu scene-distance.
        real(c_float), intent(in), optional :: view_projection(4, 4), projection(4)
        ! Größe des Bildes (Breite, Höhe, 0, 0) für screen-uv; ohne Angabe null.
        real(c_float), intent(in), optional :: screen(4)
        integer :: clock, used, selected, target, map_slot, flags

        selected = 0
        if (present(stage)) selected = stage
        block%view_projection = 0.0_c_float
        if (present(view_projection)) block%view_projection = view_projection
        block%projection = 0.0_c_float
        if (present(projection)) block%projection = projection
        block%screen = 0.0_c_float
        if (present(screen)) block%screen = screen
        block%maps = batch%uv_program(1:4)
        block%vertices = batch%uv_program(5:8)
        ! Farbprogramm und Materialparameter.
        block%color = batch%uv_program(9:12)
        ! Color.z war frei. Je Karte vier Bits: border U/V, nearest, Mips.
        ! Ohne border bleibt auch dieses Uniformwort unverändert.
        do map_slot = 0, 2
            if (map_slot == 0) then
                flags = border_flags(batch%dependent%wrap, batch%dependent%nearest, batch%dependent%mips)
            else
                flags = border_flags(batch%dependent%program_wrap(:, map_slot), &
                    batch%dependent%program_nearest(map_slot), batch%dependent%program_mips(map_slot))
            end if
            block%color(3) = ior(block%color(3), ishft(int(flags, c_int32_t), 4 * map_slot))
        end do
        block%params = transfer(batch%uv_program(13:28), 0.0_c_float, 16)
        ! Die zusätzlichen Materialvierer dieses Teils (Wort 29..40); ohne Angabe null.
        block%dynamic = transfer(batch%uv_program(29:40), 0.0_c_float, 12)
        block%clocks = 0.0_c_float
        used = 0
        do clock = 0, 15
            if (.not. btest(batch%uv_program(4), clock) .or. used >= size(block%clocks)) cycle
            used = used + 1
            block%clocks(used) = clocks(clock + 1)
        end do
        if (any(batch%uv_clock_route(:, selected) /= 0)) then
            used = 0
            do clock = 0, 15
                if (.not. btest(batch%uv_program(4), clock) .or. used >= size(block%clocks)) cycle
                used = used + 1
                target = ieor(clock, int(ibits(batch%uv_clock_route(clock / 8 + 1, selected), mod(clock, 8) * 4, 4)))
                block%clocks(used) = clocks(target + 1)
            end do
        end if
    end function uv_draw_of

    ! --- Schablonenmasken -----------------------------------------------------

    ! Lädt den Vorrat der UV-Programme der Szene in einen neuen Speicher-Buffer (abgeschlossen bei Rückkehr) und gibt
    ! den alten frei. Ohne Gerät oder Vorrat bleibt der Buffer leer; die Aufträge mit Programm entfallen dann.
    subroutine upload_uv_programs(self, scene)
        class(scene_renderer), intent(inout) :: self
        type(frame_scene), intent(in) :: scene

        if (c_associated(self%uv_program_buffer)) call sdl_release_gpu_buffer(self%device, self%uv_program_buffer)
        self%uv_program_buffer = c_null_ptr
        self%uv_program_version = scene%uv_program_version
        if (.not. associated(scene%uv_program_words)) return
        if (size(scene%uv_program_words) == 0) return
        self%uv_program_buffer = create_buffer_from(self%device, SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ, &
                                                    c_loc(scene%uv_program_words(1, 1)), &
                                                    size(scene%uv_program_words) * 4)
        if (.not. c_associated(self%uv_program_buffer)) &
            print '(a)', "Renderer: Buffer der UV-Programme fehlt; Aufträge mit Programm entfallen."
    end subroutine upload_uv_programs

    ! Fertiges Bild unmittelbar vor Vergrößerung und Oberfläche, ohne die Szene erneut zu zeichnen.
    function save_internal(self, path) result(ok)
        use :: compute, only: download_texture_bytes
        use :: images, only: write_png
        class(scene_renderer), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: ok
        type(c_ptr) :: texture
        integer :: width, height
        integer(c_int8_t), allocatable, target :: bytes(:)
        integer(c_int8_t), allocatable :: cropped(:,:,:)
        integer(c_int8_t), pointer, contiguous :: pixels(:,:,:)
        ok = .false.
        texture = c_null_ptr
        if (self%scene_pixels(3) /= 0) texture = self%effects%finished_texture(self%depth_texture)
        if (.not. c_associated(texture)) then
            print '(a)', "Internes Foto braucht ein gezeichnetes Bild im Pixelmodus."
            return
        end if
        if (.not. any(self%color_format == [BLUE_FIRST_FORMATS, RED_FIRST_FORMATS])) return
        width = self%depth_width
        height = self%depth_height
        allocate(bytes(4*width*height))
        call download_texture_bytes(self%device, texture, bytes, [width,height,1], ok)
        if (.not. ok) return
        pixels(1:4,1:width,1:height) => bytes
        if (any(self%color_format == BLUE_FIRST_FORMATS)) pixels([1,3],:,:) = pixels([3,1],:,:)
        if (height==self%scene_pixels(2)+2) then
            cropped = pixels(:,2:width-1,2:height-1)
            ok = write_png(path, cropped)
        else
            ok=write_png(path,pixels)
        end if
    end function save_internal

    ! Die rohen Halbzahl-Bits des zuletzt gezeichneten HDR-Zwischenbilds (vier Kanäle zu 16 Bit je Bildpunkt, Zeile
    ! zuerst). Nur für Prüfungen wie das Zielalpha der Zielfarbmischung: Das fertige Foto setzt Alpha auf 1, der
    ! Zielkanal der Mischung ist sonst nirgends zu sehen. Wartet auf die Karte; nie je Bild aufrufen. Ohne gezeichnetes
    ! Bild bleibt das Feld leer (Größe 0).
    subroutine fetch_scene_color(self, bits)
        class(scene_renderer), intent(inout) :: self
        integer(c_int16_t), allocatable, intent(out) :: bits(:, :, :)

        type(sdl_gpu_texture_region) :: source
        type(sdl_gpu_texture_transfer_info) :: destination
        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(c_ptr) :: transfer_buffer, command_buffer, copy_pass, mapped
        integer(c_int16_t), pointer :: downloaded(:, :, :)
        integer :: width, height
        logical :: ok

        if (.not. c_associated(self%scene_texture)) return
        width = self%depth_width
        height = self%depth_height
        if (width <= 0) return
        if (height <= 0) return
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_DOWNLOAD
        transfer_info%size = int(8 * width * height, uint32)
        transfer_buffer = sdl_create_gpu_transfer_buffer(self%device, transfer_info)
        if (.not. c_associated(transfer_buffer)) return
        command_buffer = sdl_acquire_gpu_command_buffer(self%device)
        source%texture = self%scene_texture
        source%w = int(width, uint32)
        source%h = int(height, uint32)
        source%d = 1
        destination%transfer_buffer = transfer_buffer
        destination%pixels_per_row = int(width, uint32)
        destination%rows_per_layer = int(height, uint32)
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        call sdl_download_from_gpu_texture(copy_pass, source, destination)
        call sdl_end_gpu_copy_pass(copy_pass)
        ok = sdl_submit_gpu_command_buffer(command_buffer)
        if (ok) ok = sdl_wait_for_gpu_idle(self%device)
        if (ok) then
            mapped = sdl_map_gpu_transfer_buffer(self%device, transfer_buffer, .false._c_bool)
            if (c_associated(mapped)) then
                call c_f_pointer(mapped, downloaded, [4, width, height])
                allocate (bits(4, width, height))
                bits = downloaded
                call sdl_unmap_gpu_transfer_buffer(self%device, transfer_buffer)
            end if
        end if
        call sdl_release_gpu_transfer_buffer(self%device, transfer_buffer)
    end subroutine fetch_scene_color

end module renderer
