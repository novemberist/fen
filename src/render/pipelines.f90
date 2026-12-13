! Erzeugt die GPU-Objekte, die der Renderer einmal beim Start anlegt: die Pipelines für Szene, Schatten, Himmel,
! Partikel, Decals, Wasser und die Durchgänge über das ganze Bild (Tonwertkurve und Verwandte), die Sampler und die
! Schattenkarte. Hier steht, wie die Vertex-Daten aufgebaut sind und welche
! Zustände (Tiefe, Blending, Culling) jede Pipeline hat; gezeichnet wird in renderer.
module pipelines
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_int32_t, c_loc, c_null_ptr, c_ptr
    use :: gpu_helpers, only: load_shader
    use :: meshes, only: FLOAT_BYTES, FLOATS_PER_VERTEX
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_PIPELINES
    use :: uv_specialization, only: uv_special_length, UV_FAMILY_LIT, UV_FAMILY_PROC, UV_FAMILY_SPEC, UV_FAMILY_SHORT, &
                                 UV_VERTEX_SPECIAL_CONSTANTS
    use :: multisampling, only: DEPTH_BITS_FORMAT, SURFACE_BITS_FORMAT, sample_count_code
    implicit none
    private

    public :: supported_depth_format, create_pipeline, create_screen_pipeline, create_sampler, create_shadow_objects
    public :: map_sampler_info
    public :: create_atlas_pipeline
    public :: create_shadow_pipeline, create_sprite_pipeline, create_world_text_pipeline, create_ribbon_pipeline, create_decal_pipeline, create_water_pipeline
    public :: create_stencil_pipeline, stencil_format_supported
    public :: clip_twin, field_twin, release_clip_twins
    ! Wie oft field_twin keine Fassung fand und der Auftrag entfiel.
    integer, public, save :: field_twin_missing = 0

    ! Planare Spiegelung: Die Angaben jeder Szenenpipeline aus create_pipeline, damit
    ! clip_twin für den Spiegeldurchgang dieselbe Pipeline mit den Eckpunkt-Shadern *_clip (mesh.vert mit -DCLIP,
    ! gl_ClipDistance) anlegen kann. Ein nicht zugeteiltes Feld ist beim Weiterreichen ein fehlendes Argument.
    type :: pipeline_recipe
        type(c_ptr) :: device = c_null_ptr, pipeline = c_null_ptr, twin(3) = c_null_ptr, field = c_null_ptr
        logical :: twin_tried(3) = .false., field_tried = .false., probe_field = .false.
        integer(c_int) :: color_format = 0, surface_format = 0, depth_format = 0
        logical :: blended = .false., skinned = .false., stage_msaa = .false.
        logical, allocatable :: additive, atmosphere, multiply, tangents, specular_maps, emissive_map, &
                                interpolated_handedness, map_uvs, uv_programs, uv_special_vertex_wide, parallax, &
                                weighted_skin_normals, coverage, stencil_gate, blended_samples, scene_depth
        integer, allocatable :: uv_level, samples, destination_blend, uv_special_family
        integer(c_int32_t), allocatable :: uv_special(:), uv_special_vertex(:)
    end type pipeline_recipe
    type(pipeline_recipe), allocatable :: recipes(:)
    integer :: recipe_count = 0
    ! Pipelines ohne Rezept, die field_twin schon einmal gemeldet hat (die Meldung darf nicht je Bild kommen).
    type(c_ptr), save :: field_reported(8)
    integer, save :: field_reported_count = 0

    ! Bytes je Eintrag im Instanz-Buffer: die Nummer einer Matrix.
    integer, parameter, public :: INSTANCE_BYTES = 4
    ! Zielmischung Screen (draw_batch%destination_blend): S + D·(1 − S); der Renderer setzt dafür im
    ! Uniform-Block Material lightmap.y = 2, mesh.frag begrenzt S auf 0..1 ohne Speicherfaktor der Nacht, und die
    ! Mischkonstante bringt den Faktor (Quelle CONSTANT_COLOR).
    integer, parameter, public :: DESTINATION_SCREEN = 4
    ! Kantenlänge der Schattenkarte in Pixeln.
    ! Schatten der Sonne in Stufen: jede Stufe ein Quadrat von SHADOW_MAP_SIZE Texeln, alle zusammen in einer Karte
    ! (zwei nebeneinander, zwei untereinander). Die erste Stufe ist die kleinste und schärfste um die Kamera.
    integer, parameter, public :: SHADOW_MAP_SIZE = 2048
    integer, parameter, public :: SHADOW_CASCADES = 4
    ! Dazu Schatten für einige Strahler: je ein Feld von SPOT_MAP_SIZE Texeln in einer Zeile unter den Stufen der
    ! Sonne. Zusammen sind das SHADOW_VIEWS Ansichten, die der Schattendurchgang zeichnet.
    integer, parameter, public :: SPOT_SHADOWS = 4
    integer, parameter, public :: SPOT_MAP_SIZE = 1024
    integer, parameter, public :: SHADOW_VIEWS = SHADOW_CASCADES + SPOT_SHADOWS
    integer, parameter, public :: SHADOW_ATLAS_WIDTH = 2 * SHADOW_MAP_SIZE
    integer, parameter, public :: SHADOW_ATLAS_HEIGHT = 2 * SHADOW_MAP_SIZE + SPOT_MAP_SIZE

contains

    ! Bevorzugt 32 Bit Gleitkomma, sonst 24 Bit, sonst 16 Bit. with_stencil: ein Format mit Schablone; die
    ! erste Wahl D32_FLOAT_S8_UINT hält die Tiefe genau wie D32_FLOAT, sonst D24_UNORM_S8_UINT; 0,
    ! wenn das Gerät keines anbietet.
    function supported_depth_format(device, with_stencil) result(format)
        type(c_ptr), intent(in) :: device
        logical, intent(in), optional :: with_stencil
        integer(c_int) :: format

        integer(c_int), parameter :: CANDIDATES(3) = [SDL_GPU_TEXTUREFORMAT_D32_FLOAT, SDL_GPU_TEXTUREFORMAT_D24_UNORM, &
                                                      SDL_GPU_TEXTUREFORMAT_D16_UNORM]
        integer(c_int), parameter :: STENCIL_CANDIDATES(2) = [SDL_GPU_TEXTUREFORMAT_D32_FLOAT_S8_UINT, &
                                                              SDL_GPU_TEXTUREFORMAT_D24_UNORM_S8_UINT]
        logical :: stencil
        integer :: i

        stencil = .false.
        if (present(with_stencil)) stencil = with_stencil
        format = 0
        if (stencil) then
            do i = 1, size(STENCIL_CANDIDATES)
                format = STENCIL_CANDIDATES(i)
                if (sdl_gpu_texture_supports_format(device, format, SDL_GPU_TEXTURETYPE_2D, &
                                                    SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET)) return
            end do
            format = 0
            return
        end if
        do i = 1, size(CANDIDATES)
            format = CANDIDATES(i)
            if (sdl_gpu_texture_supports_format(device, format, SDL_GPU_TEXTURETYPE_2D, &
                                                SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET)) return
        end do
    end function supported_depth_format

    ! Ob das Gerät das Tiefenformat mit seiner Schablone als Ziel und als Textur (die Verdeckung liest die Tiefe)
    ! gebrauchen kann.
    function stencil_format_supported(device, format) result(supported)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: format
        logical :: supported

        supported = c_associated(device) .and. format /= 0 .and. &
                    sdl_gpu_texture_supports_format(device, format, SDL_GPU_TEXTURETYPE_2D, &
                                                    ior(SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET, &
                                                        SDL_GPU_TEXTUREUSAGE_SAMPLER))
    end function stencil_format_supported

    ! blended: mit Alpha-Blending und ohne Schreiben in den Tiefenpuffer, für durchsichtige Aufträge.
    ! skinned: für Modelle mit Haut über Knochen; ein dritter Buffer liefert pro Vertex Gelenke und Gewichte.
    ! additive (nur mit blended): Das Ergebnis mal seiner Deckkraft kommt zum Bild dazu, statt es zu überdecken.
    function create_pipeline(device, color_format, surface_format, depth_format, blended, skinned, additive, atmosphere, &
                             multiply, tangents, specular_maps, emissive_map, interpolated_handedness, &
                             map_uvs, uv_programs, uv_special, uv_special_family, uv_special_vertex, &
                             uv_special_vertex_wide, parallax, weighted_skin_normals, uv_level, samples, coverage, destination_blend, stencil_gate, &
                             blended_samples, scene_depth, clip, probe_field, retro, affine, stage_msaa) result(pipeline)
        type(c_ptr), intent(in) :: device
        ! surface_format: Format des zweiten Farbziels, in das mesh.frag Normale und Glätte schreibt.
        integer(c_int), intent(in) :: color_format, surface_format, depth_format
        logical, intent(in) :: blended, skinned
        ! Ausdrücklich gewählte Verrechnung mit der vorhandenen HDR-Zielfarbe.
        integer, intent(in), optional :: destination_blend
        ! Der Auftrag gilt nur, wo der Schablonenzähler null ist (Vergleich GLEICH 0, Schablone nicht schreiben);
        ! Oberfläche und Tiefe als Bits bleiben unberührt, damit ein Lichtbeitrag die Flächendaten nicht überschreibt.
        logical, intent(in), optional :: stencil_gate
        ! Nur mit stencil_gate: auch mit mehreren Abtastungen mischen (der Beitrag wird im Durchgang der Szene
        ! gezeichnet, nicht nach dem Auflösen wie Durchsichtiges sonst).
        logical, intent(in), optional :: blended_samples
        ! Der Teil hat die Szenentiefe (Materialregel :scene-depth): eigene Fragmentvariante mit dem Tiefensampler
        ! (*_scenedepth, nur für durchscheinend gezeichnete Teile; ein Sampler mehr).
        logical, intent(in), optional :: scene_depth
        ! clip (nur clip_twin): Eckpunkt-Shader *_clip, die unter der Spiegelebene abschneiden; ohne Angabe merkt
        ! sich create_pipeline die Angaben für clip_twin.
        logical, intent(in), optional :: clip, retro, affine
        logical :: clipping, pixel_grid
        logical, intent(in), optional :: additive, multiply
        logical, intent(in), optional :: atmosphere
        logical :: air, tangent_variant, specular_variant, emission_variant, uv_variant
        character(len=:), allocatable :: vertex_path, fragment_path
        integer :: sampler_count, texture_count
        logical, intent(in), optional :: tangents, specular_maps, emissive_map
        ! Nur zusammen mit tangents: eigene Fragmentvariante für das interpolierte w.
        logical, intent(in), optional :: interpolated_handedness
        logical :: interpolated_variant
        ! map_uvs: eigene Texturkoordinaten je Materialkarte aus den Extras des Netzes (*_uvs-Shader).
        logical, intent(in), optional :: map_uvs
        ! uv_programs: UV-Programme je Karte (*_uvprog-Shader, schließen map_uvs ein): ein Speicher-Buffer und ein
        ! Uniform-Block mehr im Fragment, ebenso im Eckpunkt (Eckpunktprogramme), dazu der Abhängigkeitsplatz.
        logical, intent(in), optional :: uv_programs
        ! uv_special (nur mit uv_programs): Werte der Spezialisierungskonstanten (uv_specialization): die
        ! *_uvspec-Fragmentshader rechnen die Programme des Teils als gerade Folge statt im Interpreter; Bindungen wie
        ! *_uvprog. uv_special_family (Pflicht mit uv_special, UV_FAMILY_* aus specialize_uv_programs) wählt die
        ! Familie: spec (263 Werte), lit mit Lichtstrom (362), proc mit 128 Schritten (519) oder short mit
        ! 48 Plätzen (199). Eine fehlende oder unbekannte Familie liefert c_null_ptr, auch bei Zwillingen.
        integer(c_int32_t), intent(in), optional :: uv_special(0:)
        integer, intent(in), optional :: uv_special_family
        ! uv_special_vertex (nur zusammen mit uv_special): Werte für den Strom der Eckpunktprogramme im
        ! *_uvspec-Eckpunktshader.
        integer(c_int32_t), intent(in), optional :: uv_special_vertex(0:)
        ! uv_special_vertex_wide (nur mit uv_special_vertex): der Teil braucht den breiten Eckpunktstrom
        ! (*_uvspecwide-Shader, 96 Schritte); dann trägt uv_special_vertex 384 Werte statt der 128 des schmalen Stroms.
        logical, intent(in), optional :: uv_special_vertex_wide
        logical :: program_variant, lit_variant, vertex_wide, depth_variant
        integer :: family
        ! parallax: Parallax (*_parallax-Shader): ein Sampler mehr (Abhängigkeitsplatz) und der längere
        ! Material-Block; nicht mit map_uvs oder uv_programs.
        logical, intent(in), optional :: parallax
        logical, intent(in), optional :: weighted_skin_normals
        ! uv_level (nur mit uv_programs): Stufe des Interpreters der *_uvprog-Shader, SpecId 0 (uv_program.glsl);
        ! 0 (Vorgabe, ungepatcht) kennt nur die Grundschritte, 1 dazu weitere Schritte und das Farbprogramm, 2 dazu die
        ! Rampe (Teil-Wort 9 Bit 27, nur Rückfall, wenn keine spezialisierte Pipeline entsteht).
        integer, intent(in), optional :: uv_level
        ! samples (2, 4; Mehrfachabtastung, multisampling.f90): Fassung für den Durchgang mit mehreren Abtastungen,
        ! nur deckend. Sie nimmt die *_msaa-Fragmentshader (mesh.frag mit MSAA_TARGETS) und hat statt des zweiten Ziels
        ! in Gleitkomma die beiden Ganzzahlziele (Oberfläche und Tiefe als Bits); Bindungen wie ohne. Ohne Angabe oder
        ! mit 1 die gewöhnliche Fassung.
        integer, intent(in), optional :: samples
        ! coverage (nur mit samples > 1; Alpha-to-Coverage): Das Alpha des ersten Ziels bestimmt die gedeckten
        ! Abtastungen; mesh.frag schreibt es dafür (lighting.fog_range.w). Ohne Angabe aus.
        logical, intent(in), optional :: coverage
        ! probe_field (nur field_twin): die Fassung *_field von mesh.frag, die die Messpunkte einzeln nach dem
        ! Tiefenfeld gewichtet. Eckpunkte, Bindungen und Ziele wie ohne.
        logical, intent(in), optional :: probe_field
        logical, intent(in), optional :: stage_msaa
        logical :: field_variant
        integer :: sample_total
        integer(c_int32_t) :: level(0:0)
        logical :: parallax_variant, gate, mix_samples
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_vertex_buffer_description), target :: buffer_descriptions(3)
        type(sdl_gpu_vertex_attribute), target :: attributes(6)
        type(sdl_gpu_color_target_description), target :: color_targets(3)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        air = .false.
        if (present(atmosphere)) air = atmosphere
        pipeline = c_null_ptr
        gate = .false.
        if (present(stencil_gate)) gate = stencil_gate
        mix_samples = .false.
        if (present(blended_samples)) mix_samples = blended_samples .and. gate
        sample_total = 1
        if (present(samples)) sample_total = max(samples, 1)
        ! Durchsichtiges zeichnet mit Mehrfachabtastung nach dem Auflösen mit einer Abtastung; ein
        ! maskierter Beitrag dagegen im Durchgang der Szene, damit er dieselbe Schablone je Abtastung sieht.
        if (sample_total > 1 .and. blended .and. .not. mix_samples) return
        tangent_variant = .false.
        specular_variant = .false.
        if (present(tangents)) tangent_variant = tangents
        interpolated_variant = .false.
        if (present(interpolated_handedness)) interpolated_variant = interpolated_handedness .and. tangent_variant
        if (present(specular_maps)) specular_variant = specular_maps
        emission_variant = .false.
        if (present(emissive_map)) emission_variant = emissive_map
        uv_variant = .false.
        if (present(map_uvs)) uv_variant = map_uvs
        program_variant = .false.
        if (present(uv_programs)) program_variant = uv_programs
        if (program_variant) uv_variant = .false.
        depth_variant = .false.
        if (present(scene_depth)) depth_variant = scene_depth
        if (depth_variant .and. (.not. program_variant .or. .not. blended)) return
        family = 0
        if (present(uv_special)) then
            if (.not. present(uv_special_family)) return
            family = uv_special_family
            if (family /= UV_FAMILY_SPEC .and. family /= UV_FAMILY_LIT .and. family /= UV_FAMILY_PROC .and. &
                family /= UV_FAMILY_SHORT) return
            if (size(uv_special) < uv_special_length(family)) return
        end if
        parallax_variant = .false.
        if (present(parallax)) parallax_variant = parallax
        if (parallax_variant .and. (uv_variant .or. program_variant)) return
        vertex_path = "build/shaders/mesh"
        if (tangent_variant) vertex_path = vertex_path // "_tangent"
        if (uv_variant) vertex_path = vertex_path // "_uvs"
        vertex_wide = .false.
        if (present(uv_special_vertex_wide)) vertex_wide = uv_special_vertex_wide
        if (program_variant) then
            if (present(uv_special) .and. present(uv_special_vertex)) then
                vertex_path = vertex_path // "_uvspec"
                if (vertex_wide) vertex_path = vertex_path // "wide"
            else
                vertex_path = vertex_path // "_uvprog"
            end if
        end if
        if (skinned) vertex_path = vertex_path // "_skinned"
        if (present(weighted_skin_normals)) then
            if (weighted_skin_normals .and. skinned) vertex_path = vertex_path // "_weighted"
        end if
        clipping = .false.
        if (present(clip)) clipping = clip
        if (clipping) vertex_path = vertex_path // "_clip"
        pixel_grid = .false.
        if (present(retro)) pixel_grid = retro
        if (pixel_grid) vertex_path = vertex_path // "_retro"
        if (present(affine)) then
            if (affine) vertex_path = vertex_path // "_affine"
        end if
        vertex_path = vertex_path // ".vert.spv"
        fragment_path = "build/shaders/"
        if (air) fragment_path = fragment_path // "atmosphere_"
        fragment_path = fragment_path // "mesh"
        if (tangent_variant) fragment_path = fragment_path // "_tangent"
        if (uv_variant) fragment_path = fragment_path // "_uvs"
        if (parallax_variant) fragment_path = fragment_path // "_parallax"
        lit_variant = family == UV_FAMILY_LIT
        if (program_variant) then
            if (lit_variant) then
                fragment_path = fragment_path // "_uvlit"
            else if (present(uv_special)) then
                fragment_path = fragment_path // "_uvspec"
                ! Der Packer hat die kurze Belegung oder den vollständigen 128er-Strom gewählt.
                if (family == UV_FAMILY_PROC) fragment_path = fragment_path // "proc"
                if (family == UV_FAMILY_SHORT) fragment_path = fragment_path // "short"
            else
                fragment_path = fragment_path // "_uvprog"
            end if
        end if
        if (depth_variant) fragment_path = fragment_path // "_scenedepth"
        field_variant = .false.
        if (present(probe_field)) field_variant = probe_field
        if (sample_total > 1) fragment_path = fragment_path // "_msaa"
        fragment_path = fragment_path // ".frag.spv"
        ! Jede Fassung von mesh.frag liest die Schichten der Decals vor dem Licht als eine Textur nur zum Lesen (hinter
        ! den Samplern, num_storage_textures=texture_count); ohne solche Decals ist eine leere gebunden.
        ! Abhängigkeitsplatz (DEPENDENT_MAP in mesh.frag): Parallax und alle UV-Programm-Varianten; dahinter in den
        ! UV-Programm-Varianten die Programmkarten 1 und 2 und der Würfel (mit Luftbild, Glanz- und Emissionskarte 16,
        ! die Grenze von SDL je Stufe).
        ! Die Szenentiefe nimmt den Platz des Würfels (ein Teil mit :scene-depth liest keinen), die Zahl der Sampler
        ! bleibt dieselbe und damit bei höchstens 16 je Stufe.
        sampler_count = 10 + merge(2, 0, air) + merge(1, 0, parallax_variant .or. program_variant) &
                        + merge(3, 0, program_variant)
        ! Die Texturen nur zum Lesen hinter den Samplern: die Schichten der Decals und immer der Atlas des Tiefenfelds
        ! (ohne Sampler; ohne Sichtbarkeit eine 1×1×1-Ersatztextur, gesteuert über lighting.probe_counts.w).
        texture_count = 2
        level = 0
        if (present(uv_level)) level = int(uv_level, c_int32_t)
        if (program_variant .and. present(uv_special) .and. present(uv_special_vertex)) then
            ! Der schmale Strom hat 128 Spezialisierungskonstanten, der breite 384.
            if (vertex_wide) then
                vertex_shader = load_shader(device, vertex_path, SDL_GPU_SHADERSTAGE_VERTEX, 3, 0, &
                                            num_storage_buffers=3, specialization=uv_special_vertex)
            else
                vertex_shader = load_shader(device, vertex_path, SDL_GPU_SHADERSTAGE_VERTEX, 3, 0, &
                                            num_storage_buffers=3, &
                                            specialization=uv_special_vertex(0:UV_VERTEX_SPECIAL_CONSTANTS - 1))
            end if
        else if (program_variant .and. level(0) /= 0) then
            vertex_shader = load_shader(device, vertex_path, SDL_GPU_SHADERSTAGE_VERTEX, 3, 0, num_storage_buffers=3, &
                                        specialization=level)
        else
            vertex_shader = load_shader(device, vertex_path, SDL_GPU_SHADERSTAGE_VERTEX, merge(3, 2, program_variant), &
                                        0, num_storage_buffers=merge(3, 2, program_variant))
        end if
        if (program_variant .and. present(uv_special)) then
            fragment_shader = load_shader(device, fragment_path, SDL_GPU_SHADERSTAGE_FRAGMENT, merge(3, 2, air) + 1, &
                                          sampler_count, num_storage_buffers=merge(2, 1, air) + 1, &
                                          specialization=uv_special(0:uv_special_length(family) - 1), strict=.true., &
                                          num_storage_textures=texture_count, affine_uv=affine)
        else if (program_variant .and. level(0) /= 0) then
            fragment_shader = load_shader(device, fragment_path, SDL_GPU_SHADERSTAGE_FRAGMENT, merge(3, 2, air) + 1, &
                                          sampler_count, num_storage_buffers=merge(2, 1, air) + 1, specialization=level, &
                                          num_storage_textures=texture_count, affine_uv=affine)
        else
            fragment_shader = load_shader(device, fragment_path, SDL_GPU_SHADERSTAGE_FRAGMENT, &
                merge(3, 2, air)+merge(1,0,program_variant), sampler_count, &
                                          num_storage_buffers=merge(2, 1, air)+merge(1,0,program_variant), &
                                          num_storage_textures=texture_count, affine_uv=affine)
        end if

        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            buffer_descriptions(1)%slot = 0
            buffer_descriptions(1)%pitch = int(FLOATS_PER_VERTEX * FLOAT_BYTES, uint32)
            buffer_descriptions(1)%input_rate = SDL_GPU_VERTEXINPUTRATE_VERTEX

            ! Position, Normale, Texturkoordinate; siehe meshes.
            attributes(1)%location = 0
            attributes(1)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
            attributes(1)%offset = 0
            attributes(2)%location = 1
            attributes(2)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
            attributes(2)%offset = int(3 * FLOAT_BYTES, uint32)
            attributes(3)%location = 2
            attributes(3)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2
            attributes(3)%offset = int(6 * FLOAT_BYTES, uint32)

            ! Zweiter Buffer: pro Exemplar die Nummer der Entity, deren Modellmatrix der Shader nachschlägt.
            buffer_descriptions(2)%slot = 1
            buffer_descriptions(2)%pitch = int(INSTANCE_BYTES, uint32)
            buffer_descriptions(2)%input_rate = SDL_GPU_VERTEXINPUTRATE_INSTANCE
            attributes(4)%location = 3
            attributes(4)%buffer_slot = 1
            attributes(4)%format = SDL_GPU_VERTEXELEMENTFORMAT_UINT
            attributes(4)%offset = 0
            call describe_skin_buffer(buffer_descriptions(3), attributes(5:6))

            color_targets(1)%format = color_format
            color_targets(2)%format = surface_format
            ! Durchsichtiges lässt stehen, was die Fläche dahinter über sich hinterlegt hat.
            if (blended) then
                color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
                color_targets(2)%blend_state%color_write_mask = 0
            end if
            if (blended) then
                color_targets(1)%blend_state%enable_blend = .true._c_bool
                color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
                color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
                color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            end if
            if (blended .and. present(additive)) then
                if (additive) then
                    ! Was schon im Bild steht, bleibt ganz; auch seine Deckkraft.
                    color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                end if
            end if

            if (present(multiply)) then
                if (multiply) then
                    color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_DST_COLOR
                    color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                end if
            end if

            if (blended .and. present(destination_blend)) then
                if (destination_blend > 0) then
                    ! Nur RGB schreiben: Zielalpha bleibt auch bei ungewöhnlichem Quellalpha unverändert.
                    color_targets(1)%blend_state%enable_color_write_mask = .true._c_bool
                    color_targets(1)%blend_state%color_write_mask = ior(SDL_GPU_COLORCOMPONENT_R, &
                        ior(SDL_GPU_COLORCOMPONENT_G, SDL_GPU_COLORCOMPONENT_B))
                    select case (destination_blend)
                    case (1) ! S.rgb * D.rgb
                        color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_DST_COLOR
                        color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    case (2) ! S.rgb * D.rgb + D.rgb * S.rgb
                        color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_DST_COLOR
                        color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_COLOR
                    case (3) ! S.rgb * S.a + D.rgb * S.rgb
                        color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
                        color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_COLOR
                    case (DESTINATION_SCREEN) ! S.rgb + D.rgb * (1 - S.rgb); S begrenzt mesh.frag auf 0..1
                        ! Die Konstante ist der Speicherfaktor der Nacht (sonst 1, renderer.f90): S kommt ohne ihn,
                        ! D mit ihm, und das Ergebnis trägt ihn wieder.
                        color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_CONSTANT_COLOR
                        color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_COLOR
                    end select
                end if
            end if

            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%vertex_input_state%vertex_buffer_descriptions = c_loc(buffer_descriptions)
            info%vertex_input_state%num_vertex_buffers = merge(3_uint32, 2_uint32, skinned)
            info%vertex_input_state%vertex_attributes = c_loc(attributes)
            info%vertex_input_state%num_vertex_attributes = merge(6_uint32, 4_uint32, skinned)
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_BACK
            info%rasterizer_state%front_face = SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            ! Durchsichtiges verdeckt nichts: Es prüft die Tiefe, schreibt sie aber nicht.
            info%depth_stencil_state%enable_depth_write = logical(.not. blended, c_bool)
            ! Vergleich GLEICH null, nur lesen. Den Referenzwert setzt der Zeichner je Durchgang
            ! (SDL_SetGPUStencilReference).
            if (gate) then
                info%depth_stencil_state%enable_stencil_test = .true._c_bool
                info%depth_stencil_state%front_stencil_state%compare_op = SDL_GPU_COMPAREOP_EQUAL
                info%depth_stencil_state%front_stencil_state%fail_op = SDL_GPU_STENCILOP_KEEP
                info%depth_stencil_state%front_stencil_state%pass_op = SDL_GPU_STENCILOP_KEEP
                info%depth_stencil_state%front_stencil_state%depth_fail_op = SDL_GPU_STENCILOP_KEEP
                info%depth_stencil_state%back_stencil_state = info%depth_stencil_state%front_stencil_state
                ! Alle acht Bits vergleichen; -1 ist im vorzeichenbehafteten Ersatz von uint8 dasselbe wie 0xFF.
                info%depth_stencil_state%compare_mask = -1
                info%depth_stencil_state%write_mask = 0
                ! Ein Beitrag schreibt keine Flächendaten (Normale, Glätte, Tiefe als Bits).
                color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
                color_targets(2)%blend_state%color_write_mask = 0
            end if
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 2
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            if (sample_total > 1) then
                color_targets(2)%format = SURFACE_BITS_FORMAT
                color_targets(3)%format = DEPTH_BITS_FORMAT
                info%target_info%num_color_targets = 3
                info%multisample_state%sample_count = sample_count_code(sample_total)
                if (present(coverage)) info%multisample_state%enable_alpha_to_coverage = logical(coverage, c_bool)
                if (gate) then
                    color_targets(3)%blend_state%enable_color_write_mask = .true._c_bool
                    color_targets(3)%blend_state%color_write_mask = 0
                end if
            end if

            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline: ", sdl_get_error()
        end if

        ! Die Pipeline hält eigene Referenzen; die Shader-Objekte werden nicht mehr gebraucht.
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
        if (c_associated(pipeline) .and. .not. (clipping .or. pixel_grid)) call remember
    contains
        ! Legt die Angaben unter der Adresse der neuen Pipeline ab. Trägt eine freigegebene Pipeline dieselbe Adresse,
        ! gilt ihr Eintrag nicht mehr: Er wird überschrieben und sein Zwilling freigegeben.
        subroutine remember
            type(pipeline_recipe) :: recipe
            type(pipeline_recipe), allocatable :: grown(:)
            integer :: slot, variant

            recipe%device = device
            recipe%pipeline = pipeline
            recipe%color_format = color_format
            recipe%surface_format = surface_format
            recipe%depth_format = depth_format
            recipe%blended = blended
            recipe%skinned = skinned
            if (present(additive)) recipe%additive = additive
            if (present(atmosphere)) recipe%atmosphere = atmosphere
            if (present(multiply)) recipe%multiply = multiply
            if (present(tangents)) recipe%tangents = tangents
            if (present(specular_maps)) recipe%specular_maps = specular_maps
            if (present(emissive_map)) recipe%emissive_map = emissive_map
            if (present(interpolated_handedness)) recipe%interpolated_handedness = interpolated_handedness
            if (present(map_uvs)) recipe%map_uvs = map_uvs
            if (present(uv_programs)) recipe%uv_programs = uv_programs
            if (present(uv_special)) recipe%uv_special = uv_special
            if (present(uv_special_family)) recipe%uv_special_family = uv_special_family
            if (present(uv_special_vertex)) recipe%uv_special_vertex = uv_special_vertex
            if (present(uv_special_vertex_wide)) recipe%uv_special_vertex_wide = uv_special_vertex_wide
            if (present(parallax)) recipe%parallax = parallax
            if (present(weighted_skin_normals)) recipe%weighted_skin_normals = weighted_skin_normals
            if (present(uv_level)) recipe%uv_level = uv_level
            if (present(samples)) recipe%samples = samples
            if (present(coverage)) recipe%coverage = coverage
            if (present(destination_blend)) recipe%destination_blend = destination_blend
            if (present(stencil_gate)) recipe%stencil_gate = stencil_gate
            if (present(blended_samples)) recipe%blended_samples = blended_samples
            if (present(scene_depth)) recipe%scene_depth = scene_depth
            if (present(stage_msaa)) recipe%stage_msaa = stage_msaa
            recipe%probe_field = field_variant
            slot = recipe_slot(device, pipeline)
            if (slot > 0) then
                do variant = 1, size(recipes(slot)%twin)
                    if (c_associated(recipes(slot)%twin(variant))) &
                        call sdl_release_gpu_graphics_pipeline(device, recipes(slot)%twin(variant))
                end do
                if (c_associated(recipes(slot)%field)) call sdl_release_gpu_graphics_pipeline(device, recipes(slot)%field)
            else
                if (.not. allocated(recipes)) allocate(recipes(64))
                if (recipe_count == size(recipes)) then
                    allocate(grown(2 * size(recipes)))
                    grown(1:recipe_count) = recipes(1:recipe_count)
                    call move_alloc(grown, recipes)
                end if
                recipe_count = recipe_count + 1
                slot = recipe_count
            end if
            recipes(slot) = recipe
        end subroutine remember
    end function create_pipeline

    ! Platz des Eintrags zu einer Pipeline oder 0.
    function recipe_slot(device, pipeline) result(slot)
        type(c_ptr), intent(in) :: device, pipeline
        integer :: slot

        do slot = 1, recipe_count
            if (c_associated(recipes(slot)%pipeline, pipeline)) then
                if (c_associated(recipes(slot)%device, device)) return
            end if
        end do
        slot = 0
    end function recipe_slot

    ! Planare Spiegelung: dieselbe Pipeline mit den Eckpunkt-Shadern *_clip (gl_ClipDistance aus dem Feld clip_plane
    ! des Blocks Draw), angelegt beim ersten Gebrauch. Gibt die Pipeline selbst zurück, wenn sie nicht aus
    ! create_pipeline stammt oder der Zwilling nicht entstand (dann ohne Schnitt).
    ! Die Hauptansicht mit Pixelraster verwendet stattdessen den Zwilling *_retro mit derselben Materialbelegung.
    function clip_twin(device, pipeline, pixel_grid, affine) result(twin)
        type(c_ptr), intent(in) :: device, pipeline
        logical, optional, intent(in) :: pixel_grid, affine
        logical :: retro
        type(c_ptr) :: twin

        integer :: slot, variant

        retro = .false.
        if (present(pixel_grid)) retro = pixel_grid
        variant = merge(2, 1, retro)
        if (present(affine)) then
            if (affine .and. retro) variant = 3
        end if
        twin = pipeline
        slot = recipe_slot(device, pipeline)
        if (slot == 0) return
        associate (r => recipes(slot))
            if (.not. r%twin_tried(variant)) then
                r%twin_tried(variant) = .true.
                r%twin(variant) = create_pipeline(device, r%color_format, r%surface_format, r%depth_format, r%blended, &
                    r%skinned, additive=r%additive, atmosphere=r%atmosphere, multiply=r%multiply, tangents=r%tangents, &
                    specular_maps=r%specular_maps, emissive_map=r%emissive_map, &
                    interpolated_handedness=r%interpolated_handedness, map_uvs=r%map_uvs, uv_programs=r%uv_programs, &
                    uv_special=r%uv_special, uv_special_family=r%uv_special_family, &
                    uv_special_vertex=r%uv_special_vertex, &
                    uv_special_vertex_wide=r%uv_special_vertex_wide, parallax=r%parallax, &
                    weighted_skin_normals=r%weighted_skin_normals, uv_level=r%uv_level, samples=r%samples, &
                    coverage=r%coverage, destination_blend=r%destination_blend, stencil_gate=r%stencil_gate, &
                    blended_samples=r%blended_samples, scene_depth=r%scene_depth, probe_field=r%probe_field, &
                    clip=.not. retro, retro=retro, affine=variant == 3, stage_msaa=r%stage_msaa)
            end if
            if (c_associated(r%twin(variant))) twin = r%twin(variant)
            if (retro .and. .not. c_associated(r%twin(variant))) error stop "Rasterpipeline fehlt"
        end associate
    end function clip_twin

    ! Tiefenfeld im Bild: Jede Fassung von mesh.frag schaltet das Tiefenfeld über lighting.probe_counts.w selbst um,
    ! daher ist kein eigener Pipeline-Zwilling mehr nötig.
    function field_twin(device, pipeline) result(twin)
        type(c_ptr), intent(in) :: device, pipeline
        type(c_ptr) :: twin

        if (.not. c_associated(device)) then
            twin = c_null_ptr
            return
        end if
        twin = pipeline
    end function field_twin

    ! Ob diese Pipeline schon einmal als „ohne Fassung für das Tiefenfeld“ gemeldet wurde. Es sind nur Pipelines, die
    ! nicht aus create_pipeline stammen (die merken sich ihre Angaben); mehr als ein paar gibt es nicht.
    function field_refusal_reported(pipeline) result(reported)
        type(c_ptr), intent(in) :: pipeline
        logical :: reported

        integer :: k

        reported = .false.
        do k = 1, field_reported_count
            if (c_associated(field_reported(k), pipeline)) reported = .true.
        end do
        if (reported .or. field_reported_count >= size(field_reported)) return
        field_reported_count = field_reported_count + 1
        field_reported(field_reported_count) = pipeline
    end function field_refusal_reported

    ! Gibt alle Zwillinge des Geräts frei und vergisst seine Einträge (beim Abbau des Renderers).
    subroutine release_clip_twins(device)
        type(c_ptr), intent(in) :: device

        integer :: k, kept, variant

        kept = 0
        do k = 1, recipe_count
            if (c_associated(recipes(k)%device, device)) then
                do variant = 1, size(recipes(k)%twin)
                    if (c_associated(recipes(k)%twin(variant))) &
                        call sdl_release_gpu_graphics_pipeline(device, recipes(k)%twin(variant))
                end do
                if (c_associated(recipes(k)%field)) call sdl_release_gpu_graphics_pipeline(device, recipes(k)%field)
            else
                kept = kept + 1
                if (kept /= k) recipes(kept) = recipes(k)
            end if
        end do
        recipe_count = kept
        if (kept == 0 .and. allocated(recipes)) deallocate(recipes)
    end subroutine release_clip_twins

    ! Dritter Vertex-Buffer der Pipelines für Haut über Knochen: pro Vertex vier Gelenknummern und vier Gewichte.
    subroutine describe_skin_buffer(description, attributes)
        type(sdl_gpu_vertex_buffer_description), intent(inout) :: description
        type(sdl_gpu_vertex_attribute), intent(inout) :: attributes(2)

        description%slot = 2
        description%pitch = int(8 * FLOAT_BYTES, uint32)
        description%input_rate = SDL_GPU_VERTEXINPUTRATE_VERTEX
        attributes(1)%location = 4
        attributes(1)%buffer_slot = 2
        attributes(1)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4
        attributes(1)%offset = 0
        attributes(2)%location = 5
        attributes(2)%buffer_slot = 2
        attributes(2)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4
        attributes(2)%offset = int(4 * FLOAT_BYTES, uint32)
    end subroutine describe_skin_buffer

    ! Pipeline, die ein Dreieck über das ganze Bild zeichnet, ohne Vertex-Buffer und ohne die Tiefe zu prüfen: für
    ! den Himmel im Hintergrund und für die Nachbearbeitung. fragment_path nennt den Fragment-Shader, samplers die
    ! Zahl seiner Texturen. with_depth false: für Durchgänge ganz ohne Tiefentextur (Vorgabe: mit). additive: Das
    ! Ergebnis wird auf das Ziel addiert, statt es zu ersetzen. mixing: Es wird mit seinem Alphawert als Anteil in das
    ! Ziel gemischt.
    function create_screen_pipeline(device, fragment_path, color_format, depth_format, samplers, with_depth, additive, &
                                    mixing, veiling, uniform_buffers, storage_buffers, untouched_format, depth_only, &
                                    samples, storage_textures, writes_depth, second_format, vertex_path, &
                                    vertex_samplers, vertex_uniform_buffers) result(pipeline)
        type(c_ptr), intent(in) :: device
        character(len=*), intent(in) :: fragment_path
        integer(c_int), intent(in) :: color_format, depth_format
        integer, intent(in) :: samplers
        logical, intent(in), optional :: with_depth, additive, mixing, veiling
        ! Ohne Angabe liest der Fragment-Shader einen Uniform-Block und keinen Speicher-Buffer.
        integer, intent(in), optional :: uniform_buffers, storage_buffers
        ! Der Durchgang hat ein zweites Farbziel dieses Formats, in das dieser Shader nichts schreibt (der Himmel im
        ! Durchgang der Szene).
        integer(c_int), intent(in), optional :: untouched_format
        ! Der Durchgang hat kein Farbziel, nur die Tiefe, und der Shader schreibt sie selbst (gl_FragDepth) an jedem
        ! Bildpunkt: so kommt die Tiefe der Szene in eine Tiefe anderer Größe (shaders/depth_fill.frag).
        logical, intent(in), optional :: depth_only
        ! samples (2, 4; nur zusammen mit untouched_format): der Himmel im Durchgang mit mehreren Abtastungen. Statt
        ! des zweiten Ziels liegen dort die beiden Ganzzahlziele (multisampling.f90), beide ohne Schreiben.
        integer, intent(in), optional :: samples
        ! Zahl der Texturen, die der Shader als Speicherbild liest (ohne Angabe 0).
        integer, intent(in), optional :: storage_textures
        ! Ein Farbziel und die Tiefe, die der Shader an jedem Bildpunkt selbst schreibt (gl_FragDepth, ohne Vergleich):
        ! der Abschluss der Abtastungen (msaa_settle.frag) bringt Oberfläche und Tiefe in ihre gewöhnlichen Ziele.
        logical, intent(in), optional :: writes_depth
        ! Ein zweites Farbziel dieses Formats, in das der Shader schreibt (Abschluss mit entpackter Farbe).
        integer(c_int), intent(in), optional :: second_format
        ! Eigener Eckpunkt-Shader statt des bildfüllenden Dreiecks (sky.vert), mit so vielen Samplern und Uniform-Blöcken
        ! (ohne Angabe keine): die Rechtecke der gezielten Flares (flare.vert).
        character(len=*), intent(in), optional :: vertex_path
        integer, intent(in), optional :: vertex_samplers, vertex_uniform_buffers
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        integer :: blocks, buffers, textures, sample_total
        type(sdl_gpu_color_target_description), target :: color_targets(3)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        if (present(vertex_path)) then
            blocks = 0
            if (present(vertex_uniform_buffers)) blocks = vertex_uniform_buffers
            textures = 0
            if (present(vertex_samplers)) textures = vertex_samplers
            vertex_shader = load_shader(device, vertex_path, SDL_GPU_SHADERSTAGE_VERTEX, blocks, textures)
        else
            vertex_shader = load_shader(device, "build/shaders/sky.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 0, 0)
        end if
        blocks = 1
        if (present(uniform_buffers)) blocks = uniform_buffers
        buffers = 0
        if (present(storage_buffers)) buffers = storage_buffers
        textures = 0
        if (present(storage_textures)) textures = storage_textures
        sample_total = 1
        if (present(samples)) sample_total = max(samples, 1)
        if (textures > 0) then
            fragment_shader = load_shader(device, fragment_path, SDL_GPU_SHADERSTAGE_FRAGMENT, blocks, samplers, &
                                          num_storage_buffers=buffers, num_storage_textures=textures)
        else
            fragment_shader = load_shader(device, fragment_path, SDL_GPU_SHADERSTAGE_FRAGMENT, blocks, samplers, &
                                          num_storage_buffers=buffers)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            ! veiling: Das Neue kommt dazu, das Vorhandene bleibt zu dem Anteil, den die Deckkraft des Neuen nennt.
            if (present(veiling)) then
                if (veiling) then
                    color_targets(1)%blend_state%enable_blend = .true._c_bool
                    color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
                    color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
                    color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
                end if
            end if
            if (present(additive)) then
                if (additive) then
                    color_targets(1)%blend_state%enable_blend = .true._c_bool
                    color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
                    color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
                end if
            end if
            if (present(mixing)) then
                if (mixing) then
                    color_targets(1)%blend_state%enable_blend = .true._c_bool
                    color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
                    color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                    color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
                    color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
                end if
            end if
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%depth_stencil_state%enable_depth_test = .false._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 1
            if (present(untouched_format)) then
                color_targets(2)%format = untouched_format
                color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
                color_targets(2)%blend_state%color_write_mask = 0
                info%target_info%num_color_targets = 2
                if (sample_total > 1) then
                    color_targets(2)%format = SURFACE_BITS_FORMAT
                    color_targets(3) = color_targets(2)
                    color_targets(3)%format = DEPTH_BITS_FORMAT
                    info%target_info%num_color_targets = 3
                    info%multisample_state%sample_count = sample_count_code(sample_total)
                end if
            end if
            if (present(second_format)) then
                color_targets(2)%format = second_format
                info%target_info%num_color_targets = 2
            end if
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            if (present(with_depth)) info%target_info%has_depth_stencil_target = logical(with_depth, c_bool)
            if (present(depth_only)) then
                if (depth_only) then
                    info%target_info%num_color_targets = 0
                    info%target_info%has_depth_stencil_target = .true._c_bool
                    info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_ALWAYS
                    info%depth_stencil_state%enable_depth_test = .true._c_bool
                    info%depth_stencil_state%enable_depth_write = .true._c_bool
                end if
            end if
            if (present(writes_depth)) then
                if (writes_depth) then
                    info%target_info%has_depth_stencil_target = .true._c_bool
                    info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_ALWAYS
                    info%depth_stencil_state%enable_depth_test = .true._c_bool
                    info%depth_stencil_state%enable_depth_write = .true._c_bool
                end if
            end if
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(3a)', "SDL_CreateGPUGraphicsPipeline (", fragment_path, "): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_screen_pipeline

    ! Gemeinsamer Samplervertrag für gebundene Materialkarten, unabhängig von Textur und Farbraum.
    ! Aufrufer validiert Rand 1..3, anisotropy 0/2/4/8/16 und bei Anisotropie nearest=false. mip_nearest wählt die
    ! Mipstufe unabhängig vom Filter; ohne Angabe folgt sie nearest.
    function map_sampler_info(wrap_u, wrap_v, nearest, mips, anisotropy, mip_nearest) result(info)
        integer, intent(in) :: wrap_u, wrap_v, anisotropy
        logical, intent(in) :: nearest, mips
        logical, intent(in), optional :: mip_nearest
        type(sdl_gpu_sampler_create_info) :: info
        logical :: nearest_level
        integer(c_int), parameter :: MODES(4) = [SDL_GPU_SAMPLERADDRESSMODE_REPEAT, &
            SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE, SDL_GPU_SAMPLERADDRESSMODE_MIRRORED_REPEAT, &
            SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE]

        nearest_level = nearest
        if (present(mip_nearest)) nearest_level = mip_nearest
        info%min_filter = merge(SDL_GPU_FILTER_NEAREST, SDL_GPU_FILTER_LINEAR, nearest)
        info%mag_filter = info%min_filter
        info%mipmap_mode = merge(SDL_GPU_SAMPLERMIPMAPMODE_NEAREST, SDL_GPU_SAMPLERMIPMAPMODE_LINEAR, nearest_level)
        info%max_lod = merge(1000.0_c_float, 0.0_c_float, mips)
        info%address_mode_u = MODES(wrap_u)
        info%address_mode_v = MODES(wrap_v)
        info%address_mode_w = MODES(wrap_u)
        if (anisotropy > 0) then
            info%enable_anisotropy = .true._c_bool
            info%max_anisotropy = real(anisotropy, c_float)
        end if
    end function map_sampler_info

    function create_sampler(device) result(sampler)
        type(c_ptr), intent(in) :: device
        type(c_ptr) :: sampler

        type(sdl_gpu_sampler_create_info) :: info

        ! Trilinear: weich beim Vergrößern, Mipmaps gegen Flimmern beim Verkleinern.
        info%min_filter = SDL_GPU_FILTER_LINEAR
        info%mag_filter = SDL_GPU_FILTER_LINEAR
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_LINEAR
        info%max_lod = 1000.0_c_float
        info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_REPEAT
        info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_REPEAT
        info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_REPEAT
        sampler = sdl_create_gpu_sampler(device, info)
        if (.not. c_associated(sampler)) print '(2a)', "SDL_CreateGPUSampler: ", sdl_get_error()
    end function create_sampler

    ! Legt Schattenkarte, Sampler mit Tiefenvergleich und die Pipeline für den Tiefen-Durchgang an.
    subroutine create_shadow_objects(device, depth_format, shadow_map, shadow_sampler, height)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: depth_format
        type(c_ptr), intent(out) :: shadow_map, shadow_sampler
        ! Höhe der Karte in Texeln (größer mit Feldern für Punktlichter); Vorgabe SHADOW_ATLAS_HEIGHT.
        integer, intent(in), optional :: height

        type(sdl_gpu_texture_create_info) :: texture_info
        type(sdl_gpu_sampler_create_info) :: sampler_info

        texture_info%type = SDL_GPU_TEXTURETYPE_2D
        texture_info%format = depth_format
        texture_info%usage = ior(SDL_GPU_TEXTUREUSAGE_DEPTH_STENCIL_TARGET, SDL_GPU_TEXTUREUSAGE_SAMPLER)
        texture_info%width = int(SHADOW_ATLAS_WIDTH, uint32)
        texture_info%height = int(SHADOW_ATLAS_HEIGHT, uint32)
        if (present(height)) texture_info%height = int(height, uint32)
        texture_info%layer_count_or_depth = 1
        texture_info%num_levels = 1
        shadow_map = sdl_create_gpu_texture(device, texture_info)

        ! Der Sampler vergleicht die gespeicherte Tiefe mit einem Vergleichswert und mittelt das Ergebnis über
        ! benachbarte Texel; das gibt weiche Schattenränder.
        sampler_info%min_filter = SDL_GPU_FILTER_LINEAR
        sampler_info%mag_filter = SDL_GPU_FILTER_LINEAR
        sampler_info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        sampler_info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        sampler_info%compare_op = SDL_GPU_COMPAREOP_LESS_OR_EQUAL
        sampler_info%enable_compare = .true._c_bool
        shadow_sampler = sdl_create_gpu_sampler(device, sampler_info)
    end subroutine create_shadow_objects

    ! Pipeline für Partikel (sprites.vert, sprites.frag) im Durchgang der Szene: ohne Vertex-Buffer, mit Tiefentest,
    ! aber ohne die Tiefe zu schreiben; die Farbe (schon mit der Deckkraft malgenommen) kommt über das Bild. Ins
    ! zweite Farbziel der Szene schreibt sie nichts.
    function create_sprite_pipeline(device, color_format, surface_format, depth_format, atmosphere) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, surface_format, depth_format
        logical, intent(in), optional :: atmosphere
        logical :: air
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(2)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        air = .false.
        if (present(atmosphere)) air = atmosphere
        pipeline = c_null_ptr
        vertex_shader = load_shader(device, "build/shaders/sprites.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 1, 0, &
                                    num_storage_buffers=1)
        if (air) then
        fragment_shader = load_shader(device, "build/shaders/atmosphere_sprites.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 3, &
                                      num_storage_buffers=1)
        else
        fragment_shader = load_shader(device, "build/shaders/sprites.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 1, 1)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(2)%format = surface_format
            color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
            color_targets(2)%blend_state%color_write_mask = 0
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 2
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Partikel): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_sprite_pipeline

    ! Welttext: Zeichen als Vierecke ohne Vertex-Buffer wie die Partikel
    ! (shaders/world_text.vert, world_text.frag; mit atmosphere die Fassung mit Luftperspektive). Vorne liegende Farbe
    ! schon mit der Deckung malgenommen, Tiefentest an, kein Tiefenschreiben, beide Seiten sichtbar. kind: 0 fest im
    ! Raum mit Tiefenversatz zur Kamera hin (ein Schild auf einer Wand flimmert nicht), 1 ohne Versatz (zur Kamera
    ! gedreht), 2 ohne Tiefentest (durch Wände).
    function create_world_text_pipeline(device, color_format, surface_format, depth_format, kind, atmosphere) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, surface_format, depth_format
        integer, intent(in) :: kind
        logical, intent(in) :: atmosphere
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(2)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        vertex_shader = load_shader(device, "build/shaders/world_text.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 2, 0, &
                                    num_storage_buffers=1)
        if (atmosphere) then
            fragment_shader = load_shader(device, "build/shaders/atmosphere_world_text.frag.spv", &
                                          SDL_GPU_SHADERSTAGE_FRAGMENT, 3, 3, num_storage_buffers=1)
        else
            fragment_shader = load_shader(device, "build/shaders/world_text.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 1)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(2)%format = surface_format
            color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
            color_targets(2)%blend_state%color_write_mask = 0
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            if (kind == 0) then
                ! Zur Kamera hin (kleinere Tiefe), wie der Schattendurchgang mit umgekehrtem Vorzeichen.
                info%rasterizer_state%enable_depth_bias = .true._c_bool
                info%rasterizer_state%depth_bias_constant_factor = -4.0_c_float
                info%rasterizer_state%depth_bias_slope_factor = -2.0_c_float
            end if
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS_OR_EQUAL
            info%depth_stencil_state%enable_depth_test = merge(.false._c_bool, .true._c_bool, kind == 2)
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 2
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Welttext): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_world_text_pipeline

    ! Bänder: sechs Ecken je Band ohne Vertex-Buffer (shaders/ribbon.vert, ribbon.frag). Farbe schon mit der Deckkraft
    ! malgenommen, Tiefentest an (LESS_OR_EQUAL), kein Tiefenschreiben, beide Seiten sichtbar; ins zweite Farbziel der
    ! Szene schreibt sie nichts. Unbeleuchtet und ohne Nebel.
    function create_ribbon_pipeline(device, color_format, surface_format, depth_format) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, surface_format, depth_format
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(2)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        vertex_shader = load_shader(device, "build/shaders/ribbon.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 1, 0, &
                                    num_storage_buffers=1)
        fragment_shader = load_shader(device, "build/shaders/ribbon.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 0, 0)
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(2)%format = surface_format
            color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
            color_targets(2)%blend_state%color_write_mask = 0
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS_OR_EQUAL
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 2
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Bänder): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_ribbon_pipeline

    ! Ausgestanzte Sprites belegen wie deckende Modelle die Tiefe.
    function create_atlas_pipeline(device, color_format, surface_format, depth_format, blend, samples, vertex_path) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, surface_format, depth_format
        integer, intent(in) :: blend, samples
        character(len=*), optional, intent(in) :: vertex_path
        character(:), allocatable :: source
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(3)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        source = "build/shaders/sprite.vert.spv"
        if (present(vertex_path)) source = vertex_path
        vertex_shader = load_shader(device, source, SDL_GPU_SHADERSTAGE_VERTEX, 1, 0, &
                                    num_storage_buffers=2)
        if (samples > 1) then
            fragment_shader = load_shader(device, "build/shaders/sprite_msaa.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 1, 2)
        else
            fragment_shader = load_shader(device, "build/shaders/sprite.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 1, 2)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            if (blend /= 0) then
                associate (state => color_targets(1)%blend_state)
                    state%enable_blend = .true._c_bool
                    state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    state%dst_color_blendfactor = merge(SDL_GPU_BLENDFACTOR_ONE, SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA, blend == 2)
                    state%color_blend_op = SDL_GPU_BLENDOP_ADD
                    state%src_alpha_blendfactor = merge(SDL_GPU_BLENDFACTOR_ZERO, SDL_GPU_BLENDFACTOR_ONE, blend == 2)
                    state%dst_alpha_blendfactor = state%dst_color_blendfactor
                    state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
                end associate
            end if
            color_targets(2)%format = surface_format
            color_targets(2)%blend_state%enable_color_write_mask = logical(blend /= 0,c_bool)
            color_targets(2)%blend_state%color_write_mask = 0
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS_OR_EQUAL
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            info%depth_stencil_state%enable_depth_write = logical(blend == 0,c_bool)
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 2
            if (samples > 1) then
                color_targets(2)%format = SURFACE_BITS_FORMAT
                color_targets(3)%format = DEPTH_BITS_FORMAT
                info%target_info%num_color_targets = 3
                info%multisample_state%sample_count = sample_count_code(samples)
            end if
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Sprites): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_atlas_pipeline

    ! Pipeline für Decals: zeichnet die Rückseiten ihrer Quader ohne Tiefentest (so auch, wenn die Kamera im Quader
    ! steht) über das fertige Bild der Szene. multiply: Das Ergebnis wird mit dem Bild malgenommen (abdunkeln),
    ! sonst deckend darübergelegt. material wählt die Fassung mit Material (decals_material*, vier Sampler
    ! und ein Speicher-Buffer mehr, ein Uniform-Block DecalLook); layers die Schichten vor dem Licht (decals_layers):
    ! drei Ziele layer_format (Farbe, Normale, Rauheit und Metall), vormultipliziert darübergemischt, Alpha der Rest.
    function create_decal_pipeline(device, color_format, multiply, atmosphere, material, layers) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format
        logical, intent(in) :: multiply
        logical, intent(in), optional :: atmosphere, material, layers
        logical :: air, with_material, with_layers
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(3)
        type(sdl_gpu_graphics_pipeline_create_info) :: info
        integer :: k, targets

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        air = .false.
        if (present(atmosphere)) air = atmosphere
        with_material = .false.
        if (present(material)) with_material = material
        with_layers = .false.
        if (present(layers)) with_layers = layers
        if (with_layers) then
            with_material = .true.
            air = .false.
        end if
        pipeline = c_null_ptr
        vertex_shader = load_shader(device, "build/shaders/decals.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 1, 0, &
                                    num_storage_buffers=1)
        if (with_layers) then
            fragment_shader = load_shader(device, "build/shaders/decals_layers.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, &
                                          3, 8, num_storage_buffers=3)
        else if (with_material .and. air) then
            fragment_shader = load_shader(device, merge("build/shaders/atmosphere_decals_material_multiply.frag.spv", &
                                                        "build/shaders/atmosphere_decals_material.frag.spv         ", &
                                                        multiply), SDL_GPU_SHADERSTAGE_FRAGMENT, 4, 10, num_storage_buffers=4)
        else if (with_material) then
            fragment_shader = load_shader(device, merge("build/shaders/decals_material_multiply.frag.spv", &
                                                        "build/shaders/decals_material.frag.spv         ", multiply), &
                                          SDL_GPU_SHADERSTAGE_FRAGMENT, 3, 8, num_storage_buffers=3)
        else if (air) then
        fragment_shader = load_shader(device, merge("build/shaders/atmosphere_decals_multiply.frag.spv", &
                                                    "build/shaders/atmosphere_decals.frag.spv         ", multiply), &
                                      SDL_GPU_SHADERSTAGE_FRAGMENT, 3, 6, num_storage_buffers=3)
        else
        fragment_shader = load_shader(device, merge("build/shaders/decals_multiply.frag.spv", &
                                                    "build/shaders/decals.frag.spv         ", multiply), &
                                      SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 4, num_storage_buffers=2)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            targets = 1
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            if (with_layers) then
                ! Je Schicht: Farbe vormultipliziert darüber, Alpha (Rest der Fläche) mal 1 − Deckung.
                targets = 3
                do k = 1, 3
                    color_targets(k)%format = color_format
                    color_targets(k)%blend_state%enable_blend = .true._c_bool
                    color_targets(k)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                    color_targets(k)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                    color_targets(k)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                    color_targets(k)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                    color_targets(k)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
                    color_targets(k)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
                end do
            else if (multiply) then
                color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_DST_COLOR
                color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            else
                color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
                color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
                color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            end if
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_FRONT
            info%rasterizer_state%front_face = SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
            ! Auch was hinter der fernen Ebene läge, wird gezeichnet: Die Rückseite eines großen Quaders darf nicht
            ! abgeschnitten werden.
            info%rasterizer_state%enable_depth_clip = .false._c_bool
            info%depth_stencil_state%enable_depth_test = .false._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = int(targets, uint32)
            info%target_info%has_depth_stencil_target = .false._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Decals): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_decal_pipeline

    ! Pipeline für Wasser: ein Rechteck je Gewässer ohne Vertex-Buffer, über das Bild der Szene gemischt (Farbe
    ! schon mit der Deckkraft malgenommen), ohne Tiefenziel: Der Fragment-Shader liest die Tiefe der Szene und
    ! verwirft selbst, was verdeckt ist. Beide Seiten werden gezeichnet (die Kamera kann unter Wasser sein).
    ! mesh: dasselbe für Teile eines Modells mit Wasser im Material, mit den Buffern der
    ! Szene und mesh.vert (skinned: mit Haut) statt des Rechtecks; der Fragment-Shader ist water.frag mit WATER_MESH.
    function create_water_pipeline(device, color_format, atmosphere, mesh, skinned) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format
        logical, intent(in), optional :: atmosphere, mesh, skinned
        logical :: air, netted, skin
        type(c_ptr) :: pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_color_target_description), target :: color_targets(1)
        type(sdl_gpu_vertex_buffer_description), target :: buffer_descriptions(3)
        type(sdl_gpu_vertex_attribute), target :: attributes(6)
        type(sdl_gpu_graphics_pipeline_create_info) :: info

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        air = .false.
        if (present(atmosphere)) air = atmosphere
        netted = .false.
        if (present(mesh)) netted = mesh
        skin = .false.
        if (present(skinned)) skin = skinned .and. netted
        pipeline = c_null_ptr
        if (netted) then
            vertex_shader = load_shader(device, merge("build/shaders/mesh_skinned.vert.spv", &
                                                      "build/shaders/mesh.vert.spv        ", skin), &
                                        SDL_GPU_SHADERSTAGE_VERTEX, 2, 0, num_storage_buffers=2)
        else
            vertex_shader = load_shader(device, "build/shaders/water.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, 2, 0)
        end if
        if (air) then
        fragment_shader = load_shader(device, merge("build/shaders/atmosphere_water_mesh.frag.spv", &
                                                    "build/shaders/atmosphere_water.frag.spv     ", netted), &
                                      SDL_GPU_SHADERSTAGE_FRAGMENT, 3, 5, num_storage_buffers=2)
        else
        fragment_shader = load_shader(device, merge("build/shaders/water_mesh.frag.spv", &
                                                    "build/shaders/water.frag.spv     ", netted), &
                                      SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 3, num_storage_buffers=1)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            color_targets(1)%format = color_format
            color_targets(1)%blend_state%enable_blend = .true._c_bool
            color_targets(1)%blend_state%src_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%dst_color_blendfactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
            color_targets(1)%blend_state%src_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ZERO
            color_targets(1)%blend_state%dst_alpha_blendfactor = SDL_GPU_BLENDFACTOR_ONE
            color_targets(1)%blend_state%color_blend_op = SDL_GPU_BLENDOP_ADD
            color_targets(1)%blend_state%alpha_blend_op = SDL_GPU_BLENDOP_ADD
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            if (netted) then
                ! Dieselben Buffer wie beim Zeichnen der Szene (wie create_stencil_pipeline).
                buffer_descriptions(1)%slot = 0
                buffer_descriptions(1)%pitch = int(FLOATS_PER_VERTEX * FLOAT_BYTES, uint32)
                buffer_descriptions(1)%input_rate = SDL_GPU_VERTEXINPUTRATE_VERTEX
                attributes(1)%location = 0
                attributes(1)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
                attributes(1)%offset = 0
                attributes(2)%location = 1
                attributes(2)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
                attributes(2)%offset = int(3 * FLOAT_BYTES, uint32)
                attributes(3)%location = 2
                attributes(3)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2
                attributes(3)%offset = int(6 * FLOAT_BYTES, uint32)
                buffer_descriptions(2)%slot = 1
                buffer_descriptions(2)%pitch = int(INSTANCE_BYTES, uint32)
                buffer_descriptions(2)%input_rate = SDL_GPU_VERTEXINPUTRATE_INSTANCE
                attributes(4)%location = 3
                attributes(4)%buffer_slot = 1
                attributes(4)%format = SDL_GPU_VERTEXELEMENTFORMAT_UINT
                attributes(4)%offset = 0
                if (skin) call describe_skin_buffer(buffer_descriptions(3), attributes(5:6))
                info%vertex_input_state%vertex_buffer_descriptions = c_loc(buffer_descriptions)
                info%vertex_input_state%num_vertex_buffers = merge(3_uint32, 2_uint32, skin)
                info%vertex_input_state%vertex_attributes = c_loc(attributes)
                info%vertex_input_state%num_vertex_attributes = merge(6_uint32, 4_uint32, skin)
            end if
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            info%rasterizer_state%front_face = SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            info%depth_stencil_state%enable_depth_test = .false._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 1
            info%target_info%has_depth_stencil_target = .false._c_bool
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Wasser): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_water_pipeline

    ! Pipeline, die nur die Tiefe aus Sicht der Sonne schreibt; skinned wie bei create_pipeline. cutout: für
    ! ausgestanzte Materialien, liest die Deckkraft aus dem Bild (nicht zusammen mit skinned). material_uvs: das
    ! Modell hat set-model-material-uvs mit eigener Wahl, der Schatten liest die Farbkarte an derselben
    ! transformierten Koordinate wie der Bilddurchgang (eigene Vertex-Variante, sonst unverändert).
    ! camera legt dieselbe Pipeline für die Tiefe vorweg aus Sicht der Kamera an (Decals vor dem Licht): ohne
    ! Vorhalt der Tiefe, im Tiefenformat der Szene.
    ! mask legt die Pipeline des Programms der Maske an (starr oder mit Haut, nicht mit cutout): Eckpunkte
    ! shadow_mask*.vert.spv mit Normale und UV, Fragment shadow_mask.frag.spv mit dem Interpreter in Stufe 2 (SpecId 0),
    ! zehn Samplern, dem Vorrat der Programme und zwei Uniforms (ShadowMask, UvDraw). Eine für alle Masken.
    ! uv_special mit uv_special_family (UV_FAMILY_SPEC, _PROC, _SHORT aus specialize_uv_programs) legt mit
    ! mask die spezialisierte Fassung an (shadow_mask_uvspec[proc|short].frag.spv, Konstanten gepatcht, strikt).
    function create_shadow_pipeline(device, depth_format, skinned, cutout, material_uvs, camera, mask, uv_special, &
                                    uv_special_family) result(shadow_pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: depth_format
        logical, intent(in) :: skinned, cutout
        logical, intent(in), optional :: material_uvs, camera, mask
        integer(c_int32_t), intent(in), optional :: uv_special(0:)
        integer, intent(in), optional :: uv_special_family
        type(c_ptr) :: shadow_pipeline

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_vertex_buffer_description), target :: buffer_descriptions(3)
        type(sdl_gpu_vertex_attribute), target :: attributes(6)
        type(sdl_gpu_graphics_pipeline_create_info) :: info
        logical :: use_material_uvs, masked
        integer :: count

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        use_material_uvs = .false.
        if (present(material_uvs)) use_material_uvs = material_uvs
        masked = .false.
        if (present(mask)) masked = mask
        shadow_pipeline = c_null_ptr
        if (masked) then
            vertex_shader = load_shader(device, merge("build/shaders/shadow_mask_skinned.vert.spv", &
                                                      "build/shaders/shadow_mask.vert.spv        ", skinned), &
                                        SDL_GPU_SHADERSTAGE_VERTEX, 3, 0, num_storage_buffers=4, &
                                        specialization=[2_c_int32_t])
            ! Die Eckpunktprogramme rechnet der Interpreter in Stufe 2 (SpecId 0) wie mesh.vert für Teile mit Wort 9,
            ! Bit 21; ohne sie scheiterten attribute, skin-direction, model … still (Ergebnis 0).
            if (present(uv_special) .and. present(uv_special_family)) then
                select case (uv_special_family)
                case (UV_FAMILY_SPEC)
                    fragment_shader = load_shader(device, "build/shaders/shadow_mask_uvspec.frag.spv", &
                        SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 10, num_storage_buffers=2, &
                        specialization=uv_special(0:uv_special_length(UV_FAMILY_SPEC) - 1), strict=.true.)
                case (UV_FAMILY_PROC)
                    fragment_shader = load_shader(device, "build/shaders/shadow_mask_uvspecproc.frag.spv", &
                        SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 10, num_storage_buffers=2, &
                        specialization=uv_special(0:uv_special_length(UV_FAMILY_PROC) - 1), strict=.true.)
                case (UV_FAMILY_SHORT)
                    fragment_shader = load_shader(device, "build/shaders/shadow_mask_uvspecshort.frag.spv", &
                        SDL_GPU_SHADERSTAGE_FRAGMENT, 2, 10, num_storage_buffers=2, &
                        specialization=uv_special(0:uv_special_length(UV_FAMILY_SHORT) - 1), strict=.true.)
                case default
                    fragment_shader = c_null_ptr
                end select
            else
                fragment_shader = load_shader(device, "build/shaders/shadow_mask.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, &
                                              2, 10, num_storage_buffers=2, specialization=[2_c_int32_t])
            end if
        else if (cutout) then
            if (use_material_uvs) then
                vertex_shader = load_shader(device, "build/shaders/shadow_cutout_uvs.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, &
                                            2, 0, num_storage_buffers=2)
            else
                vertex_shader = load_shader(device, "build/shaders/shadow_cutout.vert.spv", SDL_GPU_SHADERSTAGE_VERTEX, &
                                            2, 0, num_storage_buffers=2)
            end if
            fragment_shader = load_shader(device, "build/shaders/shadow_cutout.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 1, 1)
        else
            vertex_shader = load_shader(device, merge("build/shaders/shadow_skinned.vert.spv", &
                                                      "build/shaders/shadow.vert.spv        ", skinned), &
                                        SDL_GPU_SHADERSTAGE_VERTEX, 2, 0, num_storage_buffers=2)
            fragment_shader = load_shader(device, "build/shaders/shadow.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 0, 0)
        end if
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            ! Dieselben Buffer wie beim Zeichnen der Szene; gelesen werden nur Position und Entity-Nummer.
            buffer_descriptions(1)%slot = 0
            buffer_descriptions(1)%pitch = int(FLOATS_PER_VERTEX * FLOAT_BYTES, uint32)
            buffer_descriptions(1)%input_rate = SDL_GPU_VERTEXINPUTRATE_VERTEX
            buffer_descriptions(2)%slot = 1
            buffer_descriptions(2)%pitch = int(INSTANCE_BYTES, uint32)
            buffer_descriptions(2)%input_rate = SDL_GPU_VERTEXINPUTRATE_INSTANCE
            attributes(1)%location = 0
            attributes(1)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
            attributes(1)%offset = 0
            attributes(2)%location = 3
            attributes(2)%buffer_slot = 1
            attributes(2)%format = SDL_GPU_VERTEXELEMENTFORMAT_UINT
            attributes(2)%offset = 0
            count = 2
            if (cutout .or. masked) then
                ! Statt der Haut (mit der Maske: vor der Haut) die Texturkoordinaten aus dem ersten Buffer.
                attributes(3)%location = 2
                attributes(3)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2
                attributes(3)%offset = int(6 * FLOAT_BYTES, uint32)
                count = 3
            end if
            if (masked) then
                attributes(4)%location = 1
                attributes(4)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
                attributes(4)%offset = int(3 * FLOAT_BYTES, uint32)
                count = 4
            end if
            if (skinned) then
                call describe_skin_buffer(buffer_descriptions(3), attributes(count + 1:count + 2))
                count = count + 2
            end if

            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%vertex_input_state%vertex_buffer_descriptions = c_loc(buffer_descriptions)
            info%vertex_input_state%num_vertex_buffers = merge(3_uint32, 2_uint32, skinned)
            info%vertex_input_state%vertex_attributes = c_loc(attributes)
            info%vertex_input_state%num_vertex_attributes = int(count, uint32)
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            ! Beide Seiten zeichnen: Auch offene Flächen wie eine einzelne Platte werfen dann Schatten.
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_NONE
            ! Die Tiefe etwas nach hinten schieben, damit Flächen sich nicht selbst beschatten.
            info%rasterizer_state%enable_depth_bias = .true._c_bool
            info%rasterizer_state%depth_bias_constant_factor = 1.5_c_float
            info%rasterizer_state%depth_bias_slope_factor = 2.5_c_float
            if (present(camera)) then
                ! Wie der Durchgang der Szene ohne Rückseiten: sonst stünde in der Tiefe vorweg eine Fläche, die das
                ! Bild nicht zeigt (einseitige Wand von hinten).
                if (camera) then
                    info%rasterizer_state%enable_depth_bias = .false._c_bool
                    info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_BACK
                    info%rasterizer_state%front_face = SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
                end if
            end if
            info%rasterizer_state%enable_depth_clip = .true._c_bool
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            info%depth_stencil_state%enable_depth_write = .true._c_bool
            info%target_info%num_color_targets = 0
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            shadow_pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(shadow_pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Schatten): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_shadow_pipeline

    ! Pipeline, die den Schablonenzähler eines geschlossenen Volumens aufbaut (Carmacks Umkehrung, z-fail):
    ! gegen die vorhandene Szenentiefe, ohne Farbe und ohne Tiefe zu schreiben. Der Vergleich ist IMMER, damit der
    ! Zähler an jeder Fläche des Volumens weiterläuft; erhöht und verringert wird nur bei Tiefentestfehler, sättigend.
    ! Weil sättigend bei null nicht unter null geht, werden Vorder- und Rückseiten in zwei Zeichnungen getrennt: Die
    ! Pipeline mit increment rasiert nur die Rückseiten (CULLMODE_FRONT) und erhöht, die andere nur die Vorderseiten
    ! (CULLMODE_BACK) und verringert. Der Zeichner ruft erst alle Rückseiten, dann alle Vorderseiten auf; nur so hebt
    ! sich ein Paar Flächen hinter der Szenenfläche in jedem Fall auf.
    function create_stencil_pipeline(device, color_format, depth_format, skinned, samples, increment) result(pipeline)
        type(c_ptr), intent(in) :: device
        integer(c_int), intent(in) :: color_format, depth_format
        logical, intent(in) :: skinned
        ! samples (2, 4): dieselbe Abtastung wie die Szene, damit die Maske je Abtastung entsteht.
        integer, intent(in), optional :: samples
        ! increment: Rückseiten erhöhen (nur sie werden gerastert); sonst Vorderseiten verringern.
        logical, intent(in) :: increment
        type(c_ptr) :: pipeline
        integer :: operation

        type(c_ptr) :: vertex_shader, fragment_shader
        type(sdl_gpu_vertex_buffer_description), target :: buffer_descriptions(3)
        type(sdl_gpu_vertex_attribute), target :: attributes(6)
        type(sdl_gpu_color_target_description), target :: color_targets(3)
        type(sdl_gpu_graphics_pipeline_create_info) :: info
        integer :: sample_total

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_PIPELINES)
        pipeline = c_null_ptr
        sample_total = 1
        if (present(samples)) sample_total = max(samples, 1)
        vertex_shader = load_shader(device, merge("build/shaders/mesh_skinned.vert.spv", "build/shaders/mesh.vert.spv        ", &
                                                  skinned), SDL_GPU_SHADERSTAGE_VERTEX, 2, 0, num_storage_buffers=2)
        fragment_shader = load_shader(device, "build/shaders/stencil_volume.frag.spv", SDL_GPU_SHADERSTAGE_FRAGMENT, 0, 0)
        if (c_associated(vertex_shader) .and. c_associated(fragment_shader)) then
            buffer_descriptions(1)%slot = 0
            buffer_descriptions(1)%pitch = int(FLOATS_PER_VERTEX * FLOAT_BYTES, uint32)
            buffer_descriptions(1)%input_rate = SDL_GPU_VERTEXINPUTRATE_VERTEX
            attributes(1)%location = 0
            attributes(1)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
            attributes(1)%offset = 0
            attributes(2)%location = 1
            attributes(2)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3
            attributes(2)%offset = int(3 * FLOAT_BYTES, uint32)
            attributes(3)%location = 2
            attributes(3)%format = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2
            attributes(3)%offset = int(6 * FLOAT_BYTES, uint32)
            buffer_descriptions(2)%slot = 1
            buffer_descriptions(2)%pitch = int(INSTANCE_BYTES, uint32)
            buffer_descriptions(2)%input_rate = SDL_GPU_VERTEXINPUTRATE_INSTANCE
            attributes(4)%location = 3
            attributes(4)%buffer_slot = 1
            attributes(4)%format = SDL_GPU_VERTEXELEMENTFORMAT_UINT
            attributes(4)%offset = 0
            if (skinned) call describe_skin_buffer(buffer_descriptions(3), attributes(5:6))

            color_targets(1)%format = color_format
            color_targets(2)%format = color_format
            color_targets(1)%blend_state%enable_color_write_mask = .true._c_bool
            color_targets(1)%blend_state%color_write_mask = 0
            color_targets(2)%blend_state%enable_color_write_mask = .true._c_bool
            color_targets(2)%blend_state%color_write_mask = 0
            info%vertex_shader = vertex_shader
            info%fragment_shader = fragment_shader
            info%vertex_input_state%vertex_buffer_descriptions = c_loc(buffer_descriptions)
            info%vertex_input_state%num_vertex_buffers = merge(3_uint32, 2_uint32, skinned)
            info%vertex_input_state%vertex_attributes = c_loc(attributes)
            info%vertex_input_state%num_vertex_attributes = merge(6_uint32, 4_uint32, skinned)
            info%primitive_type = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
            info%rasterizer_state%fill_mode = SDL_GPU_FILLMODE_FILL
            ! Getrennt: Rückseiten erhöhen (nur sie werden gerastert) oder Vorderseiten verringern.
            operation = SDL_GPU_STENCILOP_DECREMENT_AND_CLAMP
            info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_BACK
            if (increment) then
                operation = SDL_GPU_STENCILOP_INCREMENT_AND_CLAMP
                info%rasterizer_state%cull_mode = SDL_GPU_CULLMODE_FRONT
            end if
            info%rasterizer_state%front_face = SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
            info%depth_stencil_state%compare_op = SDL_GPU_COMPAREOP_LESS
            info%depth_stencil_state%enable_depth_test = .true._c_bool
            info%depth_stencil_state%enable_depth_write = .false._c_bool
            info%depth_stencil_state%enable_stencil_test = .true._c_bool
            info%depth_stencil_state%front_stencil_state%compare_op = SDL_GPU_COMPAREOP_ALWAYS
            info%depth_stencil_state%front_stencil_state%fail_op = SDL_GPU_STENCILOP_KEEP
            info%depth_stencil_state%front_stencil_state%pass_op = SDL_GPU_STENCILOP_KEEP
            info%depth_stencil_state%front_stencil_state%depth_fail_op = operation
            info%depth_stencil_state%back_stencil_state = info%depth_stencil_state%front_stencil_state
            info%depth_stencil_state%compare_mask = -1
            info%depth_stencil_state%write_mask = -1
            info%target_info%color_target_descriptions = c_loc(color_targets)
            info%target_info%num_color_targets = 2
            info%target_info%depth_stencil_format = depth_format
            info%target_info%has_depth_stencil_target = .true._c_bool
            if (sample_total > 1) then
                ! Dieselben Ziele wie die Szene mit mehreren Abtastungen (multisampling.f90): Farbe, Oberfläche als
                ! Bits, Tiefe als Bits; in alle schreibt das Volumen nichts.
                color_targets(2)%format = SURFACE_BITS_FORMAT
                color_targets(3) = color_targets(2)
                color_targets(3)%format = DEPTH_BITS_FORMAT
                info%target_info%num_color_targets = 3
                info%multisample_state%sample_count = sample_count_code(sample_total)
            end if
            pipeline = sdl_create_gpu_graphics_pipeline(device, info)
            if (.not. c_associated(pipeline)) print '(2a)', "SDL_CreateGPUGraphicsPipeline (Schablonenvolumen): ", sdl_get_error()
        end if
        if (c_associated(vertex_shader)) call sdl_release_gpu_shader(device, vertex_shader)
        if (c_associated(fragment_shader)) call sdl_release_gpu_shader(device, fragment_shader)
    end function create_stencil_pipeline

end module pipelines
