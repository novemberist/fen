! Modelle aus Dateien, mit einem Cache nach Pfad: Mesh auf der GPU, Teile mit je eigenem Material (Texturen für
! Farbe, Normalen, Rauheit und Metall, Grundfarbe und die Werte über das Grundmodell hinaus), bei bewegten Modellen
! das Gerüst, dazu die Dreiecke für die Kollision.
!
! Automatische Detailstufen: Wünscht jemand sie für einen Pfad (set_wish, set_default), rechnet build sie mit dem feinen
! Modell (model_detail.f90; hat der Thread des Ladens im Hintergrund sie schon gerechnet, nimmt build seine) und hängt
! ihre Indizes an den Indexbuffer des feinen Netzes. Jede Stufe ist ein eigener Eintrag im Cache mit dem Namen
! "<pfad>@lod<n>", denselben Buffern und eigenen Bereichen je Teil; ihr Eigner (owner) ist das feine Modell, und nur er
! gibt die Buffer frei. Stufen entstehen und gehen mit ihrem Eigner, nie einzeln und nie später: Wo das feine Modell
! steht, stehen seine Stufen, gleich wer gelesen hat und wie viele Threads rechnen. Kollision und alles, was Strahlen
! schickt, bleiben am feinen Netz. Teile, die ausgestanzt oder durchsichtig sind, zeigen in jeder Stufe den feinen
! Bereich.
module models
    use :: image_sources
    use :: images, only: snapshot_image
    use :: model_rules, only: model_map_samplers, model_rule_index, model_rule_set, &
        RULE_FULL_MATERIALS, RULE_HANDEDNESS, RULE_SKIN_WEIGHTS, &
        RULE_MATERIAL_UVS, RULE_UV_INPUTS, RULE_SKIN_NORMALS, RULE_KEEP_NODES, RULE_SOURCE_NORMALS
    use :: collision_mesh, only: prepared_mesh_tree
    use :: load_messages, only: note_load, flush_load_messages, LOAD_NOTE_MODEL, LOAD_NOTE_PART, LOAD_NOTE_MADE
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: animated_bounds, only: animated_bound
    use :: animation, only: matrix_count, rig, skin_offset, prepare_skin_normals
    use :: clip_edits, only: clip_edit_report
    use :: clip_library, only: clip_library_cache
    use :: derived_maps, only: derived_options, bounded_options, derive_maps, derived_key, derive_scalar_height
    use :: height_maps
    use :: height_import, only: height_parallax_settings
    use :: height_materials, only: height_registry
    use :: height_parallax_rules, only: parallax_registry, MAX_PARALLAX_DEPTH
    use :: height_textures, only: height_texture_cache
    use :: parallax_data, only: parallax_draw, dependent_draw
    use :: uv_program_rules, only: uv_program_registry, uv_dependent_map, UV_PART_WORDS, UV_PART_COLOR, uv_map_layers, &
        UV_PART_PARAMS, UV_PART_SCENE_DEPTH_BIT, map_mip_nearest
    use :: uv_programs, only: UV_USES_SAMPLE, UV_USES_BASIS, UV_USES_FROM_BASIS, UV_READS_MAP, UV_READS_SAMPLE, &
        UV_READS_CUBE, UV_READS_CUBE2, UV_READS_ATTRIBUTE, UV_READS_MODEL, UV_CUBE_MAP, UV_CUBE_MAP2, &
        UV_READS_SKIN_DIRECTION
    use :: uv_program_maps, only: UV_COLOR_NUMERIC
    use :: images, only: decoded_image, decode_file, decode_bytes, embedded_name, image_key
    use :: files, only: file_signature, forget_file_signature
    use :: lightmap_swaps, only: swapped_lightmap
    use :: meshes, only: mesh_data, gpu_mesh, release_mesh, upload_mesh, replace_index_buffer, replace_extras
    use :: model_detail, only: build_model_lods
    use :: model_source, only: ALPHA_AUTO, ALPHA_BLEND, ALPHA_MASK, ENVIRONMENT_ADD, ENVIRONMENT_DOUBLE, source_model
    use :: model_reader, only: LOD_MARKER, MESH_MARKER, load_model_file, model_path_level, plain_model_path, &
        clear_model_file_rules, forget_model_files
    use :: model_map_rules, only: rule_generation, blend_wish, apply_map_rules
    use :: simplify, only: DETAIL_LEVELS
    use :: prefetch, only: prefetch_forget, prefetch_take_model, prefetch_restart, prefetch_forget_image, &
        prefetch_take_image, prefetch_release_held
    use :: ao_maps, only: blend_occlusion, mix_occlusion, occlusion_key, image_pixels
    use :: primitives, only: make_cube
    use :: string_map_module, only: string_map
    use :: textures, only: texture_cache, built_image
    use :: load_timing, only: load_scope, load_enter, load_leave, LOAD_TIME_BOUNDS, LOAD_TIME_LIGHTMAPS
    implicit none
    private

    public :: model, model_part, model_cache, report_scene_parts, MESH_MARKER, LOD_MARKER, DETAIL_LEVELS, offer_model
    public :: file_surface_bound, surface_of, normal_of, surface_mode, compose_part, set_part_swap, set_part_procedural, &
        clear_part_procedural

    ! Entpackte Mischquelle der Verdeckung (Oberflächen- oder Verdeckungsbild) während eines Baus oder Auffrischens:
    ! Teilen sich Teile eines Modells ein Bild, wird es einmal geholt oder entpackt und bis zum letzten Teil gehalten.
    type :: mix_source
        character(len=:), allocatable :: key
        integer(c_int8_t), allocatable :: pixels(:, :, :)
        logical :: ok = .false.
    end type mix_source

    ! Wie oft der Hauptthread eine Mischquelle der Verdeckung selbst entpacken musste (read_picture ohne vorgeladenes
    ! Bild); für Modultests (letzter Vorladeauftrag, Treffer im Mischcache).
    integer, public, protected :: occlusion_decodes = 0
    public :: ENVIRONMENT_ADD, ENVIRONMENT_DOUBLE, environment_bounded, specular_bounded
    public :: set_part_blend, blend_mode_code

    ! Wunsch nach automatischen Detailstufen für einen Pfad: nichts gesagt (es gilt die Vorgabe), an oder aus.
    integer, parameter, public :: WISH_UNSET = 0, WISH_ON = 1, WISH_OFF = 2

    ! Die aufgelöste Würfel-Programmkarte eines Teils (Platz 3 oder 4), wie sie beim Laden bindet. Ein
    ! Exemplar mit eigener Karte braucht sie, um den anderen Platz des gemeinsamen Cube-Arrays zu füllen; ohne
    ! eigene Angabe ist image leer und nichts ändert sich.
    type :: cube_map_source
        character(len=:), allocatable :: image
        logical :: numeric = .false.
    end type cube_map_source

    ! Quader an Knoten eines Gerüsts (Maße der Glieder einer Gliederpuppe): je Quader sein Knoten (ab 1) und seine
    ! Ecken im Raum des Knotens. Ein Quader je Knoten; seine Nummer ist die Stelle in der Liste.
    type :: node_box_set
        integer, allocatable :: node(:)
        real(c_float), allocatable :: low(:, :), high(:, :)
        integer :: count = 0
    contains
        procedure :: include => node_box_include
        procedure :: place => node_box_place
        procedure :: find => node_box_find
    end type node_box_set

    ! Der Name eines Bilds im Textur-Cache: Dateipfad oder `<Datei>#image<N>` für eingebettete Bilder.
    type :: map_name
        character(len=:), allocatable :: text
    end type map_name

    ! Karten eines Teils, wie die Datei sie nennt (model_part%file_maps): Folge der Skriptnamen in api_model_maps.f90.
    integer, parameter, public :: PART_MAP_COLOR = 1, PART_MAP_NORMAL = 2, PART_MAP_SURFACE = 3, PART_MAP_EMISSION = 4, &
                                  PART_MAP_SPECULAR = 5, PART_MAP_SPECULAR_COLOR = 6, PART_MAPS = 6

    ! Schwelle eines gerasterten Teils (Mischart dither). Über 1, also nie eine Alphaschwelle: Alles, was
    ! surface(4) > 0 als ausgestanzt behandelt (feine Detailstufe, Schatten mit Bild, Verdeckung), gilt auch hier; die
    ! Shader lesen sie als festes 4×4-Raster (shaders/dither.glsl). Schwellen aus Dateien bleiben bis 1.
    real(c_float), parameter, public :: DITHER_CUTOFF = 2.0_c_float

    ! Ein Bereich der Indizes, der mit einem Material gezeichnet wird.
    type :: model_part
        ! Die Bilder, die die Datei je Karte nennt (leer oder nicht angelegt: keins); bleiben, wenn ein Skript eine
        ! Karte tauscht. Für Werkzeuge (Materialeditor: Karten der glb mit Kleinbild), nicht fürs Zeichnen.
        type(map_name) :: file_maps(PART_MAPS)
        ! Was die Datei zu „zweiseitig“ sagt, ohne Regel (Leser model-part-two-sided, Inspektor).
        logical :: file_two_sided = .false.
        ! Die Bilder, die die glb selbst nennt (Farbe, Normale, Oberfläche, Emission), auch wenn eine Kartenregel
        ! sie ersetzt hat; file_maps nennt die wirksamen (Leser model-part-file-map).
        type(map_name) :: glb_maps(4)
        ! Dateihöhe gehört dem feinen Modell; automatische Stufen leihen dessen Kennung.
        type(height_assignment) :: file_height
        type(height_parallax_settings) :: file_parallax_settings
        ! Parallax: wirksamer Stand nach Regeln und Datei (refresh_parallax); ohne Höhe zeichnet der Teil ohne
        ! Parallax. parallax_said: zuletzt gemeldeter Grund, warum ein gewünschtes POM entfällt (0 keiner).
        type(parallax_draw) :: parallax
        integer :: parallax_said = 0
        integer :: first_index = 0
        integer :: index_count = 0
        ! Originalbereiche für Voxel und Vorberechner.
        integer :: original_first = 0, original_count = 0
        type(c_ptr) :: texture = c_null_ptr
        ! Die Farbtextur aus der Datei: texture, solange kein Skript sie getauscht hat (set_texture). texture_ids
        ! nennt weiter diese, damit sie geladen bleibt und das Zurücksetzen nichts lesen muss.
        ! Bindung je Platz (Farbe, Normale, Oberfläche) in Schichten, sichtbar ist die oberste (compose_part): Grund
        ! (Datei, abgeleitet, gemischt, synthetisch; gehalten über texture_ids, derived_ids), Tausch (swap_textures;
        ! gehalten über map_ids, die Farbe aus set-model-texture vom Skript), prozeduraler Satz (procedural_textures;
        ! gehalten vom Vorrat der Sätze in api_textures).
        ! procedural_surface, _color, _emissive: Werte unter dem Satz (Rauheit/Metall, Grundfarbe, Leuchten).
        integer :: procedural_id = 0
        type(c_ptr) :: procedural_textures(3) = c_null_ptr
        type(c_ptr) :: swap_textures(3) = c_null_ptr
        real(c_float) :: procedural_surface(2) = 0, procedural_color(4) = 1, procedural_emissive(3) = 0
        ! Mittlere Farbe des Satzes (für das Laufzeitlicht ohne Gerät, wie texture_swap_mean beim Tausch).
        real(c_float) :: procedural_mean(3) = 1
        type(c_ptr) :: file_texture = c_null_ptr
        type(c_ptr) :: normal_texture = c_null_ptr     ! Normalenkarte; ohne eigene eine flache
        type(c_ptr) :: surface_texture = c_null_ptr    ! Rauheit (grün) und Metall (blau); ohne eigene weiß
        ! Lichtkarte und ihr Faktor; c_null_ptr, wenn der Teil keine hat.
        type(c_ptr) :: lightmap = c_null_ptr
        real(c_float) :: lightmap_scale = 1.0_c_float
        ! Umgebungskarte (Kugelkarte, gelesen an der Spiegelrichtung), ihre Stärke und Mischart (ENVIRONMENT_*);
        ! c_null_ptr oder Stärke 0: keine. Dahinter, was die Datei sagt, bevor ein Skript es ändert
        ! (set_environment); texture_ids nennt weiter die der Datei.
        type(c_ptr) :: environment = c_null_ptr
        real(c_float) :: environment_strength = 0.0_c_float
        integer :: environment_mode = ENVIRONMENT_ADD
        type(c_ptr) :: file_environment = c_null_ptr
        real(c_float) :: file_environment_strength = 0.0_c_float
        integer :: file_environment_mode = ENVIRONMENT_ADD
        real(c_float) :: base_color(4) = 1.0_c_float   ! rot, grün, blau, Deckkraft
        ! Metall, Rauheit, Normalenmodus (0 keine, 1 eigene, 2 prozedural mit AO/Emission), Ausstanzschwelle
        real(c_float) :: surface(4) = [0.0_c_float, 0.5_c_float, 0.0_c_float, 0.0_c_float]
        real(c_float) :: emissive(3) = 0.0_c_float
        ! Stärke der Verdeckung aus der Oberflächenkarte (R), 1 lässt sie, wie sie ist.
        real(c_float) :: occlusion_strength = 1.0_c_float
        ! Verdeckung aus einer glTF occlusionTexture: Die gebundene Oberflächenkarte trägt R aus der Datei (ORM,
        ! beim Laden gemischt, abgeleitet oder synthetisch). Nur dann liest der Shader R als Verdeckung
        ! (material.mirror.z). file_surface_ao: die Bindung ohne Tausch (Datei, gemischt, abgeleitet, synthetisch,
        ! surface_of) trägt sie wirklich; Laden und refresh_generated setzen es, das Zurücksetzen eines Tauschs liest es.
        ! synthetic_surface: texture_ids(3) hält die synthetische Karte (keine Oberflächenkarte in der Datei); sie gibt
        ! den Platz für eine später eingeschaltete abgeleitete Oberfläche frei (wants_derived).
        logical :: surface_ao = .false.
        logical :: file_surface_ao = .false.
        logical :: synthetic_surface = .false.
        ! Wiegen im Wind dieses Teils (Knoten wind am Eckpunkt-Ausgang des Materials,
        ! set-model-sway); 0 steht still. Die Form der Biegung folgt dem Weg (aufgestellt: Baum, Bewuchs: Halm).
        real(c_float) :: sway = 0.0_c_float
        ! Was die Datei sagt, bevor ein Skript einen Setzer je Teil anwendet; daran setzt das Zurücksetzen an.
        real(c_float) :: file_base_color(4) = 1.0_c_float
        real(c_float) :: file_surface(4) = [0.0_c_float, 0.5_c_float, 0.0_c_float, 0.0_c_float]
        real(c_float) :: file_emissive(3) = 0.0_c_float
        real(c_float) :: file_occlusion_strength = 1.0_c_float
        real(c_float) :: file_normal_scale = 1.0_c_float
        real(c_float) :: file_scatter(4) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float]
        real(c_float) :: file_coat(4) = 0.0_c_float
        real(c_float) :: file_sheen(4) = 0.0_c_float
        ! Mehr als das Grundmodell (siehe source_part): Farbe und Stärke der Streuung unter der Oberfläche; Stärke
        ! und Rauheit des Klarlacks, dahinter Stärke und Drehung des gerichteten Glanzes; Farbe des Samtglanzes.
        real(c_float) :: scatter(4) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float]
        real(c_float) :: coat(4) = 0.0_c_float
        ! sheen(4): Lichtkartenrelief, plus 2 bei Höhenverdeckung (set_lightmap_relief).
        real(c_float) :: sheen(4) = 0.0_c_float
        ! Glanzanteil des Nichtmetalls: Farbe (rot, grün, blau) und Faktor von 0 bis 1 (siehe source_part); alles 1
        ! sind die üblichen 4 %. Dahinter, was die Datei sagt, bevor ein Skript es ändert (set_specular).
        ! Fünfter Wert transportiert unlit (0/1); im Shader steht er in environment.z.
        ! Der sechste Wert ist das Diffusmodell des Teils (set_model_diffuse; -1: das der Welt). Er kommt nicht aus
        ! der Datei: Freigeben und Asset-Neuladen setzen ihn auf -1 zurück.
        real(c_float) :: specular(6) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float, -1.0_c_float]
        real(c_float) :: file_specular(4) = 1.0_c_float
        logical :: file_unlit = .false.
        real(c_float) :: uv_scroll(2) = 0.0_c_float   ! Verschiebung der Texturkoordinaten je Sekunde
        real(c_float) :: file_uv_scroll(2) = 0.0_c_float
        ! UV-Programme der Karten: der Vierer UvDraw.maps für den Fragment-Shader (uv_program_rules%describe:
        ! Plätze der Fragmentprogramme je Karte, Maske der Uhren), dahinter UvDraw.vertices (Plätze der
        ! Eckpunktprogramme); alles null ohne Programm. Steht beim Laden fest.
        integer(c_int32_t) :: uv_program(UV_PART_WORDS) = 0
        ! Wort 9 für den Schatten (Platz des Programms der Maske, uv_program_rules%describe), 0 ohne; der
        ! Schatten liest sonst dieselben Wörter wie das Bild. Steht beim Laden fest wie uv_program.
        integer(c_int32_t) :: shadow_word = 0
        integer(c_int32_t), allocatable :: built_params(:)
        logical :: transparent = .false.               ! braucht Blending (Deckkraft unter 1 oder Bild mit Alpha)
        ! Mischart „addieren“: Farbe mal Deckkraft kommt zum Bild dazu, ohne Beleuchtung. Ein solcher Teil ist
        ! immer auch transparent (kein Schatten, keine Tiefe, im Durchgang des Durchsichtigen).
        logical :: additive = .false.
        ! Zielmischung: 0 die übliche, 1 Produkt, 2 doppeltes Produkt, 3 alphaabhängige Summe, 4 Screen.
        integer :: destination_blend = 0
        ! Wie die Datei den Teil mischt (transparent, additive), bevor ein Skript es ändert (set_blend).
        logical :: file_transparent = .false., file_additive = .false.
        ! Schwelle zum Ausstanzen aus der Datei: surface(4), solange das Skript den Teil nicht anders mischt.
        real(c_float) :: file_cutoff = 0.0_c_float
        character(len=:), allocatable :: material     ! Name des Materials; leer, wenn es keinen hat
        ! Mitte des Quaders um die Eckpunkte des Teils, im Raum seiner Matrix (Modell, Knoten oder Haut): Danach
        ! ordnet die Engine Durchsichtiges von hinten nach vorn.
        real(c_float) :: center(3) = 0.0_c_float
        ! Bei bewegten Modellen: Stelle (ab 0) unter den Matrizen eines Exemplars, die für den Teil gilt: die seines
        ! Knotens oder, mit skinned, die erste Gelenkmatrix seiner Haut. -1 bei starren Modellen.
        integer :: matrix_offset = -1
        logical :: skinned = .false.
        ! Bei Modellen mit Verformungen: wie viele Matrizen hinter der des Teils die Gewichte stehen.
        integer :: weights_offset = 0
        real(c_float) :: normal_scale = 1.0_c_float
        type(c_ptr) :: specular_texture = c_null_ptr, specular_color_texture = c_null_ptr
        logical :: specular_mapped = .false., specular_color_mapped = .false.
        ! Abhängigkeitskarte: Karte und Sampler für `sample 0` der UV-Programme; nur an Teilen, deren Programme sie
        ! lesen (describe_programs), sonst leer. Steht beim Laden fest; ihre Nummer im Textur-Cache ist texture_ids(9).
        type(dependent_draw) :: dependent
        ! Die aufgelösten Würfel der Programmkarten 3 und 4 (Pfad und Farbraum), für den Wechsel je Entity.
        type(cube_map_source) :: cube_map(2)
        ! Nummern im Textur-Cache: Farbe, Normale, Oberfläche, Licht, Umgebung, Glanzstärke, Glanzfarbe, Emission,
        ! Abhängigkeitskarte, Programmkarten 1 und 2, Würfel; 0: keine eigene. Die vollständige Liste hält
        ! Modelltexturen bis zur letzten Nutzung geladen.
        type(c_ptr) :: emissive_texture = c_null_ptr
        logical :: emissive_mapped = .false.
        type(built_image), allocatable :: built_images(:)
        ! Umgebung aus set_model_environment: Halte-ID der gezeigten und der Umgebung der Materialdatei, deren
        ! angenommener Inhalt (nur im Entwicklungsmodus). Ein Skript überdeckt nur die gezeigte.
        integer :: environment_id = 0, environment_file_id = 0
        type(built_image), allocatable :: environment_built(:)
        type(source_list) :: mix_inputs,mix_watch
        integer :: file_height_encoding=HEIGHT_R8
        logical :: file_height_wrap=.true.
        type(image_source) :: file_height_input,file_height_watch
        character(:), allocatable :: workspace_height_path
        integer(int64) :: workspace_height_signature=0
        integer :: texture_ids(12) = 0
        ! Mittlere Farbe einer vom Skript getauschten Farbtextur (set_texture) und ob ein Tausch gilt: Ohne Grafik
        ! (--headless) sind alle Texturen c_null_ptr, mean_color fände nichts; dann gilt diese gemerkte Farbe
        ! (engine_light%stamp_entity), sonst die über die Adresse. Mit Grafik unbenutzt.
        real(c_float) :: texture_swap_mean(3) = 1.0_c_float
        logical :: texture_swapped = .false.
        ! Erzeugte Karten halten eigene Cacheplätze; die Karten der Datei bleiben unangetastet.
        integer :: derived_ids(2) = 0
        type(c_ptr) :: file_normal = c_null_ptr, file_surface_map = c_null_ptr
        ! Die abgeleiteten Karten, solange derived_ids gilt: Das Zurücksetzen eines Tauschs bindet sie wieder
        ! (surface_of, normal_of), nicht die Karten der Datei davor.
        type(c_ptr) :: derived_surface = c_null_ptr, derived_normal = c_null_ptr
        ! Das Eigenleuchten der Datei: model_set_map (Werkzeug, Vorschau des Materialeditors) nimmt ein Bild zurück.
        type(c_ptr) :: file_emissive_texture = c_null_ptr
        logical :: file_emissive_mapped = .false.
        real(c_float) :: file_surface_values(3) = 0.0_c_float
        ! Karten, die das Werkzeug model_set_part_map gesetzt hat (Nummern im Textur-Cache, 0: die Datei gilt), je
        ! Kanal wie file_maps (PART_MAP_COLOR bis PART_MAP_EMISSION). Sie halten ihre Texturen über die Markierung von
        ! release_unused_textures; Ersetzen und Zurückstellen geben die alte Bindung frei.
        integer :: map_ids(PART_MAPS) = 0
    end type model_part

    type :: model
        type(gpu_mesh) :: mesh
        ! Netz aus dem Skript (api_meshes.f90): Fassung der Bearbeitung; 0 nach jedem Bauen (Laden, Neuladen,
        ! Neuaufbau), daran erkennt die Engine-Schicht, dass ihre CPU-Kopie nicht mehr zu diesem Netz gehört.
        integer :: edit_serial = 0
        type(source_model), allocatable :: bake_geometry ! Nur erzeugte Modelle mit Lichtkarten.
        type(model_part), allocatable :: parts(:)
        ! Radius einer Kugel um den Ursprung des Modells, die alle Eckpunkte enthält; für die Sichtbarkeitsprüfung.
        ! Hüllkugel im Raum des Modells: Mittelpunkt und Radius.
        real(c_float) :: center(3) = 0.0_c_float
        real(c_float) :: bound = 0.0_c_float
        ! Hüllquader im Raum des Modells (kleinste und größte Koordinaten der Eckpunkte), für die Prüfung auf
        ! Verdeckung: Für lange Häuser ist die Kugel als Prüfkörper viel zu groß. Bei bewegten Modellen der Würfel um
        ! ihre Kugel, weil die Eckpunkte mit der Pose wandern.
        real(c_float) :: low(3) = 0.0_c_float, high(3) = 0.0_c_float
        logical :: has_transparent_part = .false.
        ! Schablonenmasken (set-model-stencil-volume/-gate): Maske, deren Volumen die Teile dieses Modells
        ! aufbauen, und Maske, gegen die seine Teile gezeichnet werden (0: keine). Eine Modellregel wie die übrigen
        ! Materialeinstellungen: Freigeben nimmt sie zurück, ein Neubau behält sie (renew), die Stufen übernehmen sie
        ! (dress).
        integer :: stencil_volume = 0
        integer :: stencil_gate = 0
        ! Nur bei bewegten Modellen: Knoten und Bewegungsabläufe.
        type(rig), allocatable :: skeleton
        integer :: pose_size = 0                       ! Matrizen je Exemplar: Knoten und Gelenke aller Häute
        ! Nur bei bewegten Modellen: je Knoten mit starren Teilen der Quader um deren Eckpunkte (im Raum des Knotens).
        type(node_box_set) :: node_boxes
        ! Nur bei starren Modellen: Eckpunkte (3, Anzahl) und Dreiecke (je drei Nummern ab 0) im Hauptspeicher, für
        ! Körper, die gegen das Netz selbst kollidieren.
        type(prepared_mesh_tree), allocatable :: collision_tree
        real(c_float), allocatable :: collision_points(:, :)
        integer(c_int32_t), allocatable :: collision_indices(:)
    contains
        procedure :: collision_parts
    end type model

    ! Woher ein geladenes Modell kam: sein Name im Cache, die Kennzahl des Inhalts seiner Datei beim Laden, und ob
    ! statt seiner der Ersatzwürfel steht.
    type :: height_watch
        character(:), allocatable :: model, material
        type(image_source) :: file
    end type

    type :: loaded_source
        character(len=:), allocatable :: path
        logical :: decided = .false., input_changed = .false., edited_image_reported=.false.
        integer :: geometry_generation = 0
        integer(int64) :: signature = -1
        logical :: fallback = .false.
        ! Aus dem Skript (offer_model) statt aus einer Datei: Neuladen rührt es nicht an.
        logical :: made = .false.
        ! Zuletzt gemeldeter Grund, aus dem der Bau scheiterte, und die Kennzahl der Datei dabei.
        character(len=:), allocatable :: failure
        integer(int64) :: failure_signature = -1
        integer :: triangles = 0                       ! gezeichnete Dreiecke aller Teile
        ! Automatische Detailstufen eines feinen Modells: wie viele es hat und auf welchen Plätzen sie stehen.
        integer :: lod_count = 0
        integer :: lods(DETAIL_LEVELS) = 0
        ! Bei einer Stufe: der Platz ihres feinen Modells (0: keine Stufe), ihre Nummer, ihr Fehler in Einheiten des
        ! Modells und je Teil der vereinfachte Bereich der Indizes (für Teile, die ausgestanzt oder durchsichtig
        ! sind, zeigt die Stufe stattdessen den feinen Bereich, siehe dress).
        integer :: owner = 0
        integer :: level = 0
        real(c_float) :: error = 0.0_c_float
        integer, allocatable :: coarse_first(:), coarse_count(:)
    end type loaded_source

    ! Was build über eine Stufe weitergibt: je Teil ihr Bereich im gemeinsamen Indexbuffer und ihr Fehler.
    type :: built_level
        integer, allocatable :: first(:), count(:)
        real(c_float) :: error = 0.0_c_float
    end type built_level

    ! Physikuntergrund: Materialname vor Modellpfad; -1 lässt den Körper gelten.
    type :: surface_rule
        integer :: surface = -1
    end type surface_rule

    ! Vollständige Einstellungen: Materialname vor Modellpfad vor globaler Vorgabe.
    type :: derived_rule
        type(derived_options) :: options
    end type derived_rule


    ! Lädt jede Datei höchstens einmal. Ist eine Datei nicht ladbar, gibt es einmal eine Meldung und danach
    ! einen Würfel mit Schachbrett als Ersatz, damit die Stelle im Bild auffällt.
    type :: model_cache
        private
        type(height_watch), allocatable :: height_watches(:)
        type(height_registry), public :: heights
        ! Parallax: Regeln, die Höhen auf der Grafikkarte, der Stand, aus dem die Teile bestimmt sind (Zähler der
        ! Höhenregeln, des Höhenvorrats, der Parallaxregeln und der gebauten oder geräumten Modelle), und wie viele
        ! Teile POM haben (mit Gerät: mit hochgeladener Höhe).
        type(parallax_registry), public :: parallax
        type(height_texture_cache), public :: height_gpu
        integer :: built = 0
        integer :: parallax_stamp(4) = -1
        integer, public :: parallax_parts = 0
        ! UV-Programme und ihre Regeln je Modell, Material und Karte.
        type(model_map_samplers), public :: map_samplers
        type(uv_program_registry), public :: uv_programs
        type(c_ptr) :: device = c_null_ptr
        ! Pfadschalter bleiben über Weltleeren, Freigeben und Neuladen erhalten.
        type(model_rule_set) :: path_rules
        type(string_map) :: index_by_path
        ! Pfade, deren Regeln auch am geladenen Modell angenommen werden (Entwicklungsmodus, bis zum Neuaufbau).
        type(string_map) :: live_rules
        type(model), allocatable :: loaded(:)
        integer, public :: open_index = 0
        logical, public :: round_active = .false.
        integer :: restarted = 0, rule_slot = 0, round_changed = 0
        character(len=:), allocatable :: open_message
        integer :: open_triangles = 0
        real(real64) :: open_seconds = 0.0_real64
        type(model) :: candidate
        type(built_level), allocatable :: open_levels(:)
        integer(int64) :: open_signature = 0
        logical :: open_made = .false., round_used = .false.
        type(clip_edit_report), allocatable :: open_edits
        integer :: open_programs = 0
        type(loaded_source), allocatable :: sources(:)
        type(gpu_mesh) :: cube
        integer :: loaded_count = 0
        integer :: requests = 0
        integer :: cache_hits = 0
        integer :: fallbacks = 0
        ! Wie oft das Hauptprogramm eine Modelldatei selbst lesen musste, weil der Hintergrund sie nicht bereit hatte.
        integer :: sync_reads = 0
        ! Gesamte Wandzeit der Hüllrechnung dieses Caches, einschließlich ihrer Vorbereitung.
        real(real64) :: bound_seconds = 0.0_real64
        ! Freigegebene Plätze, die das nächste neue Modell belegt; so bleiben die Nummern klein.
        integer, allocatable :: free(:)
        integer :: free_count = 0
        ! Modelle, die jemand festhält (hold), nach Pfad: der Zähler dazu. Nur Modelle, deren Pfad hier je stand,
        ! werden freigegeben, wenn niemand sie mehr braucht; alle anderen bleiben, bis das Programm endet.
        type(string_map) :: pin_by_path
        integer, allocatable :: pins(:)
        integer :: pin_count = 0
        ! Wünsche nach automatischen Detailstufen, nach Pfad: WISH_*; ob für den Pfad eine Stufe von Hand gemerkt
        ! ist (dann entsteht nie eine automatische); eine eigene Schwelle in Bildpunkten (0: die allgemeine).
        type(string_map) :: wish_by_path
        integer, allocatable :: wishes(:)
        logical, allocatable :: wish_manual(:)
        real(c_float), allocatable :: wish_tolerance(:)
        integer :: wish_count = 0
        logical :: wish_default = .false.
        type(derived_options) :: derived_default
        type(derived_rule), allocatable :: derived_rules(:)
        type(model_rule_index) :: derived_index
        type(surface_rule), allocatable :: surface_rules(:)
        type(model_rule_index) :: surface_index
        ! Ablaufquellen (Animationsbibliotheken) je Modellpfad und der Vorrat der einmal gelesenen Gerüste.
        type(clip_library_cache), public :: clip_sources
    contains
        procedure :: height_for
        procedure :: refresh_parallax
        procedure :: derived_height
        procedure :: set_surface
        procedure :: surface_for
        procedure :: set_derived
        procedure, private :: derived_for
        procedure :: set_full_materials
        procedure :: set_tangent_handedness
        procedure :: set_skin_normals
        procedure :: set_keep_nodes
        procedure :: set_source_normals
        procedure :: set_skin_weights
        procedure :: set_material_uvs
        procedure :: set_uv_inputs
        procedure :: set_uv_input_mode
        procedure :: set_wish
        procedure :: set_manual
        procedure :: set_default
        procedure :: wants_lods
        procedure :: tolerance_of
        procedure :: detail_count
        procedure :: detail_slot
        procedure :: detail_error
        procedure :: owner_of
        procedure :: level_of
        procedure :: path_of
        procedure :: geometry_generation_of
        procedure :: triangles_of
        procedure :: follow
        procedure :: hold
        procedure :: drop
        procedure :: abandoned
        procedure :: release_unused
        procedure :: prune_clip_sets
        procedure :: release_unused_textures
        procedure :: is_loaded
        procedure :: resident_count
        procedure :: init
        procedure :: get
        procedure :: sync_read_count
        procedure :: has
        procedure :: valid
        procedure :: index_of
        procedure :: reload_changed
        procedure :: rebuild
        procedure :: rules_live
        procedure :: set_rules_live
        procedure :: item
        procedure :: edit_refusal
        procedure :: edit_allowed
        procedure :: load_edit_geometry
        procedure :: mark_edited
        procedure :: edit_serial_of
        procedure :: set_edit_hull
        procedure :: set_edit_points
        procedure :: set_edit_triangles
        procedure :: set_edit_extras
        procedure :: open_model, close_model, round_begin, round_end, due, decide, rules_deferred
        procedure :: material_file_height, extra_images_touched, environment_due
        procedure :: loaded_model, material_model
        procedure :: count => model_count
        procedure :: report
        procedure :: destroy
    end type model_cache

    ! Ein angebotenes Modell und sein Name (siehe offer_model).
    logical, save :: offered_details=.false.
    type(source_model), allocatable :: offered
    integer, save :: next_edit_serial = 0
    character(len=:), allocatable :: offered_path
    ! F6 (reload_changed): Die ersten RELOAD_EXAMPLES neu gelesenen Modelle eines Neuladens stehen einzeln mit ihren
    ! neuen Netzmaßen in der Ausgabe, die übrigen zählt build hier und reload_changed meldet sie in einer Zeile (sonst
    ! druckte eine geänderte Szene mit 165 Teilen je F6 165 Zeilen).
    integer, parameter :: RELOAD_EXAMPLES = 3
    integer, save :: reload_shown = 0, reload_more = 0
    integer(int64), save :: reload_more_triangles = 0
    real(real64), save :: reload_more_seconds = 0.0_real64

    ! Neuladen, Kandidatenmodell und Neubau eines geladenen Modells (src/assets/models_reload.f90).
    interface
        module subroutine round_begin(self, texture_files)
            class(model_cache), intent(inout) :: self
            type(texture_cache), intent(inout) :: texture_files
        end subroutine round_begin

        module subroutine decide(self, path)
            class(model_cache), intent(inout) :: self
            character(len=*), intent(in) :: path
        end subroutine decide

        module logical function rules_deferred(self, path)
            class(model_cache), intent(in) :: self
            character(len=*), intent(in) :: path
        end function rules_deferred

        module logical function due(self, path, texture_files)
            class(model_cache), intent(inout) :: self
            character(len=*), intent(in) :: path
            type(texture_cache), intent(inout) :: texture_files
        end function due

        module subroutine reload_changed(self, texture_files, changed)
            class(model_cache), intent(inout) :: self
            type(texture_cache), intent(inout) :: texture_files
            integer, intent(out) :: changed
        end subroutine reload_changed

        module function rebuild(self, path, texture_files, ok) result(rebuilt)
            class(model_cache), intent(inout) :: self
            character(len=*), intent(in) :: path
            type(texture_cache), intent(inout) :: texture_files
            logical, intent(out) :: ok
            logical :: rebuilt
        end function rebuild

        module subroutine note_failure(source, signature, error)
            type(loaded_source), intent(inout) :: source
            integer(int64), intent(in) :: signature
            character(len=*), intent(in) :: error
        end subroutine note_failure

        module logical function open_model(self, path, building, texture_files, reported) result(ok)
            class(model_cache), intent(inout) :: self
            character(len=*), intent(in) :: path
            logical, intent(in) :: building
            type(texture_cache), intent(inout) :: texture_files
            logical, optional, intent(out) :: reported
        end function open_model

        module subroutine close_model(self, keep)
            class(model_cache), intent(inout) :: self
            logical, intent(in) :: keep
        end subroutine close_model

        module subroutine round_end(self, texture_files)
            class(model_cache), intent(inout) :: self
            type(texture_cache), intent(inout) :: texture_files
        end subroutine round_end
    end interface


contains

    ! Erweitert den Quader des Knotens node um die Punkte points (3, n; im Raum des Knotens); gibt es ihn nicht,
    ! entsteht er aus ihnen.
    pure subroutine node_box_include(self, node, points)
        class(node_box_set), intent(inout) :: self
        integer, intent(in) :: node
        real(c_float), intent(in) :: points(:, :)

        integer :: box

        if (size(points, 2) == 0) return
        box = self%find(node)
        if (box == 0) then
            call self%place(node, minval(points, dim=2), maxval(points, dim=2))
        else
            self%low(:, box) = min(self%low(:, box), minval(points, dim=2))
            self%high(:, box) = max(self%high(:, box), maxval(points, dim=2))
        end if
    end subroutine node_box_include

    ! Setzt den Quader des Knotens node auf low bis high (im Raum des Knotens); legt ihn an, wenn es ihn nicht gibt.
    pure subroutine node_box_place(self, node, low, high)
        class(node_box_set), intent(inout) :: self
        integer, intent(in) :: node
        real(c_float), intent(in) :: low(3), high(3)

        integer, allocatable :: more_node(:)
        real(c_float), allocatable :: more_low(:, :), more_high(:, :)
        integer :: box

        box = self%find(node)
        if (box == 0) then
            if (.not. allocated(self%node)) allocate (self%node(4), self%low(3, 4), self%high(3, 4))
            if (self%count == size(self%node)) then
                allocate (more_node(2 * self%count), more_low(3, 2 * self%count), more_high(3, 2 * self%count))
                more_node(:self%count) = self%node(:self%count)
                more_low(:, :self%count) = self%low(:, :self%count)
                more_high(:, :self%count) = self%high(:, :self%count)
                call move_alloc(more_node, self%node)
                call move_alloc(more_low, self%low)
                call move_alloc(more_high, self%high)
            end if
            self%count = self%count + 1
            box = self%count
            self%node(box) = node
        end if
        self%low(:, box) = low
        self%high(:, box) = high
    end subroutine node_box_place

    ! Die Nummer des Quaders am Knoten node, 0 für keinen.
    pure function node_box_find(self, node) result(box)
        class(node_box_set), intent(in) :: self
        integer, intent(in) :: node
        integer :: box

        do box = 1, self%count
            if (self%node(box) == node) return
        end do
        box = 0
    end function node_box_find

    ! Nur vollständig passende Materialbereiche liefern Herkunft. Gelände kürzt die Kollisionsindizes
    ! um die Schürze, während sein Zeichenbereich größer bleibt: Dort ist der Teil unbekannt.
    pure function collision_parts(self) result(parts)
        class(model), intent(in) :: self
        integer(c_int32_t), allocatable :: parts(:)
        integer :: total, k, first, count

        allocate (parts(0))
        if (.not. allocated(self%collision_indices)) return
        if (.not. allocated(self%parts)) return
        if (size(self%parts) == 0) return
        total = size(self%collision_indices)
        if (total == 0 .or. modulo(total, 3) /= 0) return
        ! Vor jeder Bereichsrechnung prüfen; count <= total-first vermeidet auch Integer-Überlauf.
        do k = 1, size(self%parts)
            first = self%parts(k)%first_index
            count = self%parts(k)%index_count
            if (.not. allocated(self%parts(k)%material)) return
            if (first < 0 .or. first > total .or. count < 0) return
            if (count > total - first) return
            if (modulo(first, 3) /= 0 .or. modulo(count, 3) /= 0) return
        end do
        deallocate (parts)
        allocate (parts(total / 3))
        parts = 0_c_int32_t
        do k = 1, size(self%parts)
            first = self%parts(k)%first_index / 3
            count = self%parts(k)%index_count / 3
            if (any(parts(first + 1:first + count) /= 0)) exit
            parts(first + 1:first + count) = int(k, c_int32_t)
        end do
        ! Auch Lücken oder Überlappungen bedeuten unbekannte Herkunft, kein teilweise geratenes Material.
        if (k <= size(self%parts) .or. any(parts == 0)) then
            deallocate (parts)
            allocate (parts(0))
        end if
    end function collision_parts

    ! Gilt vor/nach Laden; die Dateivorgabe gehört dem Teil, Regeln überstimmen sie ohne Netzarbeit.
    function height_for(self,path,material,file_height) result(p)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path,material
        type(height_assignment), optional, intent(in) :: file_height
        type(height_assignment) :: p
        logical :: found,enabled
        call self%heights%get(path,material,p,found,enabled)
        if(found) then
            if(.not.enabled) p=height_assignment()
        else if(present(file_height)) then
            p=file_height
        end if
    end function

    ! Alle ausdrücklichen Dateihöhen vor dem ersten GPU-Upload prüfen; Fehler rollt den ganzen Satz zurück.
    ! Parallax: bestimmt je Teil aller geladenen Modelle (auch ihrer automatischen Stufen) den wirksamen Stand
    ! neu, sobald sich Höhenregeln, Höhenvorrat, Parallaxregeln oder die Modelle geändert haben; sonst kostet der
    ! Aufruf einen Vergleich. Lädt die Höhen hoch, die POM braucht, und gibt die übrigen frei. Je Teil steht ein
    ! Grund, warum ein gewünschtes POM entfällt, einmal im Terminal (nur am feinen Modell).
    subroutine refresh_parallax(self)
        class(model_cache), intent(inout) :: self
        integer :: stamp(4), i, k, fine, reason
        type(height_assignment) :: p
        type(height_parallax_settings) :: settings
        logical :: found, enabled
        character(len=:), allocatable :: path, material, error
        type(c_ptr) :: texture
        character(len=*), parameter :: REASONS(9) = [character(len=60) :: &
            'keine Höhe mit Hub über 0', 'Hub über 0,10 m', 'Höhe ohne Wiederholung (wrap false)', &
            'durchsichtig, addierend oder ausgestanzt', 'unbeleuchtet', 'Haut oder Verformungen', &
            'eigene UV je Karte, UV-Programm', 'Höhe nicht auf der Grafikkarte: ', &
            'abhängige Abtastung (sample 0) am selben Platz']

        stamp = [self%heights%changes, self%heights%maps%changes(), self%parallax%changes, self%built]
        if (all(stamp == self%parallax_stamp)) return
        self%parallax_stamp = stamp
        ! Ohne Höhe und ohne Parallaxregel gibt es kein POM und nichts zu melden: Spiele, die Parallax nicht nutzen,
        ! zahlen auch für häufige Materialänderungen (follow) nichts.
        if (self%heights%maps%count() == 0 .and. self%parallax%changes == 0 .and. self%parallax_parts == 0 &
            .and. self%height_gpu%count == 0) return
        self%parallax_parts = 0
        call self%height_gpu%begin_use()
        do i = 1, self%loaded_count
            if (.not. allocated(self%sources(i)%path)) cycle
            if (.not. allocated(self%loaded(i)%parts)) cycle
            fine = i
            if (self%sources(i)%owner > 0) fine = self%sources(i)%owner
            path = self%sources(fine)%path
            do k = 1, size(self%loaded(i)%parts)
                associate (part => self%loaded(i)%parts(k))
                    part%parallax = parallax_draw()
                    material = ''
                    if (allocated(part%material)) material = part%material
                    call self%parallax%get(path, material, settings, found, enabled)
                    if (.not. found) then
                        enabled = part%file_height%id > 0 .and. part%file_height%scale > 0.0_c_float
                        settings = part%file_parallax_settings
                    end if
                    reason = 0
                    error = ''
                    if (enabled) then
                        p = self%height_for(path, material, part%file_height)
                        if (part%texture_ids(9) /= 0) then
                            ! POM und sample 0 teilen sich den Abhängigkeitsplatz und schließen sich je Teil aus;
                            ! die abhängige Abtastung bleibt, POM entfällt (mit oder ohne Höhe).
                            reason = 9
                        else if (self%heights%maps%resolve(p%id) == 0 .or. .not. (p%scale > 0.0_c_float)) then
                            reason = 1
                        else if (p%scale > MAX_PARALLAX_DEPTH) then
                            reason = 2
                        else if (.not. self%heights%maps%wraps(p%id)) then
                            reason = 3
                        else if (part%transparent .or. part%additive .or. part%surface(4) /= 0.0_c_float) then
                            reason = 4
                        else if (part%specular(5) > 0.5_c_float) then
                            reason = 5
                        else if (part%skinned .or. self%loaded(i)%mesh%morph_count > 0) then
                            reason = 6
                        else if (self%loaded(i)%mesh%uv_maps .or. any(part%uv_program(1:3) /= 0) &
                                 .or. part%uv_program(UV_PART_COLOR) /= 0) then
                            reason = 7
                        end if
                        if (reason == 0) then
                            texture = self%height_gpu%get(self%device, self%heights%maps, p%id, error)
                            if (len(error) > 0) reason = 8
                        end if
                        if (reason == 0) then
                            part%parallax%height = texture
                            part%parallax%values = [p%scale, p%midlevel, real(settings%min_steps, c_float), &
                                real(settings%max_steps, c_float), settings%fade_start, settings%fade_end, &
                                0.0_c_float, 0.0_c_float, p%uv_scale, p%uv_offset]
                            if (self%sources(i)%owner == 0) self%parallax_parts = self%parallax_parts + 1
                        end if
                    end if
                    if (reason /= part%parallax_said .and. self%sources(i)%owner == 0) then
                        if (reason > 0) print '(6a)', 'Parallax: ', path, ', Material „', material, '“ ohne POM: ', &
                            trim(REASONS(reason)) // error
                    end if
                    part%parallax_said = reason
                end associate
            end do
        end do
        call self%height_gpu%finish_use(self%device)
    end subroutine refresh_parallax

    subroutine prepare_file_heights(self,parsed,old_slot,parameters,inputs,error)
        integer, intent(in) :: old_slot
        type(image_source), allocatable, intent(out) :: inputs(:)
        class(model_cache), intent(inout) :: self
        type(source_model), intent(in) :: parsed
        type(height_assignment), allocatable, intent(out) :: parameters(:)
        character(len=:), allocatable, intent(out) :: error
        type(height_data) :: data
        integer :: k,old,status
        error=''
        do k=1,size(parsed%parts)
            if(allocated(parsed%parts(k)%height_path)) exit
        end do
        if(k>size(parsed%parts)) return
        allocate(parameters(size(parsed%parts)),inputs(size(parsed%parts)),stat=status)
        if(status/=0) then
            error='Höhe: Speicher für Materialzuweisungen nicht verfügbar.'
            return
        end if
        do k=1,size(parsed%parts)
            associate(source=>parsed%parts(k))
                if(.not.allocated(source%height_path)) cycle
                parameters(k)=source%height_parameters
                if(.not.allocated(source%height_bytes).and.observing_images()) then
                    old=0
                    if(old_slot>0) then
                        if(k<=size(self%loaded(old_slot)%parts)) old=self%loaded(old_slot)%parts(k)%file_height%id
                    end if
                    parameters(k)%id=self%heights%maps%material_file(source%height_path,old,inputs(k), &
                        source%height_encoding,source%height_wrap)
                    if(old>0.and.parameters(k)%id==old) inputs(k)=self%loaded(old_slot)%parts(k)%file_height_input
                    if(parameters(k)%id<1) error='Höhendatei abgelehnt: '//source%height_path
                else
                    if(allocated(source%height_bytes)) then
                        call height_from_png(source%height_bytes,source%height_path,source%height_encoding, &
                            source%height_wrap,data,error)
                    else
                        call height_from_file(source%height_path,source%height_encoding,source%height_wrap,data,error)
                    end if
                    if(error=='') parameters(k)%id=self%heights%maps%publish(data,error)
                end if
                if(error/='') return
                if(.not.self%heights%maps%retain(parameters(k)%id)) then
                    error='Höhenhalter nicht verfügbar'
                    parameters(k)%id=0
                    return
                end if
                if(.not.image_round.or..not.allocated(inputs(k)%path)) call self%heights%maps%remove(parameters(k)%id)
            end associate
        end do
    end subroutine

    logical function file_heights_changed(pool,item) result(changed)
        type(height_pool), intent(inout) :: pool
        type(model), intent(in) :: item
        type(image_source) :: observed
        integer :: k,id
        changed=.false.
        if(.not.allocated(item%parts)) return
        do k=1,size(item%parts)
            associate(part=>item%parts(k))
                if(allocated(part%workspace_height_path)) then
                    if(file_signature(part%workspace_height_path)/=part%workspace_height_signature) changed=.true.
                    cycle
                end if
                if(.not.allocated(part%file_height_input%path)) cycle
                if(.not.compared_source(part%file_height_input)) cycle
                ! Der Arbeitsbereich kann erst nach dem Modell geöffnet worden sein.
                if(.not.observing_images()) then
                    changed=.true.
                    return
                end if
                id=pool%material_file(part%file_height_input%path,part%file_height%id,observed, &
                    part%file_height_encoding,part%file_height_wrap)
                if(id>0.and.id/=part%file_height%id) changed=.true.
            end associate
        end do
    end function

    subroutine release_file_heights(self,item)
        class(model_cache), intent(inout) :: self
        type(model), intent(inout) :: item
        integer :: k
        if(.not.allocated(item%parts)) return
        do k=1,size(item%parts)
            call self%heights%maps%drop(item%parts(k)%file_height%id)
            item%parts(k)%file_height=height_assignment()
        end do
    end subroutine

    ! Explizite Ableitung unabhängig davon, ob bereits Normalen-/Oberflächenkarten vorhanden sind.
    function derived_height(self,path,material,error) result(data)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path,material
        character(len=:), allocatable, intent(out) :: error
        type(height_data) :: data
        type(source_model) :: parsed
        type(decoded_image) :: image
        type(derived_options) :: selected
        integer(c_int8_t), allocatable :: pixels(:,:,:)
        real(c_float), allocatable :: field(:,:)
        integer :: k,chosen,slot
        error='Höhe: explizite Ableitungsregel oder eindeutiges Material fehlt.'
        selected=self%derived_for(path,material)
        if(.not.(selected%normal.or.selected%surface.or.selected%lightmap_occlusion)) return
        if (self%index_by_path%find(path,slot)) then
            if (.not. file_is_built(self,slot)) then
                error = 'Höhe: Modelldatei seit dem Bau geändert.'
                return
            end if
        end if
        if (.not. read_with_rules(self,path,parsed,error)) return
        chosen=0
        do k=1,size(parsed%parts)
            if(.not.allocated(parsed%parts(k)%material)) cycle
            if(parsed%parts(k)%material/=material) cycle
            chosen=k
            exit
        end do
        error='Höhe: Material oder Farbquelle fehlt.'
        if(chosen==0) return
        associate(source=>parsed%parts(chosen))
            if(.not.allocated(source%texture_path)) return
            if(len(source%texture_path)==0) return
            if(allocated(source%texture_bytes)) then
                image=decode_bytes(source%texture_path,source%texture_bytes)
            else if(observing_images()) then
                call begin_images()
                image=decode_file(source%texture_path,snapshot_image)
                call end_images()
            else
                image=decode_file(source%texture_path)
            end if
            if(.not.image%valid()) return
            if(image%width>MAX_HEIGHT_SIDE.or.image%height>MAX_HEIGHT_SIDE) then
                call image%release()
                error='Höhe: Farbquelle größer als 2048.'
                return
            end if
            pixels=reshape(image%rows(:4*image%width,:),[4,image%width,image%height])
            call image%release()
            call derive_scalar_height(pixels,selected,field)
            if(.not.allocated(field)) return
            call height_from_float(field,derived_key(content_name(source%texture_path,source%texture_bytes),selected), &
                selected%wrap,data,error,approximate=.true.)
        end associate
    end function derived_height

    subroutine release_model_mesh(device, item)
        type(c_ptr), intent(in) :: device
        type(model), intent(inout) :: item
        call release_mesh(device, item%mesh)
        if (allocated(item%bake_geometry)) deallocate(item%bake_geometry)
    end subroutine

    ! Bestehender Abschluss für Ladeausgaben; ohne flush bleiben kleine Nachladeportionen gesammelt.
    subroutine report_scene_parts(flush)
        logical, intent(in), optional :: flush
        if (present(flush)) then
            if (flush) call flush_load_messages()
        end if
    end subroutine report_scene_parts

    function init(self, device) result(ok)
        class(model_cache), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical :: ok

        self%device = device
        allocate (self%loaded(16), self%sources(16))
        self%cube = upload_mesh(device, make_cube())
        ok = self%cube%index_count > 0
    end function init

    ! Liefert das Modell zur Datei path (OBJ oder glTF); seine Texturen kommen aus texture_files.
    function get(self, path, texture_files) result(found)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(texture_cache), intent(inout) :: texture_files
        type(model) :: found

        found = self%loaded(self%index_of(path, texture_files))
    end function get

    ! Ob das Modell zu diesem Pfad schon geladen ist.
    function has(self, path) result(loaded)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: loaded

        integer :: index

        loaded = self%index_by_path%find(path, index)
    end function has

    ! Ein geladener Ersatzwürfel ist bereit, aber kein gültiges Kachelprodukt.
    function valid(self,path) result(ok)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: ok
        integer :: index
        ok=.false.
        if(.not.self%index_by_path%find(path,index)) return
        ok=.not.self%sources(index)%fallback
    end function valid

    ! Hält das Modell zu diesem Pfad fest (auch wenn es noch nicht geladen ist): Bis zum passenden drop wird es
    ! nicht freigegeben. Mehrfach halten zählt. Von da an gehört das Modell zu denen, die frei werden können.
    subroutine hold(self, path)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path

        integer, allocatable :: larger(:)
        integer :: found

        if (.not. self%pin_by_path%find(path, found)) then
            if (.not. allocated(self%pins)) allocate (self%pins(256))
            if (self%pin_count == size(self%pins)) then
                allocate (larger(2 * size(self%pins)))
                larger(:self%pin_count) = self%pins(:self%pin_count)
                call move_alloc(larger, self%pins)
            end if
            self%pin_count = self%pin_count + 1
            found = self%pin_count
            self%pins(found) = 0
            call self%pin_by_path%set(path, found)
        end if
        self%pins(found) = self%pins(found) + 1
    end subroutine hold

    subroutine drop(self, path)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path

        integer :: found

        if (self%pin_by_path%find(path, found)) self%pins(found) = max(0, self%pins(found) - 1)
    end subroutine drop

    ! Nur je gehaltene Pfade mit inzwischen null Haltern verfallen. Freies preload ohne hold bleibt erlaubt;
    ! schon geladene Modelle werden weiterhin durch release_unused nach ihren tatsächlichen Benutzern freigegeben.
    function abandoned(self, path) result(unheld)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: unheld

        integer :: pin

        unheld = .false.
        if (self%pin_by_path%find(path, pin)) unheld = self%pins(pin) == 0
    end function abandoned

    ! Ob auf dem Platz index ein Modell steht (Plätze freigegebener Modelle bleiben leer, bis ein neues sie belegt).
    pure function is_loaded(self, index) result(loaded)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        logical :: loaded

        loaded = .false.
        if (index >= 1 .and. index <= self%loaded_count) loaded = allocated(self%sources(index)%path)
    end function is_loaded

    pure function geometry_generation_of(self, index) result(generation)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        integer :: generation

        generation = 0
        if (self%is_loaded(index)) generation = self%sources(index)%geometry_generation
    end function geometry_generation_of

    pure function resident_count(self) result(count)
        class(model_cache), intent(in) :: self
        integer :: count

        count = self%loaded_count - self%free_count
    end function resident_count

    ! Gibt frei, was niemand mehr braucht. used(i) sagt je Modell, ob etwas es benutzt (eine Entity, eine Schicht
    ! Bewuchs); far(i) nennt seine Fernfassung (0: keine): Die Fernfassung eines Modells, das bleibt, bleibt auch.
    ! Frei wird ein Modell nur, wenn sein Pfad je festgehalten wurde (hold) und jetzt niemand ihn hält. Danach
    ! werden die Texturen frei, die kein geladenes Modell mehr braucht. freed zählt die Modelle, freed_textures
    ! die Texturen.
    subroutine release_unused(self, used, far, texture_files, freed, freed_textures)
        class(model_cache), intent(inout) :: self
        logical, intent(inout) :: used(:)
        integer, intent(in) :: far(:)
        type(texture_cache), intent(inout) :: texture_files
        integer, intent(out) :: freed, freed_textures

        integer :: i, pin, limit, owner
        logical :: changed

        freed = 0
        freed_textures = 0
        limit = min(self%loaded_count, size(used), size(far))
        ! Was bleibt, ohne dass etwas es benutzt: nie festgehaltene Modelle und solche, die jemand hält. Über eine
        ! automatische Stufe entscheidet ihr Eigner.
        do i = 1, limit
            if (.not. allocated(self%sources(i)%path)) cycle
            if (self%sources(i)%owner > 0) cycle
            if (used(i)) cycle
            if (.not. self%pin_by_path%find(self%sources(i)%path, pin)) then
                used(i) = .true.
            else if (self%pins(pin) > 0) then
                used(i) = .true.
            end if
        end do
        ! Fernfassungen bleiben mit ihrem nahen Modell, auch über mehrere Stufen. Eine automatische Stufe, die
        ! etwas benutzt, hält ihren Eigner.
        changed = .true.
        do while (changed)
            changed = .false.
            do i = 1, limit
                if (.not. used(i)) cycle
                owner = self%sources(i)%owner
                if (owner >= 1 .and. owner <= limit) then
                    if (.not. used(owner)) then
                        used(owner) = .true.
                        changed = .true.
                    end if
                end if
                if (far(i) < 1 .or. far(i) > limit) cycle
                if (.not. used(far(i))) then
                    used(far(i)) = .true.
                    changed = .true.
                end if
            end do
        end do
        ! Automatische Stufen bleiben und gehen mit ihrem Eigner.
        do i = 1, limit
            if (.not. allocated(self%sources(i)%path)) cycle
            owner = self%sources(i)%owner
            if (owner >= 1 .and. owner <= limit) used(i) = used(owner)
        end do
        do i = 1, limit
            if (.not. allocated(self%sources(i)%path) .or. used(i)) cycle
            if (i == self%open_index) call self%close_model(.false.)
            if (self%sources(i)%owner > 0) then
                ! Die Buffer einer Stufe gehören ihrem Eigner, der in derselben Schleife geht.
                continue
            else if (self%sources(i)%fallback) then
                ! Ersatzmodelle teilen sich das Mesh des Würfels; es bleibt.
                self%fallbacks = self%fallbacks - 1
            else
                call release_file_heights(self,self%loaded(i))
                call release_model_mesh(self%device, self%loaded(i))
            end if
            if (self%sources(i)%owner == 0) call prefetch_forget(self%sources(i)%path)
            call vacate(self, i)
            freed = freed + 1
        end do
        ! Was kein geladenes Modell mehr teilt, geht aus dem Vorrat der Ablaufquellen (je Weltleeren entstünde
        ! sonst ein zugeordneter Satz mehr, den niemand mehr braucht).
        if (freed > 0) call self%prune_clip_sets()
        if (freed == 0) return
        call self%release_unused_textures(texture_files, freed_textures)
    end subroutine release_unused

    ! Gibt die zugeordneten Sätze der Ablaufquellen frei, die kein geladenes Modell mehr teilt. Jeder geteilte
    ! Ablauf trägt die Kennung seines Satzes (clip%shared_set); ein Satz, dessen Kennung kein Gerüst im Vorrat mehr
    ! trägt, wird frei (der gelesene Eintrag der Quelle bleibt, ein erneutes Zuordnen kostet kein Lesen).
    subroutine prune_clip_sets(self)
        class(model_cache), intent(inout), target :: self
        type(model), pointer :: shown

        logical, allocatable :: live(:)
        integer :: i, k, top

        top = self%clip_sources%max_set_id()
        if (top <= 0) return
        allocate (live(top))
        live = .false.
        do i = 0, self%loaded_count
            if (i == 0) then
                if (self%open_index == 0) cycle
                shown => self%candidate
            else
                if (.not. allocated(self%sources(i)%path)) cycle
                shown => self%loaded(i)
            end if
            if (.not. allocated(shown%skeleton)) cycle
            if (.not. allocated(shown%skeleton%clips)) cycle
            do k = 1, size(shown%skeleton%clips)
                if (shown%skeleton%clips(k)%shared_set < 1) cycle
                if (shown%skeleton%clips(k)%shared_set > top) cycle
                live(shown%skeleton%clips(k)%shared_set) = .true.
            end do
        end do
        call self%clip_sources%prune(live)
        deallocate (live)
    end subroutine prune_clip_sets

    ! Auch beim Verwerfen eines teilweise hochgeladenen Auftrags können Texturen übrig bleiben, ohne dass ein
    ! Modellplatz frei wird. Nur geladene Modelle und fremde Nutzer halten solche Texturen im Cache.
    subroutine release_unused_textures(self, texture_files, freed_textures)
        class(model_cache), intent(in), target :: self
        type(model), pointer :: shown
        type(texture_cache), intent(inout) :: texture_files
        integer, intent(out) :: freed_textures

        integer :: i, part, k

        call texture_files%begin_marking()
        do i = 0, self%loaded_count
            if (i == 0) then
                if (self%open_index == 0) cycle
                shown => self%candidate
            else
                if (.not. allocated(self%sources(i)%path)) cycle
                shown => self%loaded(i)
            end if
            do part = 1, size(shown%parts)
                call texture_files%mark(shown%parts(part)%environment_id)
                call texture_files%mark(shown%parts(part)%environment_file_id)
                do k = 1, 2
                    call texture_files%mark(shown%parts(part)%derived_ids(k))
                end do
                do k = 1, size(shown%parts(part)%texture_ids)
                    call texture_files%mark(shown%parts(part)%texture_ids(k))
                end do
                do k = 1, size(shown%parts(part)%map_ids)
                    call texture_files%mark(shown%parts(part)%map_ids(k))
                end do
            end do
        end do
        call texture_files%release_unmarked(freed_textures)
    end subroutine release_unused_textures

    ! Merkt die Regel ohne Laden. Negative Werte entfernen sie; Material vor Modell vor Körper.
    subroutine set_surface(self, path, material, surface)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        integer, intent(in) :: surface
        integer :: selected

        if (len(path) == 0) return
        if (surface < 0) then
            call self%surface_index%remove(path, material)
        else
            if (.not. allocated(self%surface_rules)) allocate(self%surface_rules(0))
            selected = self%surface_index%exact(path, material)
            if (selected == 0) selected = self%surface_index%vacant()
            if (selected > size(self%surface_rules)) self%surface_rules = [self%surface_rules, surface_rule()]
            self%surface_rules(selected)%surface = surface
            call self%surface_index%put(path, material, selected)
        end if
    end subroutine set_surface

    function surface_for(self, path, material) result(surface)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path, material
        integer :: surface
        integer :: selected

        surface = -1
        selected = self%surface_index%effective(path, material, strict_empty=.true.)
        if (selected > 0) surface = self%surface_rules(selected)%surface
    end function surface_for

    ! Leer als Pfad: globale Vorgabe. Leer als Material: Modell. Entfernen lässt die übergeordnete Regel gelten.
    ! Vor dem Laden wird nur gemerkt; geladene feine Modelle übernehmen Änderungen sofort, Stufen folgen.
    subroutine set_derived(self, path, material, options, inherit, texture_files)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path, material
        type(derived_options), intent(in) :: options
        logical, intent(in) :: inherit
        type(texture_cache), intent(inout) :: texture_files
        integer :: found

        if (len(path) == 0) then
            self%derived_default = bounded_options(options)
            if (inherit) self%derived_default = derived_options()
        else
            if (.not. allocated(self%derived_rules)) allocate(self%derived_rules(0))
            if (inherit) then
                call self%derived_index%remove(path, material)
            else
                found = self%derived_index%exact(path, material)
                if (found == 0) found = self%derived_index%vacant()
                if (found > size(self%derived_rules)) then
                    self%derived_rules = [self%derived_rules, derived_rule()]
                end if
                self%derived_rules(found)%options = bounded_options(options)
                call self%derived_index%put(path, material, found)
            end if
        end if
        call refresh_generated(self, path, texture_files)
    end subroutine set_derived

    subroutine refresh_generated(self,path,texture_files)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(texture_cache), intent(inout) :: texture_files
        type(source_model) :: parsed
        type(derived_options) :: selected
        character(len=:), allocatable :: error
        integer :: i,k,freed
        logical :: previous_mode,ok,wanted,have_file,occluded,procedural
        logical :: occlusion_named, occlusion_mixed, occlusion_bound
        integer(c_int8_t), allocatable :: occlusion_pixels(:, :, :)
        character(len=:), allocatable :: occlusion_name
        real(c_float) :: shown_values(2)
        type(mix_source), allocatable :: sources(:)
        call begin_images()
        previous_mode = texture_files%for_models
        texture_files%for_models = .true.
        do i = 1, self%loaded_count
            if (i == self%open_index .or. i == self%rule_slot) cycle
            if (.not. self%is_loaded(i)) cycle
            if (self%sources(i)%owner > 0 .or. self%sources(i)%fallback) cycle
            if (len(path) > 0) then
                if (self%sources(i)%path /= path) cycle
            end if
            wanted = .false.
            do k = 1, size(self%loaded(i)%parts)
                selected = self%derived_for(self%sources(i)%path, self%loaded(i)%parts(k)%material)
                wanted = wanted .or. wants_derived(self%loaded(i)%parts(k), selected)
                ! Eine abgeleitete Oberfläche mit Verdeckung braucht die Verdeckungskarte der Datei auch beim
                ! Zurücknehmen; ohne erneutes Lesen gäbe es sie nicht mehr (finish_occlusion).
                wanted = wanted .or. (self%loaded(i)%parts(k)%derived_ids(2) > 0 .and. &
                                      self%loaded(i)%parts(k)%file_surface_ao)
            end do
            ! Ausschalten braucht weder Bilder noch eine erneute Modelllesung. have_file gilt nur für dieses Modell:
            ! parsed kann noch die Teile eines früheren Modells der Schleife tragen.
            have_file = .false.
            if (allocated(sources)) deallocate (sources)
            if (wanted) then
                ! Dieselben Importoptionen wie beim Laden (material-uvs u. a.), sonst gälte eine dort verworfene
                ! Verdeckungskarte hier als mischbar.
                if (.not. current_geometry(self, i)) cycle
                ok = read_with_rules(self, self%sources(i)%path, parsed, error)
                if (.not. ok) then
                    print '(3a)', 'Erzeugte Texturen: Modell nicht lesbar: ', self%sources(i)%path, ' '//error
                    cycle
                end if
                if (size(parsed%parts) /= size(self%loaded(i)%parts)) then
                    print '(a)', 'Erzeugte Texturen: Modellteile geändert; zuerst Assets neu laden.'
                    cycle
                end if
                have_file = .true.
            end if
            do k = 1, size(self%loaded(i)%parts)
                associate (part => self%loaded(i)%parts(k))
                    ! Gerechnet wird im Grund (Datei, abgeleitet, gemischt, synthetisch) ohne Tausch und Satz; danach
                    ! setzt compose_part die sichtbare Bindung aus den Schichten zusammen. Getauschte Karten und ein Satz
                    ! bleiben so gebunden, und keine Schicht hält einen Zeiger auf eine Karte, die das Auffrischen
                    ! freigibt. Die Werte unter einem Satz stehen in procedural_surface.
                    procedural = part%procedural_id /= 0
                    shown_values = part%surface(1:2)
                    if (procedural) part%surface(1:2) = part%procedural_surface
                    part%texture = part%file_texture
                    part%normal_texture = normal_of(part)
                    part%surface_texture = surface_of(part)
                    part%surface(3) = base_surface_mode(part)
                    ! Nur unsere eigenen Änderungen zurücknehmen, bestehende Karten nie überschreiben.
                    if (part%derived_ids(1) > 0) then
                        part%normal_texture = part%file_normal
                        part%surface(3) = part%file_surface_values(3)
                    end if
                    if (part%derived_ids(2) > 0) then
                        part%surface_texture = part%file_surface_map
                        part%surface(1:2) = part%file_surface_values(1:2)
                    end if
                    part%derived_ids = 0
                    part%derived_surface = c_null_ptr
                    part%derived_normal = c_null_ptr
                    selected = self%derived_for(self%sources(i)%path, part%material)
                    call set_lightmap_relief(part, selected)
                    ! Verdeckung der Datei nach dem Zurücksetzen wieder herstellen: gemischte/synthetische Karte
                    ! oder R der abgeleiteten Karte (dieselben Wege wie beim Laden). Ohne gelesene Datei dieses Modells
                    ! (have_file) bleibt die Bindung, wie sie ist: Dann wollte kein Teil eine erzeugte Karte.
                    if (have_file) then
                        ! Die synthetische Karte gibt ihren Platz frei, wenn jetzt eine abgeleitete Oberfläche
                        ! entstehen soll; diese trägt die Verdeckung dann in R.
                        if (part%synthetic_surface .and. wants_derived(part, selected)) then
                            part%surface_texture = c_null_ptr
                            ! Ohne Karte der Datei ist der Grund die weiße Karte (wie beim Laden), nie ein Nullzeiger.
                            part%file_surface_map = texture_files%white()
                            part%texture_ids(3) = 0
                            part%synthetic_surface = .false.
                        end if
                        occlusion_bound = .false.
                        occlusion_named = .false.
                        occlusion_mixed = .false.
                        ! Trägt R schon der prozedurale Modus, hat das Laden das gemeldet; nicht bei jedem Auffrischen.
                        if (part%surface(3) <= 1.5_c_float) &
                            call prepare_occlusion(part, parsed%parts(k), texture_files, occlusion_named, &
                                                   occlusion_mixed, occlusion_pixels, occlusion_name, sources)
                        if (occlusion_named .and. (orm_bound(part, parsed%parts(k)%occlusion_orm, texture_files) &
                                                   .or. occlusion_mixed)) then
                            occlusion_bound = .true.
                            if (wants_derived(part, selected)) &
                                call apply_derived(part, parsed%parts(k), selected, texture_files)
                        else if (occlusion_named) then
                            ! Mit Oberflächenkarte der Datei, aber jetzt ohne Mischung (Quelle unlesbar): die Karte der
                            ! Datei als Grund, Zeiger und Halte-ID zusammen (eine frühere Mischung fällt).
                            call bind_file_surface(part, parsed%parts(k), texture_files)
                            occluded = .false.
                            if (wants_derived(part, selected)) call apply_derived(part, parsed%parts(k), &
                                selected, texture_files, occlusion_pixels, occlusion_name, occluded)
                            occlusion_bound = occluded
                            if (finish_occlusion(part, texture_files, occlusion_pixels, occlusion_name)) then
                                part%file_surface_map = part%surface_texture
                                occlusion_bound = .true.
                            end if
                        else if (wants_derived(part, selected)) then
                            call apply_derived(part, parsed%parts(k), selected, texture_files)
                        end if
                        part%file_surface_ao = occlusion_bound
                    end if
                    if (procedural) then
                        part%procedural_surface = part%surface(1:2)
                        part%surface(1:2) = shown_values
                    end if
                    call compose_part(part)
                end associate
            end do
            call self%follow(i)
        end do
        texture_files%for_models = previous_mode
        call end_images()
        call self%release_unused_textures(texture_files, freed)
    end subroutine refresh_generated

    ! Kennzeichen „R trägt Verdeckung aus der Datei“ nur, solange die gebundene Oberflächenkarte die der Datei
    ! ist: set-model-part-map, set-model-textures und prozedurale Texturen ersetzen sie.
    pure function file_surface_bound(part) result(bound)
        type(model_part), intent(in) :: part
        logical :: bound

        bound = part%file_surface_ao .and. part%map_ids(PART_MAP_SURFACE) == 0 .and. part%procedural_id == 0
    end function file_surface_bound

    ! Die Oberflächenkarte ohne Tausch: die abgeleitete, solange sie gilt, sonst die der Datei (gemischt oder
    ! synthetisch). Das Zurücksetzen eines Tauschs (set-model-part-map mit leerem Bild) bindet sie wieder.
    function surface_of(part) result(texture)
        type(model_part), intent(in) :: part
        type(c_ptr) :: texture

        if (part%derived_ids(2) > 0) then
            texture = part%derived_surface
        else
            texture = part%file_surface_map
        end if
    end function surface_of

    ! Die Normalenkarte ohne Tausch: die abgeleitete, solange sie gilt, sonst die der Datei.
    function normal_of(part) result(texture)
        type(model_part), intent(in) :: part
        type(c_ptr) :: texture

        if (part%derived_ids(1) > 0) then
            texture = part%derived_normal
        else
            texture = part%file_normal
        end if
    end function normal_of

    ! surface(3) des Grunds: die abgeleitete Normale gibt 1 (wie apply_derived), sonst der Wert der Datei.
    pure function base_surface_mode(part) result(mode)
        type(model_part), intent(in) :: part
        real(c_float) :: mode

        mode = part%file_surface_values(3)
        if (part%derived_ids(1) > 0) mode = 1.0_c_float
    end function base_surface_mode

    ! Die sichtbare Bindung eines Teils aus seinen Schichten (oberste gilt): prozeduraler Satz, Tausch, Grund.
    ! surface(3) ist 2 unter einem Satz, mit Tausch der Modus aus surface_mode, sonst der des Grunds; das Kennzeichen
    ! der Verdeckung gilt nur für die Oberfläche des Grunds. Die einzige Stelle, die die sichtbaren Zeiger aus den
    ! Schichten setzt.
    subroutine compose_part(part)
        type(model_part), intent(inout) :: part

        logical :: procedural

        procedural = part%procedural_id /= 0
        if (procedural) then
            part%texture = part%procedural_textures(1)
        else if (part%texture_swapped) then
            part%texture = part%swap_textures(1)
        else
            part%texture = part%file_texture
        end if
        if (procedural) then
            part%normal_texture = part%procedural_textures(2)
        else if (part%map_ids(PART_MAP_NORMAL) > 0) then
            part%normal_texture = part%swap_textures(2)
        else
            part%normal_texture = normal_of(part)
        end if
        if (procedural) then
            part%surface_texture = part%procedural_textures(3)
        else if (part%map_ids(PART_MAP_SURFACE) > 0) then
            part%surface_texture = part%swap_textures(3)
        else
            part%surface_texture = surface_of(part)
        end if
        if (procedural) then
            part%surface(3) = 2.0_c_float
        else if (part%map_ids(PART_MAP_NORMAL) > 0 .or. part%map_ids(PART_MAP_SURFACE) > 0) then
            part%surface(3) = surface_mode(part, .false.)
        else
            part%surface(3) = base_surface_mode(part)
        end if
        part%surface_ao = file_surface_bound(part)
    end subroutine compose_part

    ! Der Tausch hält seine Karte über map_ids. Unter einem prozeduralen Satz bleibt zunächst der Satz sichtbar.
    subroutine set_part_swap(part, channel, on, texture, id)
        type(model_part), intent(inout) :: part
        integer, intent(in) :: channel, id
        logical, intent(in) :: on
        type(c_ptr), intent(in) :: texture

        if (channel < 1 .or. channel > 3) return
        part%swap_textures(channel) = c_null_ptr
        part%map_ids(channel) = 0
        if (on) then
            part%swap_textures(channel) = texture
            part%map_ids(channel) = id
        end if
        if (channel == 1) part%texture_swapped = on
        call compose_part(part)
    end subroutine set_part_swap

    ! Prozeduraler Satz: textures (Farbe, Normale, Oberfläche) mit Kennung id; merkt die Werte darunter und setzt
    ! die des Satzes (Rauheit/Metall 1, Grundfarbe 1, Leuchten emission). Ein früherer Satz wird vorher entfernt.
    subroutine set_part_procedural(part, id, textures, emission, mean)
        type(model_part), intent(inout) :: part
        integer, intent(in) :: id
        type(c_ptr), intent(in) :: textures(3)
        real(c_float), intent(in) :: emission(3), mean(3)

        call clear_part_procedural(part)
        if (id == 0) return
        part%procedural_surface = part%surface(1:2)
        part%procedural_color = part%base_color
        part%procedural_emissive = part%emissive
        part%procedural_id = id
        part%procedural_textures = textures
        part%procedural_mean = mean
        part%surface(1:2) = 1.0_c_float
        part%emissive = emission
        part%base_color(1:3) = 1.0_c_float
        call compose_part(part)
    end subroutine set_part_procedural

    ! Nimmt einen prozeduralen Satz zurück: Werte von darunter, Bindung aus den übrigen Schichten.
    subroutine clear_part_procedural(part)
        type(model_part), intent(inout) :: part

        if (part%procedural_id == 0) return
        part%surface(1:2) = part%procedural_surface
        part%base_color = part%procedural_color
        part%emissive = part%procedural_emissive
        part%procedural_id = 0
        part%procedural_textures = c_null_ptr
        call compose_part(part)
    end subroutine clear_part_procedural

    ! Shadervertrag von surface(3): 2 gepackte Oberfläche (R Verdeckung, G Rauheit, B Metall, wie packed_surface
    ! des Laders), 1 eigene Normale, 0 keine. Gepackt ist eine getauschte Oberfläche, ein prozeduraler Satz (nur mit
    ! with_procedural) oder die der Datei; eine eigene Normale ist eine getauschte, die der Datei oder die abgeleitete.
    pure function surface_mode(part, with_procedural) result(mode)
        type(model_part), intent(in) :: part
        logical, intent(in) :: with_procedural
        real(c_float) :: mode

        logical :: packed, own_normal

        packed = part%map_ids(PART_MAP_SURFACE) > 0
        if (with_procedural .and. part%procedural_id /= 0) packed = .true.
        if (.not. packed) packed = part%file_surface_values(3) > 1.5_c_float
        own_normal = part%map_ids(PART_MAP_NORMAL) > 0 .or. part%derived_ids(1) > 0
        if (.not. own_normal) own_normal = part%file_surface_values(3) > 0.5_c_float
        if (packed) then
            mode = 2.0_c_float
        else if (own_normal) then
            mode = 1.0_c_float
        else
            mode = 0.0_c_float
        end if
    end function surface_mode

    ! Der Platz der Oberflächenkarte ist frei für eine abgeleitete Karte, wenn die Datei keine nennt; die
    ! synthetische Karte der Verdeckung zählt nicht als Karte der Datei.
    pure function wants_derived(part, options) result(wanted)
        type(model_part), intent(in) :: part
        type(derived_options), intent(in) :: options
        logical :: wanted
        wanted = part%texture_ids(1) > 0 .and. &
            ((options%normal .and. part%texture_ids(2) == 0) .or. &
             ((options%surface .or. options%lightmap_occlusion) .and. &
              (part%texture_ids(3) == 0 .or. part%synthetic_surface)))
    end function wants_derived

    function derived_for(self, path, material) result(options)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path, material
        type(derived_options) :: options
        integer :: selected
        options = self%derived_default
        selected = self%derived_index%effective(path, material, strict_empty=.true.)
        if (selected > 0) options = self%derived_rules(selected)%options
    end function derived_for

    ! Der freie vierte Samtglanzwert reist bereits durch Haupt-/Nebenansicht, LOD und Auftragsvergleich.
    ! 0..1: Relief, 2..3: Relief mit Verdeckung aus Oberfläche R. Kein neuer Uniform und keine zusätzlichen Auftragsfelder.
    subroutine set_lightmap_relief(part, options)
        type(model_part), intent(inout) :: part
        type(derived_options), intent(in) :: options
        part%sheen(4) = options%lightmap_relief
        if (options%lightmap_occlusion) part%sheen(4) = part%sheen(4) + 2.0_c_float
    end subroutine set_lightmap_relief

    ! Auch vorgeladene Modelle liefern dieselben source_parts; Erzeugung/Hochladen erfolgt im Hauptthread.
    ! Der Rechenkern nutzt für große Bilder eigene Stücke. Cachetreffer vermeiden Entpacken und Erzeugung.
    ! occlusion (Verdeckung aus einer occlusionTexture, 4 x Breite x Höhe) ersetzt beim Erzeugen der Oberfläche R;
    ! der Cachekey trägt dann Namen und Version der Verdeckungskarte. occluded meldet, ob die jetzt gebundene
    ! abgeleitete Oberfläche diese Verdeckung wirklich trägt (nicht, wenn die Karte nicht entpackt werden konnte).
    subroutine apply_derived(part, source, options, texture_files, occlusion, occlusion_name, occluded)
        use :: model_source, only: source_part
        type(model_part), intent(inout) :: part
        type(source_part), intent(in) :: source
        type(derived_options), intent(in) :: options
        type(texture_cache), intent(inout) :: texture_files
        integer(c_int8_t), allocatable, intent(in), optional :: occlusion(:, :, :)
        character(len=*), intent(in), optional :: occlusion_name
        logical, intent(out), optional :: occluded
        type(decoded_image) :: image
        type(derived_options) :: selected
        integer(c_int8_t), allocatable :: pixels(:, :, :), normals(:, :, :), surface(:, :, :)
        character(len=:), allocatable :: key, surface_key
        type(c_ptr) :: normal_map, surface_map
        integer :: normal_id, surface_id
        logical :: have_normal, have_surface, with_occlusion

        if (present(occluded)) occluded = .false.
        if (.not. allocated(source%texture_path)) return
        if (len(source%texture_path) == 0) return
        selected = options
        selected%normal = options%normal .and. part%texture_ids(2) == 0
        selected%surface = (options%surface .or. options%lightmap_occlusion) .and. part%texture_ids(3) == 0
        if (.not. selected%normal .and. .not. selected%surface) return
        with_occlusion = .false.
        if (selected%surface .and. present(occlusion)) then
            if (allocated(occlusion)) with_occlusion = size(occlusion, 2) > 0 .and. size(occlusion, 3) > 0
        end if
        key = content_name(source%texture_path, source%texture_bytes)
        key = derived_key(key, options)
        surface_key = key
        if (with_occlusion .and. present(occlusion_name)) then
            surface_key = occlusion_key(key, occlusion_name)
        else
            with_occlusion = .false.
        end if
        have_normal = .true.
        have_surface = .true.
        normal_id = 0
        surface_id = 0
        if (selected%normal) then
            have_normal = texture_files%cached(key//'#normal', normal_map)
            if (have_normal) normal_id = texture_files%last
        end if
        if (selected%surface) then
            have_surface = texture_files%cached(surface_key//'#surface', surface_map)
            if (have_surface) surface_id = texture_files%last
        end if
        if (.not. have_normal .or. .not. have_surface) then
            if (allocated(source%texture_bytes)) then
                image = decode_bytes(source%texture_path, source%texture_bytes)
            else
                if(observing_images()) then
                    image=decode_file(source%texture_path,snapshot_image)
                else
                    image=decode_file(source%texture_path)
                end if
            end if
            if (.not. image%valid()) return
            if (.not.associated(image%rows).or.image%mip_cube) then
                call image%release()
                return
            end if
            pixels = reshape(image%rows(:4*image%width,:), [4,image%width,image%height])
            call image%release()
            ! surface in selected meint den zu erzeugenden Platz, nicht die Rauheits-/Metallregel.
            call derive_maps(pixels, options, normals, surface)
            if (with_occlusion .and. size(surface, 2) > 0) then
                call blend_occlusion(occlusion, size(occlusion, 2), size(occlusion, 3), surface)
            end if
            if (.not. have_normal) then
                normal_map = texture_files%from_pixels(key//'#normal', normals)
                normal_id = texture_files%last
            end if
            if (.not. have_surface) then
                surface_map = texture_files%from_pixels(surface_key//'#surface', surface)
                surface_id = texture_files%last
            end if
        end if
        if (selected%normal .and. normal_id > 0) then
            part%normal_texture = normal_map
            part%derived_normal = normal_map
            part%surface(3) = 1.0_c_float
            part%derived_ids(1) = normal_id
        end if
        if (selected%surface .and. surface_id > 0) then
            part%surface_texture = surface_map
            part%derived_surface = surface_map
            ! Die erzeugte Karte trägt absolute Werte; die glTF-Multiplikatoren dürfen sie nicht auslöschen.
            if (options%surface) part%surface(1:2) = 1.0_c_float
            part%derived_ids(2) = surface_id
            if (present(occluded)) occluded = with_occlusion
        end if
    end subroutine apply_derived

    ! Die Verdeckungskarte der Datei: R ersetzt die Verdeckung der Oberflächenkarte (kein Produkt; R der
    ! metallicRoughnessTexture ist nach glTF undefiniert, wenn eine eigene occlusionTexture genannt ist). Mit
    ! vorhandener Oberflächenkarte entsteht die gemischte Karte hier und belegt Platz 3 (zuerst im Cache gesucht, dann
    ! wird nichts entpackt); ohne sie bleiben die Bytes für die abgeleitete oder synthetische Karte (finish_occlusion).
    ! Scheitert das Mischen bei vorhandener Oberflächenkarte, bleibt pixels leer: Die Karte der Datei wird dann wie ohne
    ! Verdeckung gebunden, nie von der synthetischen ersetzt. named: die Datei nennt eine Verdeckungskarte.
    subroutine prepare_occlusion(part, source, texture_files, named, mixed, pixels, name, sources)
        use :: model_source, only: source_part
        type(model_part), intent(inout) :: part
        type(source_part), intent(in) :: source
        type(texture_cache), intent(inout) :: texture_files
        logical, intent(out) :: named, mixed
        integer(c_int8_t), allocatable, intent(out) :: pixels(:, :, :)
        character(len=:), allocatable, intent(out) :: name
        type(mix_source), allocatable, intent(inout) :: sources(:)

        integer(c_int8_t), allocatable :: ao_pixels(:, :, :), surface_pixels(:, :, :), mixed_pixels(:, :, :)
        character(len=:), allocatable :: surface_name, surface_key
        type(c_ptr) :: cached_map
        logical :: ok

        named = .false.
        mixed = .false.
        name = ""
        if (.not. allocated(source%occlusion_path)) return
        if (len(source%occlusion_path) == 0) return
        if (part%surface(3) > 1.5_c_float) then
            ! Der prozedurale Modus liest R schon selbst; ein zweites Mal wirkte die Verdeckung doppelt.
            print '(3a)', "Modell: R der Oberflächenkarte trägt bereits Verdeckung, die occlusionTexture (", &
                source%occlusion_path, ") bleibt ungenutzt"
            return
        end if
        if (.not. (source%occlusion_orm .or. source%occlusion_mix)) return
        named = .true.
        ! Namen nach Inhalt, je für sich: Ändert sich nur eine Quelle, ist die Karte eine andere.
        name = content_name(source%occlusion_path, source%occlusion_bytes)
        if (source%occlusion_orm) return
        surface_name = ""
        surface_key = ""
        if (allocated(source%surface_path)) then
            surface_name = source%surface_path
            surface_key = content_name(source%surface_path, source%surface_bytes)
        end if
        if (len(surface_name) > 0) then
            ! Schon gemischt (anderes Modell, Neuladen): nichts entpacken. Vorgeladene Quellen bleiben liegen, ein
            ! späterer Teil kann sie brauchen; was übrig bleibt, gibt das Ende des Baus frei (prefetch_release_held).
            ! Grundzeiger und Halte-ID immer zusammen (file_surface_map, texture_ids(3)).
            if (texture_files%cached(occlusion_key(surface_key, name), cached_map)) then
                part%surface_texture = cached_map
                part%texture_ids(3) = texture_files%last
                part%file_surface_map = cached_map
                mixed = part%texture_ids(3) > 0
                if (mixed) return
            end if
        end if
        call source_pixels(sources, source%occlusion_path, source%occlusion_bytes, ao_pixels, ok)
        if (.not. ok) return
        if (len(surface_name) > 0) then
            call source_pixels(sources, surface_name, source%surface_bytes, surface_pixels, ok)
            if (.not. ok) return
            call mix_occlusion(ao_pixels, size(ao_pixels, 2), size(ao_pixels, 3), surface_pixels, &
                               size(surface_pixels, 2), size(surface_pixels, 3), mixed_pixels)
            if (size(mixed_pixels, 2) > 0) then
                part%surface_texture = texture_files%from_pixels(occlusion_key(surface_key, name), mixed_pixels, &
                                                                 linear=.true.)
                part%texture_ids(3) = texture_files%last
                part%file_surface_map = part%surface_texture
                mixed = part%texture_ids(3) > 0
            end if
            ! Mit Oberflächenkarte entsteht nie die synthetische Karte (sie ersetzte die der Datei).
            return
        end if
        call move_alloc(ao_pixels, pixels)
    end subroutine prepare_occlusion

    ! Ohne Oberflächenkarte in der Datei: Legt die synthetische Karte (G/B/A 1, R Verdeckung) erst nach
    ! apply_derived an. Trägt der abgeleitete Weg die Verdeckung schon (derived_ids(2)), geschieht nichts; eine
    ! Karte der Datei auf Platz 3 ersetzt sie nie (nur eine frühere synthetische).
    function finish_occlusion(part, texture_files, pixels, name) result(made)
        type(model_part), intent(inout) :: part
        type(texture_cache), intent(inout) :: texture_files
        integer(c_int8_t), allocatable, intent(in) :: pixels(:, :, :)
        character(len=*), intent(in) :: name
        logical :: made

        integer(c_int8_t), allocatable :: surface(:, :, :), empty(:, :, :)

        made = .false.
        if (.not. allocated(pixels)) return
        if (part%derived_ids(2) > 0) return
        if (part%texture_ids(3) > 0 .and. .not. part%synthetic_surface) return
        if (size(pixels, 2) < 1 .or. size(pixels, 3) < 1) return
        allocate (empty(4, 0, 0))
        call mix_occlusion(pixels, size(pixels, 2), size(pixels, 3), empty, 0, 0, surface)
        if (size(surface, 2) < 1) return
        part%surface_texture = texture_files%from_pixels(occlusion_key("", name), surface, linear=.true.)
        part%texture_ids(3) = texture_files%last
        made = part%texture_ids(3) > 0
        part%synthetic_surface = made
    end function finish_occlusion

    ! Entpackt ein Bild für das Mischen: zuerst das im Hintergrund vorbereitete (prefetch, wie textures%get),
    ! sonst selbst. Die Oberflächenkarte wird dafür nicht hochgeladen, nur gelesen. Das stückweise Vorladen
    ! (prefetch_waiting_image) lässt Mischquellen dafür als CPU-Bilder liegen.
    subroutine read_picture(name, content, image)
        character(len=*), intent(in) :: name
        integer(c_int8_t), allocatable, intent(in) :: content(:)
        type(decoded_image), intent(out) :: image

        if (allocated(content)) then
            if (.not. prefetch_take_image(image_key(embedded_name(name, content), .true.), image)) then
                image = decode_bytes(name, content)
                occlusion_decodes = occlusion_decodes + 1
            end if
        else if (len(name) > 0) then
            if(observing_images()) then
                image=decode_file(name,snapshot_image)
                occlusion_decodes=occlusion_decodes+1
            else if (.not. prefetch_take_image(image_key(name, .true.), image)) then
                image = decode_file(name)
                occlusion_decodes = occlusion_decodes + 1
            end if
        end if
    end subroutine read_picture

    ! ORM-Verdeckung trägt nur eine brauchbare Karte der Datei auf Platz 3 (nicht das Ersatzbild eines Bildes, das sich
    ! nicht entpacken ließ).
    function orm_bound(part, orm, texture_files) result(bound)
        type(model_part), intent(in) :: part
        logical, intent(in) :: orm
        type(texture_cache), intent(in) :: texture_files
        logical :: bound

        bound = .false.
        if (.not. orm) return
        if (part%texture_ids(3) < 1) return
        bound = texture_files%usable_of(part%texture_ids(3))
    end function orm_bound

    ! Liest eine Modelldatei mit den Importoptionen ihres Pfads, wie build sie nimmt.
    function read_with_rules(self, path, parsed, error) result(ok)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        type(source_model), intent(inout) :: parsed
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        integer :: inputs_mode

        inputs_mode = self%path_rules%get(path, RULE_UV_INPUTS)
        ok = load_model_file(path, parsed, error, full_materials=self%path_rules%get(path, RULE_FULL_MATERIALS) == 1, &
                             material_uvs=self%path_rules%get(path, RULE_MATERIAL_UVS) == 1, &
                             uv_programs=self%uv_programs%has_programs(path), uv_attributes=btest(inputs_mode, 0), &
                             raw_weights=self%path_rules%get(path, RULE_SKIN_WEIGHTS) == 1, &
                             program_attributes=btest(inputs_mode, 1), &
                             keep_nodes=self%path_rules%get(path, RULE_KEEP_NODES) == 1, &
                             source_normals=self%path_rules%get(path, RULE_SOURCE_NORMALS) == 1)
    end function read_with_rules

    ! Name einer Quelle für Schlüssel abgeleiteter, gemischter und Verdeckungskarten: eingebettete nach Inhalt
    ! (embedded_name, wie get_embedded mit by_content), Dateien im Entwicklungsmodus nach Pfad und Inhalt.
    function content_name(name, bytes) result(key)
        character(len=*), intent(in) :: name
        integer(c_int8_t), allocatable, intent(in), target :: bytes(:)
        character(len=:), allocatable :: key

        if (allocated(bytes)) then
            key = embedded_name(name, bytes)
        else
            key = source_name(name)
        end if
    end function content_name

    ! Bindet die Oberflächenkarte der Datei als Grund (Zeiger und Halte-ID zusammen), wenn sie eine nennt.
    subroutine bind_file_surface(part, source, texture_files)
        use :: model_source, only: source_part
        type(model_part), intent(inout) :: part
        type(source_part), intent(in) :: source
        type(texture_cache), intent(inout) :: texture_files

        if (.not. allocated(source%surface_path)) return
        if (len(source%surface_path) == 0) return
        if (allocated(source%surface_bytes)) then
            part%surface_texture = texture_files%get_embedded(source%surface_path, source%surface_bytes, linear=.true., &
                                                               by_content=.true.)
        else
            part%surface_texture = texture_files%get(source%surface_path, linear=.true.)
        end if
        part%texture_ids(3) = texture_files%last
        part%file_surface_map = part%surface_texture
    end subroutine bind_file_surface

    ! Bildpunkte einer Mischquelle: aus sources, wenn ein früherer Teil sie schon geholt hat, sonst über read_picture
    ! (vorgeladen oder selbst entpackt) und dort für die folgenden Teile gemerkt.
    subroutine source_pixels(sources, name, content, pixels, ok)
        type(mix_source), allocatable, intent(inout) :: sources(:)
        character(len=*), intent(in) :: name
        integer(c_int8_t), allocatable, intent(in) :: content(:)
        integer(c_int8_t), allocatable, intent(out) :: pixels(:, :, :)
        logical, intent(out) :: ok

        type(decoded_image) :: image
        type(mix_source), allocatable :: larger(:)
        character(len=:), allocatable :: key
        integer :: k

        ok = .false.
        key = image_key(content_name(name, content), .true.)
        if (.not. allocated(sources)) allocate (sources(0))
        do k = 1, size(sources)
            if (sources(k)%key /= key) cycle
            ok = sources(k)%ok
            if (ok) pixels = sources(k)%pixels
            return
        end do
        call read_picture(name, content, image)
        if (image%valid()) call image_pixels(image, name, pixels, ok)
        call image%release()
        ! Anhängen ohne tiefe Kopie der Bildpunkte (der Arraykonstruktor kopierte jedes frühere Bild).
        allocate (larger(size(sources) + 1))
        do k = 1, size(sources)
            call move_alloc(sources(k)%key, larger(k)%key)
            call move_alloc(sources(k)%pixels, larger(k)%pixels)
            larger(k)%ok = sources(k)%ok
        end do
        k = size(larger)
        larger(k)%key = key
        larger(k)%ok = ok
        if (ok) larger(k)%pixels = pixels
        call move_alloc(larger, sources)
    end subroutine source_pixels

    ! Die Stärke einer Umgebungskarte in ihren Grenzen: nie unter 0; „mal 2“ mischt zwischen der Farbe ohne und mit
    ! Karte und hört deshalb bei 1 auf. Keine Zahl (NaN) gilt als 0.
    pure function environment_bounded(strength, mode) result(bounded)
        real(c_float), intent(in) :: strength
        integer, intent(in) :: mode
        real(c_float) :: bounded

        bounded = 0.0_c_float
        if (strength > 0.0_c_float) bounded = min(strength, 16.0_c_float)
        if (mode == ENVIRONMENT_DOUBLE) bounded = min(bounded, 1.0_c_float)
    end function environment_bounded

    ! Glanzanteil eines Teils in seinen Grenzen: die Farbe nicht unter 0 (über 1 ist erlaubt, KHR_materials_specular
    ! hebt damit den Glanz über 4 %), der Faktor von 0 bis 1. Was keine Zahl ist, gilt als die Vorgabe 1.
    pure function specular_bounded(color, factor) result(bounded)
        real(c_float), intent(in) :: color(3), factor
        real(c_float) :: bounded(4)

        bounded = [color, factor]
        bounded = merge(bounded, 1.0_c_float, bounded == bounded)
        bounded(1:3) = max(bounded(1:3), 0.0_c_float)
        bounded(4) = min(max(bounded(4), 0.0_c_float), 1.0_c_float)
    end function specular_bounded

    pure function sync_read_count(self) result(count)
        class(model_cache), intent(in) :: self
        integer :: count

        count = self%sync_reads
    end function sync_read_count

    ! Das Modell mit der Nummer index, wie index_of sie liefert. Nicht pure: Der Typ model trägt über das Gerüst
    ! Abläufe mit Zeigeranteil (geteilte Animationsquellen).
    function item(self, index) result(found)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        type(model) :: found

        found = self%loaded(index)
    end function item

    ! Zahl der bisher geladenen Modelle; ihre Nummern laufen von 1 bis hierher.
    pure function model_count(self) result(count)
        class(model_cache), intent(in) :: self
        integer :: count

        count = self%loaded_count
    end function model_count

    ! Wie item, aber als Zeiger: für Code, der jeden Frame läuft und die Teile nicht kopieren soll.
    function loaded_model(self, index) result(found)
        class(model_cache), intent(in), target :: self
        integer, intent(in) :: index
        type(model), pointer :: found
        found => self%loaded(index)
    end function loaded_model

    ! Nur die Materialabfragen und Wertsetzer des Skripts arbeiten am offenen Kandidaten.
    function material_model(self, index) result(found)
        class(model_cache), intent(in), target :: self
        integer, intent(in) :: index
        type(model), pointer :: found
        found => self%loaded(index)
        if (index == self%open_index) found => self%candidate
    end function material_model

    ! Lädt die Modelldatei path, falls noch nicht geschehen, und liefert die Nummer des Modells (ab 1). Der Name
    ! einer automatischen Detailstufe ("<pfad>@lod<n>") lädt das feine Modell und liefert dessen Stufe n; hat es so
    ! viele nicht, seine gröbste, und ohne Stufen das feine Modell selbst.
    recursive function index_of(self, path, texture_files) result(index)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(texture_cache), intent(inout) :: texture_files
        integer :: index

        type(model) :: item
        type(built_level), allocatable :: levels(:)
        integer :: level
        character(len=:), allocatable :: error
        integer(int64) :: signature
        logical :: ok, made, stale
        integer :: freed

        self%requests = self%requests + 1
        if (self%index_by_path%find(path, index)) then
            self%cache_hits = self%cache_hits + 1
            return
        end if
        level = model_path_level(path)
        if (level > 0) then
            index = self%index_of(plain_model_path(path), texture_files)
            level = min(level, self%sources(index)%lod_count)
            if (level > 0) index = self%sources(index)%lods(level)
            return
        end if

        ! Die Kennzahl vor dem Lesen, und neu, wenn die Datei seit der letzten überschrieben wurde: Sie gehört zum
        ! gelesenen Inhalt (zweites Modell derselben Datei, neu Laden nach dem Freigeben).
        call forget_file_signature(file_of(path))
        signature = file_signature(file_of(path))
        call build(self, path, texture_files, item, ok, levels, made, error, stale=stale)
        self%built = self%built + 1
        if (.not. ok) self%fallbacks = self%fallbacks + 1

        index = take_slot(self)
        call move_model(item,self%loaded(index))
        self%sources(index)%path = path
        self%sources(index)%geometry_generation = self%built
        self%sources(index)%signature = merge(-1_int64, signature, made)
        if (.not. ok) call note_failure(self%sources(index), self%sources(index)%signature, error)
        self%sources(index)%made = made
        self%sources(index)%fallback = .not. ok
        self%sources(index)%triangles = sum(self%loaded(index)%parts%index_count) / 3
        call self%index_by_path%set(path, index)
        call install_lods(self, index, levels)
        if (stale) call self%release_unused_textures(texture_files, freed)
    end function index_of

    ! Der Modellvorrat behält beim Wachsen seine Geometrie; nur die kleinen Werte werden kopiert.
    ! Nicht ausgelagerte Komponenten erhalten weiterhin die normale vollständige Zuweisungssemantik.
    subroutine move_model(source,target)
        type(model), intent(inout) :: source
        type(model), intent(out) :: target
        type(model) :: storage
        call move_model_arrays(source,storage)
        target=source
        call move_model_arrays(storage,target)
    end subroutine

    subroutine move_model_arrays(source,target)
        type(model), intent(inout) :: source,target
        call move_alloc(source%bake_geometry,target%bake_geometry)
        call move_alloc(source%parts,target%parts)
        call move_alloc(source%skeleton,target%skeleton)
        call move_alloc(source%collision_tree,target%collision_tree)
        call move_alloc(source%collision_points,target%collision_points)
        call move_alloc(source%collision_indices,target%collision_indices)
    end subroutine

    ! Ein freier Platz für ein Modell: einer, den ein freigegebenes hinterlassen hat, sonst ein neuer am Ende.
    function take_slot(self) result(index)
        class(model_cache), intent(inout) :: self
        integer :: index,i

        type(model), allocatable :: larger(:)
        type(loaded_source), allocatable :: larger_sources(:)

        if (self%free_count > 0) then
            index = self%free(self%free_count)
            self%free_count = self%free_count - 1
        else
            if (self%loaded_count == size(self%loaded)) then
                allocate (larger(2 * size(self%loaded)), larger_sources(2 * size(self%loaded)))
                do i=1,self%loaded_count
                    call move_model(self%loaded(i),larger(i))
                end do
                larger_sources(:self%loaded_count) = self%sources
                call move_alloc(larger, self%loaded)
                call move_alloc(larger_sources, self%sources)
            end if
            self%loaded_count = self%loaded_count + 1
            index = self%loaded_count
        end if
    end function take_slot

    ! Räumt den Platz index: Sein Name gilt nicht mehr, der Platz ist leer und für das nächste Modell frei. Die
    ! Buffer gibt der Aufrufer frei.
    subroutine vacate(self, index)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index

        integer, allocatable :: larger(:)
        logical :: ignored

        if(allocated(self%height_watches)) then
            block
                type(height_watch), allocatable :: kept(:)
                logical, allocatable :: keep(:)
                integer :: k, n
                keep = [(self%height_watches(k)%model /= self%sources(index)%path, k=1,size(self%height_watches))]
                if (.not. all(keep)) then
                    ! Jeder verbleibende Eintrag besitzt seine Modell-, Material- und Bildpfade selbst.
                    allocate(kept(count(keep)))
                    n = 0
                    do k = 1, size(keep)
                        if (.not. keep(k)) cycle
                        n = n + 1
                        kept(n) = self%height_watches(k)
                    end do
                    call move_alloc(kept, self%height_watches)
                end if
            end block
        end if
        self%built = self%built + 1
        ignored = self%index_by_path%remove(self%sources(index)%path)
        self%loaded(index) = model()
        ! Ein leerer Platz hat keine Teile, aber eine Liste: Schleifen über die Teile laufen dann einfach nicht.
        allocate (self%loaded(index)%parts(0))
        self%sources(index) = loaded_source()
        if (.not. allocated(self%free)) allocate (self%free(256))
        if (self%free_count == size(self%free)) then
            allocate (larger(2 * size(self%free)))
            larger(:self%free_count) = self%free(:self%free_count)
            call move_alloc(larger, self%free)
        end if
        self%free_count = self%free_count + 1
        self%free(self%free_count) = index
    end subroutine vacate

    ! Trägt die Stufen des feinen Modells auf dem Platz index ein. Stufen, die es schon hatte (Neuladen), behalten
    ! ihre Plätze; überzählige werden frei, fehlende bekommen neue.
    subroutine install_lods(self, index, levels)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index
        type(built_level), intent(in) :: levels(:)

        character(len=:), allocatable :: name
        integer :: k, slot, before, wanted

        before = self%sources(index)%lod_count
        wanted = min(size(levels), DETAIL_LEVELS)
        do k = wanted + 1, before
            call vacate(self, self%sources(index)%lods(k))
            self%sources(index)%lods(k) = 0
        end do
        do k = 1, wanted
            if (k <= before) then
                slot = self%sources(index)%lods(k)
            else
                slot = take_slot(self)
                self%sources(index)%lods(k) = slot
                name = self%sources(index)%path//LOD_MARKER//achar(iachar("0") + k)
                self%sources(slot) = loaded_source()
                self%sources(slot)%path = name
                call self%index_by_path%set(name, slot)
            end if
            self%sources(slot)%owner = index
            self%sources(slot)%level = k
            self%sources(slot)%error = levels(k)%error
            self%sources(slot)%coarse_first = levels(k)%first
            self%sources(slot)%coarse_count = levels(k)%count
        end do
        self%sources(index)%lod_count = wanted
        call dress(self, index)
    end subroutine install_lods

    ! Kleidet die Stufen des feinen Modells auf dem Platz index neu ein: Jede bekommt dessen Buffer, Materialien,
    ! Gerüst und Maße, je Teil aber ihren eigenen Bereich der Indizes. Ein Teil, der ausgestanzt oder durchsichtig
    ! ist, zeigt auch in der Stufe den feinen Bereich (sonst verlöre Laub aus Karten Fläche); das gilt, wie der Teil
    ! jetzt ist, also auch für einen, den erst sein Bild durchsichtig macht (ALPHA_AUTO im OBJ-Lader), und für einen,
    ! dessen Mischart ein Skript ändert. Kollisionsdreiecke bekommt eine Stufe nicht.
    subroutine dress(self, index)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index

        integer :: k, slot, part

        do k = 1, self%sources(index)%lod_count
            slot = self%sources(index)%lods(k)
            associate (fine => self%loaded(index), coarse => self%loaded(slot), source => self%sources(slot))
                coarse%mesh = fine%mesh
                coarse%parts = fine%parts
                coarse%center = fine%center
                coarse%bound = fine%bound
                coarse%low = fine%low
                coarse%high = fine%high
                coarse%has_transparent_part = fine%has_transparent_part
                ! Die Stufe baut dasselbe Volumen auf und prüft dieselbe Maske wie das feine Modell.
                coarse%stencil_volume = fine%stencil_volume
                coarse%stencil_gate = fine%stencil_gate
                coarse%pose_size = fine%pose_size
                coarse%node_boxes = fine%node_boxes
                if (allocated(coarse%skeleton)) deallocate (coarse%skeleton)
                if (allocated(fine%skeleton)) coarse%skeleton = fine%skeleton
                do part = 1, min(size(coarse%parts), size(source%coarse_first))
                    if (coarse%parts(part)%transparent .or. coarse%parts(part)%surface(4) > 0.0_c_float) cycle
                    coarse%parts(part)%first_index = source%coarse_first(part)
                    coarse%parts(part)%index_count = source%coarse_count(part)
                end do
                source%triangles = sum(coarse%parts%index_count) / 3
                source%fallback = .false.
            end associate
        end do
    end subroutine dress

    ! Nach einer Änderung an den Materialien oder am Gerüst des Modells index: Seine Stufen übernehmen sie.
    subroutine follow(self, index)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index

        ! Parallax bestimmt seine Teile danach neu (Mischart, unbeleuchtet und Karten können sich geändert haben).
        if (index == self%open_index) return
        self%built = self%built + 1
        if (index < 1 .or. index > self%loaded_count) return
        if (self%sources(index)%lod_count == 0) return
        call dress(self, index)
    end subroutine follow

    ! Wie set_wish vor dem Laden festlegen; bestehende Modelle nicht im laufenden Bild umbauen.
    subroutine set_full_materials(self, path, enabled)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: enabled
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_FULL_MATERIALS, merge(1, 0, enabled))
    end subroutine set_full_materials

    ! B = cross(N, T) · interpoliertes w statt sign(w) für dieses Modell (interpolated), sonst die Vorgabe.
    ! Wie set_full_materials vor dem Laden; wirkt nur auf Netze mit gültigen TANGENT-Attributen, also nur
    ! zusammen mit vollständigen glTF-Materialien.
    subroutine set_tangent_handedness(self, path, interpolated)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: interpolated
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_HANDEDNESS, merge(1, 0, interpolated))
    end subroutine set_tangent_handedness

    ! Hautgewichte dieses Modells: mode 1 roh aus dem Attribut _WEIGHTS_RAW_0 (Float), ohne
    ! Division durch die Summe; 0 und andere Werte die Vorgabe (WEIGHTS_0, auf Summe 1 normiert). Vor dem Laden.
    subroutine set_skin_weights(self, path, mode)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: mode
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_SKIN_WEIGHTS, mode)
    end subroutine set_skin_weights

    ! Direkte Hautnormalen, unabhängig von der Wahl der Gewichte.
    subroutine set_skin_normals(self, path, mode)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: mode
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_SKIN_NORMALS, mode)
    end subroutine set_skin_normals

    ! Statische Knoten behalten, ohne Hilfseigenschaft oder Dummy-Animation.
    subroutine set_keep_nodes(self, path, enabled)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: enabled
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_KEEP_NODES, merge(1, 0, enabled))
    end subroutine set_keep_nodes

    ! Gelieferte Hautnormalen beim Laden unverändert, unabhängig vom Hautoperator.
    subroutine set_source_normals(self, path, enabled)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: enabled
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_SOURCE_NORMALS, merge(1, 0, enabled))
    end subroutine set_source_normals

    ! Ob dieser Pfad seine Hautgewichte roh liest (set_skin_weights): für jedes erneute Lesen der Haut.
    logical function raw_skin_of(self, path) result(raw)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        integer :: mode
        mode = self%path_rules%get(path, RULE_SKIN_WEIGHTS)
        raw = mode == 1
    end function raw_skin_of

    ! UV-Lage und feste Transformation je Materialkarte; wie set_full_materials vor dem Laden.
    subroutine set_material_uvs(self, path, enabled)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: enabled
        logical :: accepted
        accepted = set_path_rule(self, path, RULE_MATERIAL_UVS, merge(1, 0, enabled))
    end subroutine set_material_uvs

    ! Wirksame Farbe und Normale (_UV_COLOR, _UV_NORMAL) als Eingaben der UV-Programme; vor dem Laden.
    ! Liefert false, wenn das Modell schon geladen ist und die Angabe abweicht.
    logical function set_uv_inputs(self, path, enabled) result(ok)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: enabled
        ok = set_path_rule(self, path, RULE_UV_INPUTS, merge(1, 0, enabled))
    end function set_uv_inputs

    ! Eingaben der UV-Programme als Bits: 1 _UV_COLOR und _UV_NORMAL (wie set_uv_inputs), 2 die rohen Attribute
    ! _MP_0.._MP_3 der Materialprogramme; vor dem Laden, false wie set_uv_inputs.
    logical function set_uv_input_mode(self, path, mode) result(ok)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: mode
        ok = set_path_rule(self, path, RULE_UV_INPUTS, mode)
    end function set_uv_input_mode

    ! Ein einziger Vertrag für alle Pfadschalter; die öffentlichen Setzer bleiben Hüllen.
    logical function set_path_rule(self, path, kind, value) result(ok)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: kind, value
        logical :: loaded
        loaded = self%has(path)
        ok = self%path_rules%set(path, kind, value, loaded)
    end function set_path_rule

    ! Wünscht automatische Detailstufen für den Pfad path (WISH_ON), verbietet sie (WISH_OFF) oder überlässt es der
    ! Vorgabe (WISH_UNSET); tolerance ist eine eigene Schwelle in Bildpunkten (0: die allgemeine). Gilt, wenn das
    ! Modell das nächste Mal gelesen wird.
    subroutine set_wish(self, path, wish, tolerance)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: wish
        real(c_float), intent(in) :: tolerance

        integer :: found

        found = wish_slot(self, path)
        self%wishes(found) = wish
        self%wish_tolerance(found) = max(tolerance, 0.0_c_float)
    end subroutine set_wish

    ! Merkt, ob für den Pfad eine Stufe von Hand gilt: Dann entsteht für ihn nie eine automatische.
    subroutine set_manual(self, path, manual)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: manual

        integer :: found

        if (.not. manual) then
            if (.not. self%wish_by_path%find(path, found)) return
        end if
        found = wish_slot(self, path)
        self%wish_manual(found) = manual
    end subroutine set_manual

    ! Die Vorgabe für Pfade, zu denen niemand etwas gesagt hat.
    subroutine set_default(self, on)
        class(model_cache), intent(inout) :: self
        logical, intent(in) :: on

        self%wish_default = on
    end subroutine set_default

    function wish_slot(self, path) result(found)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer :: found

        integer, allocatable :: larger(:)
        logical, allocatable :: larger_manual(:)
        real(c_float), allocatable :: larger_tolerance(:)

        if (self%wish_by_path%find(path, found)) return
        if (.not. allocated(self%wishes)) then
            allocate (self%wishes(256), self%wish_manual(256), self%wish_tolerance(256))
        end if
        if (self%wish_count == size(self%wishes)) then
            allocate (larger(2 * self%wish_count), larger_manual(2 * self%wish_count), &
                      larger_tolerance(2 * self%wish_count))
            larger(:self%wish_count) = self%wishes
            larger_manual(:self%wish_count) = self%wish_manual
            larger_tolerance(:self%wish_count) = self%wish_tolerance
            call move_alloc(larger, self%wishes)
            call move_alloc(larger_manual, self%wish_manual)
            call move_alloc(larger_tolerance, self%wish_tolerance)
        end if
        self%wish_count = self%wish_count + 1
        found = self%wish_count
        self%wishes(found) = WISH_UNSET
        self%wish_manual(found) = .false.
        self%wish_tolerance(found) = 0.0_c_float
        call self%wish_by_path%set(path, found)
    end function wish_slot

    ! Ob das Modell zu path beim Lesen automatische Detailstufen bekommt: nie eine Stufe selbst und nie ein Pfad
    ! mit einer Stufe von Hand; sonst nach seinem Wunsch, ohne Wunsch nach der Vorgabe.
    function wants_lods(self, path) result(wanted)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: wanted

        integer :: found

        wanted = .false.
        if (model_path_level(path) > 0) return
        wanted = self%wish_default
        if (.not. self%wish_by_path%find(path, found)) return
        if (self%wishes(found) /= WISH_UNSET) wanted = self%wishes(found) == WISH_ON
        if (self%wish_manual(found)) wanted = .false.
    end function wants_lods

    ! Die eigene Schwelle des Pfads in Bildpunkten; 0, wenn die allgemeine gilt.
    function tolerance_of(self, path) result(tolerance)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        real(c_float) :: tolerance

        integer :: found

        tolerance = 0.0_c_float
        if (self%wish_by_path%find(path, found)) tolerance = self%wish_tolerance(found)
    end function tolerance_of

    ! Zahl der automatischen Stufen des Modells index (0 auch für eine Stufe selbst und für leere Plätze).
    pure function detail_count(self, index) result(count)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        integer :: count

        count = 0
        if (index >= 1 .and. index <= self%loaded_count) count = self%sources(index)%lod_count
    end function detail_count

    ! Platz der Stufe level des Modells index; 0, wenn es sie nicht gibt.
    pure function detail_slot(self, index, level) result(slot)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index, level
        integer :: slot

        slot = 0
        if (level >= 1 .and. level <= self%detail_count(index)) slot = self%sources(index)%lods(level)
    end function detail_slot

    ! Fehler der Stufe auf dem Platz index in Einheiten des Modells; 0 für alles andere.
    pure function detail_error(self, index) result(error)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        real(c_float) :: error

        error = 0.0_c_float
        if (index >= 1 .and. index <= self%loaded_count) error = self%sources(index)%error
    end function detail_error

    ! Platz des feinen Modells, zu dem die Stufe auf dem Platz index gehört; 0, wenn dort keine Stufe steht.
    pure function owner_of(self, index) result(owner)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        integer :: owner

        owner = 0
        if (index >= 1 .and. index <= self%loaded_count) owner = self%sources(index)%owner
    end function owner_of

    ! Nummer der automatischen Stufe auf dem Platz index; 0, wenn dort keine Stufe steht.
    pure function level_of(self, index) result(level)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        integer :: level

        level = 0
        if (index >= 1 .and. index <= self%loaded_count) level = self%sources(index)%level
    end function level_of

    ! Name des Modells auf dem Platz index; leer, wenn dort keines steht.
    pure function path_of(self, index) result(path)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        character(len=:), allocatable :: path

        path = ""
        if (self%is_loaded(index)) path = self%sources(index)%path
    end function path_of

    ! Gezeichnete Dreiecke des Modells auf dem Platz index (alle Teile).
    pure function triangles_of(self, index) result(triangles)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        integer :: triangles

        triangles = 0
        if (index >= 1 .and. index <= self%loaded_count) triangles = self%sources(index)%triangles
    end function triangles_of

    subroutine begin_reload_report()
        reload_shown = 0
        reload_more = 0
        reload_more_triangles = 0
        reload_more_seconds = 0.0_real64
    end subroutine

    subroutine finish_reload_report()
        if (reload_more > 0) print '(a, i0, a, i0, a, f0.1, a)', "Modelle neu gelesen: ", reload_more, " weitere (", &
            reload_more_triangles, " Dreiecke, ", 1.0e3_real64 * reload_more_seconds, " ms)"
    end subroutine

    subroutine report_reloaded(line, triangles, seconds)
        character(len=*), intent(in) :: line
        integer, intent(in) :: triangles
        real(real64), intent(in) :: seconds

        if (reload_shown < RELOAD_EXAMPLES) then
            print '(a)', trim(line)
            reload_shown = reload_shown + 1
        else
            reload_more = reload_more + 1
            reload_more_triangles = reload_more_triangles + triangles
            reload_more_seconds = reload_more_seconds + seconds
        end if
    end subroutine

    ! Ob die Umgebung image_path an Teilen des Materials material einen anderen Inhalt zeigt als den
    ! angenommenen (Vergleich nach Kennung, Länge und Ladeart, nie nach Platz). Eine Umgebung aus anderem Pfad
    ! (Skript) entscheidet nicht; ein bearbeitetes Netz behält sein Bild mit einer Meldung.
    logical function environment_due(self,path,material,image_path,texture_files) result(due)
        class(model_cache), intent(inout) :: self
        character(*), intent(in) :: path,material,image_path
        type(texture_cache), intent(in) :: texture_files
        integer :: slot,k
        due=.false.
        if(.not.observing_images()) return
        if(.not.self%index_by_path%find(path,slot)) return
        if(.not.allocated(self%loaded(slot)%parts)) return
        do k=1,size(self%loaded(slot)%parts)
            associate(part=>self%loaded(slot)%parts(k))
                if(part%material/=material.or..not.allocated(part%environment_built)) cycle
                if(size(part%environment_built)/=1) cycle
                if(part%environment_built(1)%key/=image_key(image_path,.false.)) cycle
                if(texture_files%image_due(part%environment_built(1))) due=.true.
            end associate
        end do
        if(.not.due.or.self%loaded(slot)%edit_serial==0) return
        if(.not.self%sources(slot)%edited_image_reported) print '(2a)',path,': bearbeitetes Netz behält seine Bilder.'
        self%sources(slot)%edited_image_reported=.true.
        due=.false.
    end function

    integer function material_file_height(self,model_path,material,path,old) result(id)
        class(model_cache), intent(inout) :: self
        character(*), intent(in) :: model_path,material,path
        integer, intent(in) :: old
        type(image_source) :: file
        integer :: i,slot
        id=old
        if (.not.observing_images()) return
        call begin_images()
        id=self%heights%maps%material_file(path,old,file,HEIGHT_R8,.true.)
        call end_images()
        if(.not.allocated(self%height_watches)) allocate(self%height_watches(0))
        do i=1,size(self%height_watches)
            if(self%height_watches(i)%model==model_path.and.self%height_watches(i)%material==material) exit
        end do
        if(i>size(self%height_watches)) then
            self%height_watches=[self%height_watches,height_watch(model_path,material,file)]
        else
            self%height_watches(i)%file=file
        end if
        if(id==old.or..not.self%index_by_path%find(model_path,slot)) return
        if(self%loaded(slot)%edit_serial==0) return
        if(.not.self%sources(slot)%edited_image_reported) &
            print '(2a)',model_path,': bearbeitetes Netz behält seine Höhe.'
        self%sources(slot)%edited_image_reported=.true.
        id=old
    end function

    logical function extra_images_touched(self) result(changed)
        class(model_cache), intent(inout) :: self
        integer :: i,k,j
        changed=.false.
        if(allocated(self%height_watches)) then
            do i=1,size(self%height_watches)
                if(.not.self%has(self%height_watches(i)%model)) cycle
                call probe(self%height_watches(i)%file)
            end do
        end if
        do i=1,self%loaded_count
            if(.not.self%is_loaded(i).or.self%sources(i)%owner/=0) cycle
            if(.not.allocated(self%loaded(i)%parts)) cycle
            do k=1,size(self%loaded(i)%parts)
                associate(part=>self%loaded(i)%parts(k))
                    if(allocated(part%file_height_input%path)) call probe(part%file_height_watch)
                    if(.not.allocated(part%mix_watch%files)) cycle
                    do j=1,size(part%mix_watch%files)
                        call probe(part%mix_watch%files(j))
                    end do
                end associate
            end do
        end do
    contains
        subroutine probe(file)
            type(image_source), intent(inout) :: file
            if(watch_source(file)) changed=.true.
        end subroutine
    end function

    subroutine mix_input(inputs,path,embedded)
        type(source_list), intent(inout) :: inputs
        character(:), allocatable, intent(in) :: path
        integer(c_int8_t), allocatable, intent(in) :: embedded(:)
        type(image_bytes), pointer :: bytes
        if(.not.allocated(path).or.allocated(embedded)) return
        if(path=='') return
        bytes=>snapshot(path)
        if(.not.allocated(inputs%files)) allocate(inputs%files(0))
        inputs%files=[inputs%files,bytes%source]
    end subroutine

    subroutine keep_mix(part,old)
        type(model_part), intent(inout) :: part
        type(model_part), intent(in) :: old
        integer :: i
        if(.not.old%file_surface_ao.or..not.allocated(old%mix_inputs%files)) return
        if(.not.allocated(part%mix_inputs%files)) return
        if(size(old%mix_inputs%files)/=size(part%mix_inputs%files)) return
        do i=1,size(old%mix_inputs%files)
            if(old%mix_inputs%files(i)%path/=part%mix_inputs%files(i)%path) return
        end do
        part%mix_inputs=old%mix_inputs
        part%texture_ids(3)=old%texture_ids(3)
        part%derived_ids(2)=old%derived_ids(2)
        part%derived_surface=old%derived_surface
        part%file_surface_map=old%file_surface_map
        part%surface_texture=surface_of(part)
        part%synthetic_surface=old%synthetic_surface
        part%file_surface_ao=.true.
        part%surface_ao=.true.
    end subroutine

    logical function model_images_due(item,textures) result(due)
        type(model), intent(in) :: item
        type(texture_cache), intent(in) :: textures
        integer :: i,k
        logical :: changed,usable
        type(decoded_image) :: image
        due=.false.
        if(.not.allocated(item%parts)) return
        do i=1,size(item%parts)
            associate(part=>item%parts(i))
                if(allocated(part%built_images)) then
                    do k=1,size(part%built_images)
                        associate(built=>part%built_images(k))
                            if(.not.textures%image_due(built)) cycle
                            if(built%channel==1.and.any(part%derived_ids>0)) then
                                image=snapshot_image(built%origin%files(1)%path)
                                usable=associated(image%rows).and..not.image%mip_cube
                                call image%release()
                                if(.not.usable) cycle
                            end if
                            due=.true.
                        end associate
                    end do
                end if
                if(.not.allocated(part%mix_inputs%files)) cycle
                changed=.false.
                do k=1,size(part%mix_inputs%files)
                    if(compared_source(part%mix_inputs%files(k))) changed=.true.
                end do
                if(.not.changed) cycle
                do k=1,size(part%mix_inputs%files)
                    image=snapshot_image(part%mix_inputs%files(k)%path)
                    usable=image%valid().and..not.image%mip_cube
                    call image%release()
                    if(.not.usable) exit
                end do
                if(usable) due=.true.
            end associate
        end do
    end function

    ! Ob auf der Platte noch die Datei liegt, aus der das Modell gebaut ist; sonst passt nichts, was jetzt aus ihr
    ! gelesen wird, zum geladenen Netz. Auch eine gleich lang überschriebene Datei gilt als andere.
    logical function file_is_built(self, slot) result(same)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: slot

        same = .false.
        if (self%sources(slot)%made) return
        call forget_file_signature(file_of(self%sources(slot)%path))
        same = file_signature(file_of(self%sources(slot)%path)) == self%sources(slot)%signature
    end function file_is_built

    ! Wie file_is_built, mit Meldung.
    logical function current_geometry(self, slot) result(current)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: slot

        current = file_is_built(self, slot)
        if (.not. current .and. .not. self%sources(slot)%made) print '(2a)', 'Modell geändert; zuerst Assets neu laden: ', self%sources(slot)%path
    end function

    ! Ob für diesen Pfad Regeln auch am geladenen Modell angenommen werden.
    function rules_live(self, path) result(live)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        logical :: live

        integer :: value
        logical :: found

        live = .false.
        if (path == "") return
        found = self%live_rules%find(path, value)
        live = found
    end function rules_live

    ! Schaltet das für einen Pfad ein oder aus. Nach einem Neuaufbau nimmt der Aufrufer es zurück, dann gilt
    ! wieder die Abweisung an geladenen Modellen.
    subroutine set_rules_live(self, path, on)
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        logical, intent(in) :: on

        logical :: removed
        integer :: slot

        if (path == "") return
        if (self%round_active) then
            if (self%index_by_path%find(path, slot)) then
                if (self%sources(slot)%decided .and. on) self%rule_slot = slot
                if (.not. on .and. self%rule_slot == slot) self%rule_slot = 0
            end if
        end if
        if (on) then
            call self%live_rules%set(path, 1)
        else
            removed = self%live_rules%remove(path)
        end if
    end subroutine set_rules_live

    ! Die Datei hinter einem Modellnamen: "datei.glb#mesh3" und "datei.glb#mesh3@lod1" liegen in datei.glb.
    pure function file_of(path) result(file)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: file

        integer :: marker

        file = plain_model_path(path)
        marker = index(file, MESH_MARKER, back=.true.)
        if (marker > 0) file = file(:marker - 1)
    end function file_of

    ! Die Datei, deren Nachbesserungen (<Datei>.clips) für die eigenen Abläufe eines Modells gelten: ohne Zusatz
    ! einer Detailstufe, eines Netzes (#mesh3) oder eines Knotens (#Deckel).
    pure function edits_file_of(path) result(file)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: file

        integer :: marker

        file = plain_model_path(path)
        marker = index(file, "#")
        if (marker > 0) file = file(:marker - 1)
    end function edits_file_of

    ! Baut das Modell zur Datei path. Ist sie nicht ladbar, ist ok falsch und error der Grund; beim ersten Laden ist
    ! item dann der Ersatzwürfel, beim Neubau leer, und alles, was der Versuch anlegte (Netz, Höhen), ist wieder frei.
    ! Zustände außerhalb von item (Vorrat der Abläufe, Zähler) ändert der Bau erst, wenn er nicht mehr scheitern kann.
    ! made: Das Modell kam aus offer_model. levels nennt die automatischen Detailstufen (leer, wenn es keine gibt):
    ! Ihre Indizes hängen hinter denen des feinen Netzes im selben Buffer. reloaded steht nur beim Neubau da (renew);
    ! wahr (F6) meldet er die neuen Maße der ersten RELOAD_EXAMPLES Modelle einzeln und zählt die übrigen für die
    ! Sammelzeile.
    subroutine build(self, path, texture_files, item, ok, levels, made, error, reloaded, deferred, stale)
        logical, intent(out), optional :: stale
        class(model_cache), intent(inout) :: self
        character(len=*), intent(in) :: path
        type(texture_cache), intent(inout) :: texture_files
        type(model), intent(out) :: item
        logical, intent(out) :: ok
        type(built_level), allocatable, intent(out) :: levels(:)
        logical, intent(out) :: made
        character(len=:), allocatable, intent(out) :: error
        logical, intent(in), optional :: reloaded, deferred

        type(source_model), allocatable :: parsed
        type(height_assignment), allocatable :: file_heights(:)
        type(image_source), allocatable :: height_inputs(:)
        type(clip_edit_report), allocatable :: pending
        ! Gerüst vor prepare_skin_normals: An ihm hängt, welchen Satz die Ablaufquellen zuordnen.
        type(rig) :: base
        integer :: programmed_parts
        logical :: previously_for_models
        character(len=:), allocatable :: load_line
        integer :: load_kind
        integer(int64) :: started, finished, clock_rate, bound_started, bound_finished
        type(image_bytes), pointer :: height_bytes
        integer :: old_slot
        integer :: part, fine_indices, level, kept, sampled
        logical :: has_alpha, report_detail, made_details, prefetched_source
        integer :: material_mode, handedness_mode, uv_mode, inputs_mode
        integer :: skin_mode, normal_mode, nodes_mode, source_normal_mode
        ! UV-Programme dieses Pfads und je Teil der Vierer für den Shader.
        logical :: programmed
        integer(c_int32_t), allocatable :: program_maps(:, :), shadow_words(:)
        type(uv_dependent_map), allocatable :: dependent_maps(:), sampled_maps(:, :), cube_maps(:, :)
        logical :: reads_attributes, reads_skin_directions
        character(len=:), allocatable :: baked_path
        type(load_scope) :: bounds_watch, lightmap_watch
        real(c_float) :: baked_scale
        logical :: baked_exists
        type(derived_options) :: derived
        ! Verdeckung aus der Datei: Karte vorhanden, beim Laden gemischt, Rundenbytes und Name für den Key.
        logical :: occlusion_named, occlusion_mixed, occlusion_bound, occluded
        integer(c_int8_t), allocatable :: occlusion_pixels(:, :, :)
        character(len=:), allocatable :: occlusion_name
        type(mix_source), allocatable :: mix_sources(:)

        programmed_parts = 0
        call begin_images()
        previously_for_models = texture_files%for_models
        allocate(parsed)
        if (present(stale)) stale = .false.
        report_detail = .false.
        if (present(reloaded)) report_detail = reloaded
        call system_clock(started, clock_rate)
        ! Was jetzt an Texturen verlangt wird, gehört einem Modell (und wird mit dem letzten solchen frei).
        texture_files%for_models = .true.
        made = .false.
        made_details = .false.
        prefetched_source = .false.
        material_mode = self%path_rules%get(path, RULE_FULL_MATERIALS)
        handedness_mode = self%path_rules%get(path, RULE_HANDEDNESS)
        skin_mode = self%path_rules%get(path, RULE_SKIN_WEIGHTS)
        normal_mode = self%path_rules%get(path, RULE_SKIN_NORMALS)
        nodes_mode = self%path_rules%get(path, RULE_KEEP_NODES)
        source_normal_mode = self%path_rules%get(path, RULE_SOURCE_NORMALS)
        uv_mode = self%path_rules%get(path, RULE_MATERIAL_UVS)
        inputs_mode = self%path_rules%get(path, RULE_UV_INPUTS)
        programmed = self%uv_programs%has_programs(path)
        ! Hat das Laden im Hintergrund die Datei schon gelesen, bleibt hier nur das Hochladen.
        if (allocated(offered)) then
            ! Ein Modell, das die Engine selbst erzeugt hat (offer_model), statt einer Datei.
            if (offered_path == path) then
                parsed = offered
                call apply_map_rules(path, parsed)
                deallocate (offered)
                ok = .true.
                made = .true.
                made_details = offered_details
                if (any(parsed%parts%lightmap_size > 0)) item%bake_geometry = parsed
            end if
        end if
        if (.not. allocated(parsed%parts)) then
            ! Ein Neubau liest selbst: Was der Vorladethread hält, kann aus der alten Datei stammen.
            if (.not. present(reloaded)) prefetched_source = prefetch_take_model(path, parsed, ok, error, stale)
            if (.not. prefetched_source) then
                if (.not. allocated(parsed)) allocate(parsed)
                ok = load_model_file(path, parsed, error, full_materials=material_mode == 1, material_uvs=uv_mode == 1, &
                                     uv_programs=programmed, uv_attributes=btest(inputs_mode, 0), &
                                     raw_weights=skin_mode == 1, program_attributes=btest(inputs_mode, 1), &
                                 keep_nodes=nodes_mode == 1, source_normals=source_normal_mode == 1)
                self%sync_reads = self%sync_reads + 1
            end if
        end if
        ! Der Vorladethread kennt keine pfadbezogenen Modelloptionen. Nur sein Ergebnis neu deuten. Kartenregeln
        ! wendet derselbe Leser im Thread an; neu gelesen wird nur, wenn sich eine seitdem geändert hat.
        if (prefetched_source .and. (material_mode == 1 .or. uv_mode == 1 .or. programmed .or. &
            skin_mode == 1 .or. nodes_mode == 1 .or. source_normal_mode == 1 .or. &
            parsed%rule_generation /= rule_generation(path))) then
            ok = load_model_file(path, parsed, error, full_materials=material_mode == 1, material_uvs=uv_mode == 1, &
                                 uv_programs=programmed, uv_attributes=btest(inputs_mode, 0), raw_weights=skin_mode == 1, &
                                 program_attributes=btest(inputs_mode, 1), &
                                 keep_nodes=nodes_mode == 1, source_normals=source_normal_mode == 1)
            self%sync_reads = self%sync_reads + 1
        end if
        allocate (levels(0))
        fine_indices = 0
        if (ok) then
            if (allocated(parsed%skeleton)) then
                ! Nachbesserungen der eigenen Abläufe (<Modell>.clips) gelten vor dem Zuordnen der Quellen.
                call self%clip_sources%apply_edits(edits_file_of(path), parsed%skeleton, pending)
                if (self%clip_sources%has_sources(path)) then
                    if (allocated(parsed%skeleton%parent)) base%parent = parsed%skeleton%parent
                    if (allocated(parsed%skeleton%names)) base%names = parsed%skeleton%names
                    if (allocated(parsed%skeleton%translation)) base%translation = parsed%skeleton%translation
                    if (allocated(parsed%skeleton%rotation)) base%rotation = parsed%skeleton%rotation
                    if (allocated(parsed%skeleton%scale)) base%scale = parsed%skeleton%scale
                end if
            else if (self%clip_sources%has_sources(path)) then
                print '(2a)', "Ablaufquellen ohne Gerüst im Modell: ", path
            end if
        end if
        if (ok .and. skin_mode == 1 .and. .not. allocated(parsed%mesh%skin)) &
            print '(3a)', "Hinweis: Rohe Hautgewichte für ", path, ": Das Modell hat keine Haut."
        if (ok .and. normal_mode == 1) then
            if (allocated(parsed%skeleton)) then
                if (allocated(parsed%skeleton%skins)) call prepare_skin_normals(parsed%skeleton)
            end if
            if (.not. allocated(parsed%mesh%skin)) &
                print '(3a)', 'Hinweis: Gewichtete Hautnormalen für ', path, ': Das Modell hat keine Haut.'
        end if
        if (ok .and. handedness_mode == 1 .and. material_mode /= 1) &
            print '(3a)', "Hinweis: Interpolierte Tangentenhändigkeit für ", path, &
                " wirkt nur mit vollständigen glTF-Materialien (set-model-full-materials)."
        reads_skin_directions = .false.
        if (ok .and. programmed) call describe_programs(self, path, parsed, program_maps, dependent_maps, ok, error, &
                                                        sampled_maps, cube_maps, reads_attributes, reads_skin_directions, &
                                                        shadow_words)
        if (ok .and. reads_skin_directions) then
            if (allocated(parsed%skeleton)) call prepare_skin_normals(parsed%skeleton)
        end if
        ! Die rohen Attribute reisen nur zur Grafikkarte, wenn eine Materialregel des Modells sie liest.
        if (ok .and. programmed) then
            if (.not. reads_attributes .and. allocated(parsed%mesh%program_attributes)) &
                deallocate (parsed%mesh%program_attributes)
        end if
        if(ok) then
            old_slot=0
            if(image_round) then
                if(.not.self%index_by_path%find(path,old_slot)) old_slot=0
            end if
            call prepare_file_heights(self,parsed,old_slot,file_heights,height_inputs,error)
            ok=len(error)==0
        end if
        if (ok) then
            fine_indices = size(parsed%mesh%indices)
            ! Detailstufen nur auf Wunsch; angebotene Modelle zusätzlich mit ausdrücklicher Berechtigung.
            ! Gelände/Platzhalter bleiben ohne diese auf ihrem eigenen Weg. Was der Hintergrund schon gerechnet hat,
            ! gilt; was fehlt, entsteht hier, und was niemand will, verfällt: So hängt das Ergebnis nicht davon ab, wer
            ! gelesen hat. Tangenten und UV-Lagen der Materialkarten kennt der Vereinfacher nicht: keine Stufen.
            if (self%wants_lods(path) .and. fine_indices > 0 .and. (.not. made .or. made_details) .and. &
                .not. allocated(parsed%mesh%tangents) .and. .not. allocated(parsed%mesh%map_uvs) .and. &
                .not. allocated(parsed%mesh%program_inputs)) then
                if (.not. allocated(parsed%lods)) call build_model_lods(parsed)
                call append_lods(parsed, levels)
            end if
            item%mesh = upload_mesh(self%device, parsed%mesh)
            item%mesh%skin_directions = reads_skin_directions
            if (normal_mode == 1 .or. reads_skin_directions) then
                if (allocated(parsed%skeleton)) then
                    item%mesh%weighted_skin_normals = normal_mode == 1 .and. parsed%skeleton%skin_world_node > 0
                    item%mesh%skin_world_back = matrix_count(parsed%skeleton) - parsed%skeleton%skin_world_node
                end if
            end if
            item%mesh%tangent_interpolated = item%mesh%tangented .and. handedness_mode == 1
            ! Ein Modell ohne Dreiecke (Animationsbibliothek, leere Szene) hat nichts hochzuladen und keine Teile.
            ! Angebotene Modelle (Text, Gelände, Bewuchs) ohne Dreiecke bleiben ein Fehler.
            ok = item%mesh%index_count > 0 .or. (fine_indices == 0 .and. .not. made)
            if (.not. ok) error = "Upload zur GPU fehlgeschlagen"
        end if
        call system_clock(finished)

        dressing: if (ok) then
            allocate (item%parts(size(parsed%parts)))
            do part = 1, size(parsed%parts)
                if(allocated(file_heights)) then
                    item%parts(part)%file_height=file_heights(part)
                    item%parts(part)%file_parallax_settings=parsed%parts(part)%parallax_settings
                    if(allocated(height_inputs(part)%path)) then
                        height_bytes=>snapshot(height_inputs(part)%path)
                        item%parts(part)%file_height_encoding=parsed%parts(part)%height_encoding
                        item%parts(part)%file_height_wrap=parsed%parts(part)%height_wrap
                        item%parts(part)%file_height_input=height_inputs(part)
                        item%parts(part)%file_height_watch=height_bytes%source
                    else if(image_development.and.allocated(parsed%parts(part)%height_path) &
                            .and..not.allocated(parsed%parts(part)%height_bytes)) then
                        item%parts(part)%workspace_height_path=parsed%parts(part)%height_path
                        item%parts(part)%workspace_height_signature=file_signature(parsed%parts(part)%height_path)
                    end if
                end if
                do sampled = 0, 5
                    if (allocated(parsed%parts(part)%material)) then
                        item%parts(part)%dependent%part_anisotropy(sampled) = &
                            self%map_samplers%get(path, parsed%parts(part)%material, sampled)
                    else
                        item%parts(part)%dependent%part_anisotropy(sampled) = self%map_samplers%get(path, '', sampled)
                    end if
                end do
                item%parts(part)%first_index = parsed%parts(part)%first_index
                item%parts(part)%index_count = parsed%parts(part)%index_count
                item%parts(part)%original_first = parsed%parts(part)%first_index
                item%parts(part)%original_count = parsed%parts(part)%index_count
                item%parts(part)%base_color = [parsed%parts(part)%base_color, parsed%parts(part)%opacity]
                item%parts(part)%surface(1) = min(max(parsed%parts(part)%metallic, 0.0_c_float), 1.0_c_float)
                ! Ganz glatte Flächen hätten unendlich scharfe Glanzlichter; ein kleiner Mindestwert hält sie endlich.
                item%parts(part)%surface(2) = min(max(parsed%parts(part)%roughness, 0.05_c_float), 1.0_c_float)
                item%parts(part)%emissive = parsed%parts(part)%emissive * parsed%parts(part)%emissive_strength
                item%parts(part)%scatter = [parsed%parts(part)%scatter_color, &
                                            min(max(parsed%parts(part)%scatter, 0.0_c_float), 1.0_c_float)]
                item%parts(part)%coat = [min(max(parsed%parts(part)%coat, 0.0_c_float), 1.0_c_float), &
                                         min(max(parsed%parts(part)%coat_roughness, 0.03_c_float), 1.0_c_float), &
                                         min(max(parsed%parts(part)%grain, 0.0_c_float), 1.0_c_float), &
                                         parsed%parts(part)%grain_turn]
                item%parts(part)%sheen = [parsed%parts(part)%sheen, 0.0_c_float]
                item%parts(part)%specular(1:4) = specular_bounded(parsed%parts(part)%specular_color, parsed%parts(part)%specular)
                item%parts(part)%file_specular = item%parts(part)%specular(1:4)
                item%parts(part)%file_unlit = parsed%parts(part)%unlit
                item%parts(part)%specular(5) = merge(1.0_c_float, 0.0_c_float, parsed%parts(part)%unlit)
                item%parts(part)%normal_scale = parsed%parts(part)%normal_scale
                item%parts(part)%file_normal_scale = item%parts(part)%normal_scale
                ! Der Ausgangswert der Datei für die Setzer je Teil. Die Ausstanzschwelle steht erst weiter unten
                ! (sie hängt an der Mischart); surface(3) bleibt der Normalenmodus.
                item%parts(part)%file_base_color = item%parts(part)%base_color
                item%parts(part)%file_surface = [item%parts(part)%surface(1), item%parts(part)%surface(2), 0.0_c_float, 0.0_c_float]
                item%parts(part)%file_emissive = item%parts(part)%emissive
                item%parts(part)%file_scatter = item%parts(part)%scatter
                item%parts(part)%file_coat = item%parts(part)%coat
                item%parts(part)%file_sheen = item%parts(part)%sheen
                item%parts(part)%uv_scroll = parsed%parts(part)%uv_scroll
                item%parts(part)%file_uv_scroll = parsed%parts(part)%uv_scroll
                if (allocated(program_maps)) then
                    item%parts(part)%uv_program = program_maps(:, part)
                    item%parts(part)%shadow_word = shadow_words(part)
                    if (program_maps(UV_PART_COLOR, part) /= 0) &
                        item%parts(part)%built_params = program_maps(UV_PART_PARAMS:UV_PART_PARAMS+15, part)
                    ! Die Abhängigkeitskarte eines Teils, dessen Programme sample lesen, im gewählten Farbraum
                    ! (Zahlen: UNORM ohne Kurve; Farbe: sRGB) als Modelltextur; fehlt die Datei, zeigt das Ersatzbild es.
                    if (allocated(dependent_maps(part)%image)) then
                        associate (wanted => dependent_maps(part), slot => item%parts(part)%dependent)
                            slot%texture = texture_files%get(wanted%image, linear=wanted%color_space == UV_COLOR_NUMERIC)
                            item%parts(part)%texture_ids(9) = texture_files%last
                            slot%wrap = wanted%wrap
                            slot%nearest = wanted%nearest
                            slot%mips = wanted%mips
                            slot%anisotropy = wanted%anisotropy
                            slot%mip_nearest = map_mip_nearest(wanted)
                        end associate
                    end if
                    ! Programmkarten 1 und 2 eines Teils, dessen Farbprogramm sample 1/2 liest (Nummern 10, 11), als
                    ! Schichtbild (ein Bild: eine Schicht; layers:…: mehrere).
                    do sampled = 1, 2
                        if (.not. allocated(sampled_maps(sampled, part)%image)) cycle
                        associate (wanted => sampled_maps(sampled, part), slot => item%parts(part)%dependent)
                            slot%program_texture(sampled) = texture_files%get_layers(wanted%image, &
                                                                        linear=wanted%color_space == UV_COLOR_NUMERIC)
                            item%parts(part)%texture_ids(9 + sampled) = texture_files%last
                            slot%program_wrap(:, sampled) = wanted%wrap
                            slot%program_nearest(sampled) = wanted%nearest
                            slot%program_mips(sampled) = wanted%mips
                            slot%program_anisotropy(sampled) = wanted%anisotropy
                            slot%program_mip_nearest(sampled) = map_mip_nearest(wanted)
                        end associate
                    end do
                    ! Die Würfel eines Teils, dessen Programm cube 3/4 liest (Nummer 12; ohne Rand je Achse).
                    ! Beide Plätze zusammen werden ein Cube-Array; nur Platz 4 bekommt dieselben Schichten 0..5, die
                    ! kein Programm liest. Der Samplerzustand der Plätze ist beim Laden geprüft gleich.
                    if (allocated(cube_maps(1, part)%image) .or. allocated(cube_maps(2, part)%image)) then
                        associate (slot => item%parts(part)%dependent)
                            if (allocated(cube_maps(1, part)%image) .and. allocated(cube_maps(2, part)%image)) then
                                slot%cube_texture = texture_files%get_cube_pair(cube_maps(1, part)%image, &
                                    cube_maps(2, part)%image, &
                                    linear_a=cube_maps(1, part)%color_space == UV_COLOR_NUMERIC, &
                                    linear_b=cube_maps(2, part)%color_space == UV_COLOR_NUMERIC)
                                slot%cube_nearest = cube_maps(1, part)%nearest
                                slot%cube_mips = cube_maps(1, part)%mips
                                slot%cube_mip_nearest = map_mip_nearest(cube_maps(1, part))
                                slot%cube_anisotropy = cube_maps(1, part)%anisotropy
                            else if (allocated(cube_maps(2, part)%image)) then
                                slot%cube_texture = texture_files%get_cube_pair('', cube_maps(2, part)%image, &
                                    linear_b=cube_maps(2, part)%color_space == UV_COLOR_NUMERIC)
                                slot%cube_nearest = cube_maps(2, part)%nearest
                                slot%cube_mips = cube_maps(2, part)%mips
                                slot%cube_mip_nearest = map_mip_nearest(cube_maps(2, part))
                                slot%cube_anisotropy = cube_maps(2, part)%anisotropy
                            else
                                slot%cube_texture = texture_files%get_cube(cube_maps(1, part)%image, &
                                    linear=cube_maps(1, part)%color_space == UV_COLOR_NUMERIC)
                                slot%cube_nearest = cube_maps(1, part)%nearest
                                slot%cube_mips = cube_maps(1, part)%mips
                                slot%cube_mip_nearest = map_mip_nearest(cube_maps(1, part))
                                slot%cube_anisotropy = cube_maps(1, part)%anisotropy
                            end if
                            item%parts(part)%texture_ids(12) = texture_files%last
                        end associate
                    end if
                    ! Die aufgelösten Pfade und Farbräume für eine Karte je Entity merken (nur Angaben, keine
                    ! zusätzliche Textur; ohne eigene Karte geschieht nichts).
                    do sampled = 1, 2
                        if (.not. allocated(cube_maps(sampled, part)%image)) cycle
                        item%parts(part)%cube_map(sampled)%image = cube_maps(sampled, part)%image
                        item%parts(part)%cube_map(sampled)%numeric = cube_maps(sampled, part)%color_space == UV_COLOR_NUMERIC
                    end do
                    ! Anlass für den Renderer, die spezialisierten Pipelines schon jetzt anzulegen.
                    if (any(program_maps(1:3, part) /= 0) .or. program_maps(UV_PART_COLOR, part) /= 0) &
                        programmed_parts = programmed_parts + 1
                end if
                if (allocated(parsed%skeleton)) then
                    if (parsed%parts(part)%skin > 0) then
                        item%parts(part)%matrix_offset = skin_offset(parsed%skeleton, parsed%parts(part)%skin)
                        item%parts(part)%skinned = .true.
                    else if (parsed%parts(part)%node > 0) then
                        item%parts(part)%matrix_offset = parsed%parts(part)%node - 1
                    end if
                    ! Die Gewichte der Verformungen stehen als letzte Matrix der Pose.
                    if ((allocated(parsed%skeleton%morph_rest) .or. item%mesh%weighted_skin_normals &
                         .or. item%mesh%skin_directions) &
                        .and. item%parts(part)%matrix_offset >= 0) then
                        item%parts(part)%weights_offset = matrix_count(parsed%skeleton) - 1 - item%parts(part)%matrix_offset
                    end if
                end if
                if (allocated(parsed%parts(part)%specular_path)) then
                    if (allocated(parsed%parts(part)%specular_bytes)) then
                        item%parts(part)%specular_texture = texture_files%get_embedded(parsed%parts(part)%specular_path, &
                            parsed%parts(part)%specular_bytes, linear=.true., by_content=.true.)
                        item%parts(part)%texture_ids(6) = texture_files%last
                    else if (len(parsed%parts(part)%specular_path) > 0) then
                        item%parts(part)%specular_texture = texture_files%get(parsed%parts(part)%specular_path, linear=.true.)
                        item%parts(part)%texture_ids(6) = texture_files%last
                    end if
                end if
                if (allocated(parsed%parts(part)%specular_color_path)) then
                    if (allocated(parsed%parts(part)%specular_color_bytes)) then
                        item%parts(part)%specular_color_texture = texture_files%get_embedded(parsed%parts(part)%specular_color_path, &
                            parsed%parts(part)%specular_color_bytes, by_content=.true.)
                        item%parts(part)%texture_ids(7) = texture_files%last
                    else if (len(parsed%parts(part)%specular_color_path) > 0) then
                        item%parts(part)%specular_color_texture = texture_files%get(parsed%parts(part)%specular_color_path)
                        item%parts(part)%texture_ids(7) = texture_files%last
                    end if
                end if
                item%parts(part)%specular_mapped = item%parts(part)%texture_ids(6) > 0
                item%parts(part)%specular_color_mapped = item%parts(part)%texture_ids(7) > 0
                if (allocated(parsed%parts(part)%emissive_path)) then
                    if (allocated(parsed%parts(part)%emissive_bytes)) then
                        item%parts(part)%emissive_texture = texture_files%get_embedded(parsed%parts(part)%emissive_path, &
                            parsed%parts(part)%emissive_bytes, by_content=.true.)
                        item%parts(part)%texture_ids(8) = texture_files%last
                    else if (len(parsed%parts(part)%emissive_path) > 0) then
                        item%parts(part)%emissive_texture = texture_files%get(parsed%parts(part)%emissive_path)
                        item%parts(part)%texture_ids(8) = texture_files%last
                    end if
                end if
                item%parts(part)%emissive_mapped = item%parts(part)%texture_ids(8) > 0
                item%parts(part)%normal_texture = texture_files%flat_normal()
                item%parts(part)%surface_texture = texture_files%white()
                if (allocated(parsed%parts(part)%normal_path)) then
                    if (allocated(parsed%parts(part)%normal_bytes)) then
                        item%parts(part)%normal_texture = texture_files%get_embedded(parsed%parts(part)%normal_path, &
                            parsed%parts(part)%normal_bytes, linear=.true., by_content=.true.)
                        item%parts(part)%texture_ids(2) = texture_files%last
                        item%parts(part)%surface(3) = 1.0_c_float
                    else if (len(parsed%parts(part)%normal_path) > 0) then
                        item%parts(part)%normal_texture = texture_files%get(parsed%parts(part)%normal_path, linear=.true.)
                        item%parts(part)%texture_ids(2) = texture_files%last
                        item%parts(part)%surface(3) = 1.0_c_float
                    end if
                end if
                if(parsed%parts(part)%packed_surface) item%parts(part)%surface(3)=2.0_c_float
                call load_enter(lightmap_watch, LOAD_TIME_LIGHTMAPS)
                if (allocated(parsed%parts(part)%lightmap_path)) then
                    ! Eine vorberechnete Karte aus der Liste des Skripts (use-baked-lightmaps) geht der der Datei vor.
                    if (swapped_lightmap(parsed%parts(part)%lightmap_path, baked_path, baked_scale)) then
                        baked_exists = .true.
                        if (parsed%parts(part)%lightmap_size > 0) inquire(file=baked_path, exist=baked_exists)
                        if (baked_exists) then
                            item%parts(part)%lightmap = texture_files%get(baked_path)
                            item%parts(part)%texture_ids(4) = texture_files%last
                        end if
                    else if (allocated(parsed%parts(part)%lightmap_bytes)) then
                        item%parts(part)%lightmap = texture_files%get_embedded(parsed%parts(part)%lightmap_path, &
                                                                               parsed%parts(part)%lightmap_bytes, &
                                                                               by_content=.true.)
                        item%parts(part)%texture_ids(4) = texture_files%last
                    else if (len(parsed%parts(part)%lightmap_path) > 0 .and. parsed%parts(part)%lightmap_size == 0) then
                        item%parts(part)%lightmap = texture_files%get(parsed%parts(part)%lightmap_path)
                        item%parts(part)%texture_ids(4) = texture_files%last
                    end if
                    item%parts(part)%lightmap_scale = max(parsed%parts(part)%lightmap_scale, 0.0_c_float)
                    if (len(baked_path) > 0) item%parts(part)%lightmap_scale = baked_scale
                end if
                call load_leave(lightmap_watch)
                if (allocated(parsed%parts(part)%environment_path)) then
                    if (allocated(parsed%parts(part)%environment_bytes)) then
                        item%parts(part)%environment = texture_files%get_embedded(parsed%parts(part)%environment_path, &
                                                                                  parsed%parts(part)%environment_bytes, &
                                                                                  by_content=.true.)
                        item%parts(part)%texture_ids(5) = texture_files%last
                    else if (len(parsed%parts(part)%environment_path) > 0) then
                        item%parts(part)%environment = texture_files%get(parsed%parts(part)%environment_path)
                        item%parts(part)%texture_ids(5) = texture_files%last
                    end if
                    if (item%parts(part)%texture_ids(5) /= 0) then
                        item%parts(part)%environment_mode = parsed%parts(part)%environment_mode
                        item%parts(part)%environment_strength = environment_bounded(parsed%parts(part)%environment_strength, &
                                                                                    parsed%parts(part)%environment_mode)
                    end if
                end if
                item%parts(part)%file_environment = item%parts(part)%environment
                item%parts(part)%file_environment_strength = item%parts(part)%environment_strength
                item%parts(part)%file_environment_mode = item%parts(part)%environment_mode
                ! Verdeckung aus glTF occlusionTexture. R der gebundenen Oberflächenkarte trägt sie dann; die einfache
                ! Oberflächenkarte wird dafür nicht hochgeladen. Ohne Oberflächenkarte entsteht die Karte erst nach
                ! apply_derived.
                call prepare_occlusion(item%parts(part), parsed%parts(part), texture_files, occlusion_named, &
                                       occlusion_mixed, occlusion_pixels, occlusion_name, mix_sources)
                item%parts(part)%occlusion_strength = parsed%parts(part)%occlusion_strength
                item%parts(part)%file_occlusion_strength = parsed%parts(part)%occlusion_strength
                if (.not. occlusion_mixed) then
                    if (allocated(parsed%parts(part)%surface_path)) then
                        if (allocated(parsed%parts(part)%surface_bytes)) then
                            item%parts(part)%surface_texture = texture_files%get_embedded(parsed%parts(part)%surface_path, &
                                parsed%parts(part)%surface_bytes, linear=.true., by_content=.true.)
                            item%parts(part)%texture_ids(3) = texture_files%last
                        else if (len(parsed%parts(part)%surface_path) > 0) then
                            item%parts(part)%surface_texture = texture_files%get(parsed%parts(part)%surface_path, linear=.true.)
                            item%parts(part)%texture_ids(3) = texture_files%last
                        end if
                    end if
                end if
                item%parts(part)%file_maps(PART_MAP_COLOR)%text = map_text(parsed%parts(part)%texture_path)
                item%parts(part)%file_two_sided = parsed%parts(part)%file_two_sided
                item%parts(part)%file_maps(PART_MAP_NORMAL)%text = map_text(parsed%parts(part)%normal_path)
                item%parts(part)%file_maps(PART_MAP_SURFACE)%text = map_text(parsed%parts(part)%surface_path)
                item%parts(part)%file_maps(PART_MAP_EMISSION)%text = map_text(parsed%parts(part)%emissive_path)
                item%parts(part)%file_maps(PART_MAP_SPECULAR)%text = map_text(parsed%parts(part)%specular_path)
                item%parts(part)%file_maps(PART_MAP_SPECULAR_COLOR)%text = map_text(parsed%parts(part)%specular_color_path)
                do sampled = 1, 4
                    if (allocated(parsed%parts(part)%file_maps(sampled)%text)) then
                        item%parts(part)%glb_maps(sampled)%text = parsed%parts(part)%file_maps(sampled)%text
                    else
                        item%parts(part)%glb_maps(sampled)%text = item%parts(part)%file_maps(sampled)%text
                    end if
                end do
                has_alpha = .false.
                if (allocated(parsed%parts(part)%texture_bytes)) then
                    item%parts(part)%texture = texture_files%get_embedded(parsed%parts(part)%texture_path, &
                                                                          parsed%parts(part)%texture_bytes, has_alpha, &
                                                                          by_content=.true.)
                    item%parts(part)%texture_ids(1) = texture_files%last
                else if (len(parsed%parts(part)%texture_path) > 0) then
                    item%parts(part)%texture = texture_files%get(parsed%parts(part)%texture_path, has_alpha)
                    item%parts(part)%texture_ids(1) = texture_files%last
                else
                    item%parts(part)%texture = texture_files%white()
                end if
                select case (parsed%parts(part)%alpha_mode)
                case (ALPHA_AUTO)
                    item%parts(part)%transparent = has_alpha .or. parsed%parts(part)%opacity < 1.0_c_float
                case (ALPHA_BLEND)
                    item%parts(part)%transparent = .true.
                case (ALPHA_MASK)
                    ! Deckend gezeichnet; der Shader verwirft Bildpunkte, deren Deckkraft unter der Schwelle liegt.
                    item%parts(part)%transparent = .false.
                    item%parts(part)%surface(4) = min(max(parsed%parts(part)%alpha_cutoff, 1.0e-3_c_float), 1.0_c_float)
                case default
                    ! Deckend: Die Deckkraft aus dem Material gilt nicht, der Alphakanal des Bildes auch nicht.
                    item%parts(part)%transparent = .false.
                    item%parts(part)%base_color(4) = 1.0_c_float
                end select
                item%parts(part)%file_texture = item%parts(part)%texture
                item%parts(part)%center = part_center(parsed, part)
                item%parts(part)%material = ""
                if (allocated(parsed%parts(part)%material)) item%parts(part)%material = parsed%parts(part)%material
                ! Addierendes verdeckt nichts und wirft keinen Schatten, gleich was die Datei zur Deckkraft sagt; die
                ! Deckkraft des Materials ist dann seine Stärke.
                item%parts(part)%additive = parsed%parts(part)%additive
                if (item%parts(part)%additive) then
                    item%parts(part)%transparent = .true.
                    item%parts(part)%surface(4) = 0.0_c_float
                    item%parts(part)%base_color(4) = parsed%parts(part)%opacity
                end if
                item%parts(part)%file_transparent = item%parts(part)%transparent
                item%parts(part)%file_additive = item%parts(part)%additive
                item%parts(part)%file_cutoff = item%parts(part)%surface(4)
                item%parts(part)%file_surface(4) = item%parts(part)%surface(4)
                item%parts(part)%file_normal = item%parts(part)%normal_texture
                item%parts(part)%file_surface_map = item%parts(part)%surface_texture
                item%parts(part)%file_emissive_texture = item%parts(part)%emissive_texture
                item%parts(part)%file_emissive_mapped = item%parts(part)%emissive_mapped
                item%parts(part)%file_surface_values = item%parts(part)%surface(1:3)
                ! Mischart als Regel vor dem Laden (set-model-blend-rule; Materialdateien mit
                ! Tiefenausblenden): wie model_set_blend gleich nach dem Laden. Die Mischart der Datei (file_*) bleibt
                ! die der glb.
                call set_part_blend(item%parts(part), blend_wish(plain_model_path(path), item%parts(part)%material))
                derived = self%derived_for(path, item%parts(part)%material)
                call set_lightmap_relief(item%parts(part), derived)
                ! R ersetzt die Verdeckung in der abgeleiteten Karte, wenn der Teil keine eigene Oberflächenkarte
                ! hat; sonst entsteht die synthetische Karte erst danach (sie belegt vor apply_derived keinen Platz,
                ! sonst verlöre das Modell still seine abgeleitete Rauheit).
                ! ORM gilt nur mit einer brauchbaren Karte der Datei: Ein Bild, das sich nicht entpacken ließ, bekommt
                ! einen Cacheplatz mit dem Ersatzbild, trägt aber keine Verdeckung.
                occlusion_bound = occlusion_named .and. (orm_bound(item%parts(part), parsed%parts(part)%occlusion_orm, &
                                                                   texture_files) .or. occlusion_mixed)
                if (occlusion_named .and. .not. occlusion_bound) then
                    ! Kennzeichen nur, wenn die gebundene Karte die Verdeckung wirklich trägt: Ließ sich die
                    ! Verdeckungskarte nicht entpacken, entsteht die abgeleitete Karte ohne sie (occluded falsch).
                    occluded = .false.
                    if (derived%normal .or. derived%surface .or. derived%lightmap_occlusion) &
                        call apply_derived(item%parts(part), parsed%parts(part), derived, texture_files, &
                                           occlusion_pixels, occlusion_name, occluded)
                    occlusion_bound = occluded
                    if (finish_occlusion(item%parts(part), texture_files, occlusion_pixels, occlusion_name)) then
                        occlusion_bound = .true.
                        item%parts(part)%file_surface_map = item%parts(part)%surface_texture
                    end if
                else
                    if (derived%normal .or. derived%surface .or. derived%lightmap_occlusion) &
                        call apply_derived(item%parts(part), parsed%parts(part), derived, texture_files)
                end if
                item%parts(part)%file_surface_ao = occlusion_bound
                item%parts(part)%surface_ao = occlusion_bound
                if(observing_images().and.occlusion_named.and.parsed%parts(part)%occlusion_mix) then
                    associate(src=>parsed%parts(part),dst=>item%parts(part))
                        call mix_input(dst%mix_inputs,src%occlusion_path,src%occlusion_bytes)
                        call mix_input(dst%mix_inputs,src%surface_path,src%surface_bytes)
                        dst%mix_watch=dst%mix_inputs
                        if(.not.occlusion_bound.and.old_slot>0) then
                            if(part<=size(self%loaded(old_slot)%parts)) &
                                call keep_mix(dst,self%loaded(old_slot)%parts(part))
                        end if
                    end associate
                end if
            end do
            ! Was ausgestanzt oder durchsichtig ist, bleibt in jeder Stufe fein; bei ALPHA_AUTO (OBJ) steht das
            ! erst jetzt fest, mit dem Bild. Eine Stufe, die danach nichts mehr spart, entfällt.
            kept = 0
            do level = 1, size(levels)
                do part = 1, size(item%parts)
                    if (item%parts(part)%transparent .or. item%parts(part)%surface(4) > 0.0_c_float) then
                        levels(level)%first(part) = item%parts(part)%first_index
                        levels(level)%count(part) = item%parts(part)%index_count
                    end if
                end do
                if (kept == 0) then
                    if (sum(levels(level)%count) >= sum(item%parts%index_count)) cycle
                else
                    if (sum(levels(level)%count) >= sum(levels(kept)%count)) cycle
                end if
                kept = kept + 1
                if (kept < level) levels(kept) = levels(level)
            end do
            if (kept < size(levels)) levels = levels(:kept)
            ! Ab hier scheitert der Bau nicht mehr: Erst jetzt ändern sich Zustände außerhalb von item.
            if (allocated(parsed%skeleton)) then
                if (present(deferred)) then
                    call move_alloc(pending, self%open_edits)
                else
                    if (allocated(pending)) call self%clip_sources%publish_edits(edits_file_of(path), pending)
                    call self%clip_sources%note_built(path, edits_file_of(path))
                end if
                ! Abläufe der in <Modell>.model genannten Quellen auf dieses Gerüst legen, bevor Hülle und
                ! Scharniere sie sehen. Die Quelle wird je Lauf einmal gelesen; die Abläufe kommen als Verweise.
                if (self%clip_sources%has_sources(path)) then
                    call move_alloc(parsed%skeleton%clips, base%clips)
                    call self%clip_sources%merge_into(path, base, remember=.not. present(deferred))
                    call move_alloc(base%clips, parsed%skeleton%clips)
                else
                    call self%clip_sources%merge_into(path, parsed%skeleton, remember=.not. present(deferred))
                end if
                item%skeleton = parsed%skeleton
                item%pose_size = matrix_count(parsed%skeleton)
                call load_enter(bounds_watch, LOAD_TIME_BOUNDS)
                call system_clock(bound_started)
                ! Ohne Teile (Animationsbibliothek) gibt es nichts zu umhüllen: Hülle 0, ohne die Posen aller Abläufe.
                if (size(parsed%parts) > 0) item%bound = animated_bound(parsed)
                call system_clock(bound_finished)
                self%bound_seconds = self%bound_seconds + real(bound_finished - bound_started, real64) / real(clock_rate, real64)
                call load_leave(bounds_watch)
                item%low = -item%bound
                item%high = item%bound
                ! Quader je Knoten: Die Eckpunkte starrer Teile liegen im Raum ihres Knotens.
                do part = 1, size(parsed%parts)
                    if (parsed%parts(part)%skin > 0 .or. parsed%parts(part)%node <= 0) cycle
                    associate (first => parsed%parts(part)%first_index, count => parsed%parts(part)%index_count)
                        if (count <= 0) cycle
                        call item%node_boxes%include(parsed%parts(part)%node, &
                                                     parsed%mesh%vertices(1:3, parsed%mesh%indices(first + 1:first + count) + 1))
                    end associate
                end do
            else if (.not. present(deferred)) then
                ! Ohne Gerüst wirken Nachbesserungen und Quellen nicht; gebaut ist trotzdem mit ihrem Stand.
                call self%clip_sources%note_built(path, edits_file_of(path))
                call self%clip_sources%note_sources(path)
            end if
            if (allocated(parsed%skeleton)) then
                continue
            else if (size(parsed%mesh%vertices, 2) == 0) then
                ! Ohne Eckpunkte ein Punkt im Ursprung: Hülle 0, low, high und center 0, keine Kollisionsdreiecke
                ! (wie bei Modellen mit Gerüst bleiben collision_points und collision_indices ungesetzt).
            else
                ! Die Kugel sitzt in der Mitte des Modells, nicht in seinem Ursprung: Szenen aus anderen Werkzeugen
                ! legen oft alle Teile mit dem Ursprung der ganzen Szene ab.
                call load_enter(bounds_watch, LOAD_TIME_BOUNDS)
                item%low = minval(parsed%mesh%vertices(1:3, :), dim=2)
                item%high = maxval(parsed%mesh%vertices(1:3, :), dim=2)
                item%center = 0.5_c_float * (item%low + item%high)
                item%bound = sqrt(max(0.0_c_float, maxval((parsed%mesh%vertices(1, :) - item%center(1))**2 &
                                                          + (parsed%mesh%vertices(2, :) - item%center(2))**2 &
                                                          + (parsed%mesh%vertices(3, :) - item%center(3))**2)))
                call load_leave(bounds_watch)
                item%collision_points = parsed%mesh%vertices(1:3, :)
                item%collision_indices = parsed%mesh%indices(:fine_indices)
                ! Vorbau und Kollisionsgeometrie stammen aus demselben unveränderten Auftrag.
                ! Höhenänderungen dürfen ihn nicht übernehmen: Sie ändern die Importgeometrie.
                if(.not.allocated(file_heights)) call move_alloc(parsed%collision_tree,item%collision_tree)
            end if
            item%has_transparent_part = any(item%parts%transparent)
            allocate (character(len=len(path) + 256) :: load_line)
            write (load_line, '(3a, i0, a, i0, a, i0, a, f0.1, a)') "Modell geladen: ", path, " (", fine_indices / 3, &
                " Dreiecke, ", size(parsed%mesh%vertices, 2), " Vertices, ", size(parsed%parts), " Materialien, ", &
                1.0e3 * real(finished - started) / real(clock_rate), " ms)"
            if (report_detail) then
                ! Beim Kandidaten gehört erst der übernommene Bau in die F6-Meldung.
                if (present(deferred)) then
                    call move_alloc(load_line, self%open_message)
                    self%open_triangles = fine_indices / 3
                    self%open_seconds = real(finished - started, real64) / real(clock_rate, real64)
                else
                    call report_reloaded(load_line, fine_indices / 3, real(finished - started, real64) / real(clock_rate, real64))
                end if
            else
                load_kind = LOAD_NOTE_MODEL
                if (index(path, "#mesh") > 0) load_kind = LOAD_NOTE_PART
                if (made) load_kind = LOAD_NOTE_MADE
                ! Netzgröße einschließlich Stufen, ohne Texturen und Gerüst; keine Kopie des Netzes.
                call system_clock(finished)
                call note_load(load_kind, load_line, 4_int64 * (size(parsed%mesh%vertices, kind=int64) + &
                    size(parsed%mesh%indices, kind=int64)), real(finished - started, real64) / real(clock_rate, real64))
            end if
            if (present(deferred)) then
                self%open_programs = programmed_parts
            else
                self%uv_programs%built = self%uv_programs%built + programmed_parts
            end if
        end if dressing
        if (.not. ok) then
            call release_model_mesh(self%device, item)
            if(allocated(file_heights)) then
                do part=1,size(file_heights)
                    call self%heights%maps%drop(file_heights(part)%id)
                end do
            end if
            item = model()
        end if
        if (.not. ok .and. .not. present(reloaded)) then
            if (size(levels) > 0) levels = levels(:0)
            item%mesh = self%cube
            allocate (item%parts(1))
            item%parts(1)%index_count = self%cube%index_count
            item%parts(1)%texture = texture_files%placeholder()
            item%parts(1)%file_texture = item%parts(1)%texture
            item%parts(1)%material = ""
            item%parts(1)%normal_texture = texture_files%flat_normal()
            item%parts(1)%surface_texture = texture_files%white()
            ! Grund für compose_part (ein Satz oder Tausch am Ersatzwürfel kehrt hierher zurück).
            item%parts(1)%file_normal = item%parts(1)%normal_texture
            item%parts(1)%file_surface_map = item%parts(1)%surface_texture
            ! Halbe Raumdiagonale des Ersatzwürfels mit Kantenlänge 1.
            item%bound = 0.5_c_float * sqrt(3.0_c_float)
            item%low = -0.5_c_float
            item%high = 0.5_c_float
        end if
        ! Was der Vorladethread für dieses Modell entpackt hat und der Bau nicht abgeholt hat, fällt jetzt, auch wenn das
        ! Modell nicht ladbar war (Ersatzwürfel).
        if (prefetched_source) call prefetch_release_held()
        if(ok.and.observing_images()) then
            do part=1,size(item%parts)
                associate(dst=>item%parts(part))
                    block
                        integer :: channel
                        do channel=1,size(dst%texture_ids)
                            call texture_files%remember_image(dst%texture_ids(channel),channel,dst%built_images)
                        end do
                    end block
                end associate
            end do
        end if
        texture_files%for_models = previously_for_models
        call end_images()

    end subroutine build

    ! Die Mischart eines Teils als Nummer (1 opaque: Ausgestanztes der Datei bleibt, 2 alpha, 3 add, 4..7 die
    ! Zielmischungen 1..4 wie entity_blend_mode); 0 lässt den Teil, wie er ist. Eine Abbildung für model_set_blend
    ! (api_models) und die Mischart als Regel vor dem Laden (build). Die Fassung je Entity
    ! (entity_blend_batch) setzt einen Zeichenauftrag statt des Teils und lässt deckend auf deckend unverändert.
    pure subroutine set_part_blend(part, code)
        type(model_part), intent(inout) :: part
        integer, intent(in) :: code

        if (code < 1 .or. code > 7) return
        part%destination_blend = max(0, code - 3)
        part%transparent = code /= 1
        part%additive = code == 3
        part%surface(4) = merge(part%file_cutoff, 0.0_c_float, code == 1)
    end subroutine set_part_blend

    ! Die Nummer einer Mischart der Skript-API (set_part_blend), 0 für einen unbekannten oder leeren Text.
    pure integer function blend_mode_code(mode) result(code)
        character(len=*), intent(in) :: mode

        select case (mode)
        case ("opaque"); code = 1
        case ("alpha"); code = 2
        case ("add"); code = 3
        case ("multiply"); code = 4
        case ("multiply2"); code = 5
        case ("multiply-add"); code = 6
        case ("screen"); code = 7
        case default; code = 0
        end select
    end function blend_mode_code

    ! Die Regeln der UV-Programme für die Teile des gelesenen Modells, je Teil der Vierer für den Shader. Was am
    ! Modell nicht passt, weist es ab: fehlende Eingabe (UV-Lage, _UV_COLOR/_UV_NORMAL ohne set-model-uv-inputs), ein
    ! Programm auf einer Karte mit eigener UV-Wahl, uv_scroll auf einem Teil mit Programm (auch die Eingaben der
    ! Eckpunktprogramme), sample ohne Abhängigkeitskarte und basis ohne Tangenten. dependent_maps nennt je Teil, der
    ! sample liest, die Karte (sonst image nicht angelegt). Automatische Stufen entfallen für solche Modelle (build).
    ! Dazu das Farbprogramm der Materialregel: Teilkarten für map 3..5 (Glanzstärke, Glanzfarbe, Emission) muss der
    ! Teil haben, sample 1/2 verlangt die Programmkarte (sampled_maps(k, Teil)), final nicht auf einem unbeleuchteten
    ! Teil. Dasselbe für das Lichtprogramm (map, sample, cube), dazu weder auf einem unbeleuchteten noch auf einem
    ! addierenden Teil (dort gibt es kein Licht der Engine); was nicht in die Ströme der Spezialisierung passt, weist
    ! describe ab.
    ! cube verlangt den Würfel (cube_maps(Teil)); attribute k der Eckpunktprogramme verlangt _MP_k am Primitiv (mit
    ! set-model-uv-inputs … {:attributes true}). skin-direction liest xyz von _MP_0/1 mit Haut; erst diese Wahl
    ! erlaubt model auf Haut. Rohe attribute bleiben dort abgewiesen.
    ! Ein deckend gezeichnetes Teil mit :scene-depth wird abgewiesen (nur durchscheinend: blend oder add; eine
    ! Mischart als Regel vor dem Laden geht der Datei vor).
    ! reads_attributes: ob irgendein Teil Attribute braucht; reads_skin_directions: ob der Weltmatrixträger nötig ist.
    ! shadow_words je Teil das Wort 9 seines Schattens (0 ohne Programm der Maske).
    subroutine describe_programs(self, path, parsed, program_maps, dependent_maps, ok, error, sampled_maps, cube_maps, &
                                 reads_attributes, reads_skin_directions, shadow_words)
        class(model_cache), intent(in) :: self
        character(len=*), intent(in) :: path
        type(source_model), intent(in) :: parsed
        integer(c_int32_t), allocatable, intent(out) :: program_maps(:, :), shadow_words(:)
        type(uv_dependent_map), allocatable, intent(out) :: dependent_maps(:), sampled_maps(:, :), cube_maps(:, :)
        logical, intent(out) :: ok, reads_attributes, reads_skin_directions
        character(len=:), allocatable, intent(out) :: error
        character(len=*), parameter :: NAMES(5) = [character(len=10) :: "TEXCOORD_0", "TEXCOORD_1", "TEXCOORD_2", &
                                                   "_UV_COLOR ", "_UV_NORMAL"]
        character(len=*), parameter :: PART_MAPS(3:5) = [character(len=13) :: "Glanzstärke", "Glanzfarbe", "Emission"]
        character(len=:), allocatable :: material
        type(uv_dependent_map) :: wanted
        logical :: found, final, skin_directions, through
        integer :: part, maps, inputs, k, reads, vertex_reads, light_reads, wish
        integer :: sample_layers(2)
        allocate (program_maps(UV_PART_WORDS, size(parsed%parts)), dependent_maps(size(parsed%parts)), &
                  sampled_maps(2, size(parsed%parts)), cube_maps(2, size(parsed%parts)))
        program_maps = 0
        allocate (shadow_words(size(parsed%parts)))
        shadow_words = 0
        ok = .false.
        reads_attributes = .false.
        reads_skin_directions = .false.
        do part = 1, size(parsed%parts)
            material = ""
            if (allocated(parsed%parts(part)%material)) material = parsed%parts(part)%material
            call self%uv_programs%describe(path, material, program_maps(:, part), maps, inputs, error, reads, final, &
                                           vertex_reads, light_reads, sample_layers, shadow_words(part))
            if (len(error) > 0) return
            if (maps == 0) cycle
            ! Die Szenentiefe ist die Tiefe nach dem deckenden Durchgang; ein deckender Teil kann die Tiefe, in die
            ! er schreibt, nicht zugleich lesen. :scene-depth verlangt deshalb eine durchscheinende Mischart (blend oder
            ! add); ALPHA_AUTO ohne ausdrückliche Deckkraft gilt hier als deckend, weil das Bild erst später entscheidet.
            ! Eine Mischart als Regel vor dem Laden (set-model-blend-rule) geht der Datei vor: Der Bau
            ! setzt sie, bevor etwas gezeichnet wird.
            if (btest(program_maps(UV_PART_COLOR, part), UV_PART_SCENE_DEPTH_BIT)) then
                wish = blend_wish(plain_model_path(path), material)
                if (wish > 0) then
                    through = wish == 2 .or. wish == 3
                else
                    through = parsed%parts(part)%additive .or. parsed%parts(part)%alpha_mode == ALPHA_BLEND .or. &
                              (parsed%parts(part)%alpha_mode == ALPHA_AUTO .and. &
                               parsed%parts(part)%opacity < 1.0_c_float)
                end if
                if (.not. through) then
                    error = "Materialregel: :scene-depth auf einem deckend gezeichneten Teil; die Szenentiefe lesen " // &
                            "nur durchscheinend gezeichnete Teile (Mischart blend oder add)"
                    return
                end if
            end if
            ! Ein Lichtprogramm braucht das Licht der Engine.
            if (btest(maps, 7)) then
                if (parsed%parts(part)%unlit) then
                    error = "Lichtprogramm des Materials „" // material // "“ auf einem unbeleuchteten Teil " // &
                            "(KHR_materials_unlit)"
                    return
                end if
                if (parsed%parts(part)%additive) then
                    error = "Lichtprogramm des Materials „" // material // "“ auf einem addierenden Teil (blend add)"
                    return
                end if
                if (.not. reads_present(light_reads, "Lichtprogramm")) return
            end if
            if (btest(maps, 6)) then
                if (.not. reads_present(reads, "Farbprogramm")) return
                if (final .and. parsed%parts(part)%unlit) then
                    error = "Farbprogramm des Materials „" // material // "“ gibt final aus, der Teil ist unbeleuchtet " // &
                            "(KHR_materials_unlit)"
                    return
                end if
            end if
            if (btest(maps, 6) .or. btest(maps, 7)) then
                skin_directions = iand(vertex_reads, sum(UV_READS_SKIN_DIRECTION)) /= 0
                if (parsed%parts(part)%skin > 0) then
                    ! skin-direction öffnet nur diesen Eingang samt model, niemals rohe attribute auf Haut.
                    if (iand(vertex_reads, sum(UV_READS_ATTRIBUTE)) /= 0 .or. &
                        (iand(vertex_reads, UV_READS_MODEL) /= 0 .and. .not. skin_directions)) then
                        error = "Eckpunktprogramm des Materials „" // material // "“ liest attribute oder model auf " // &
                                "einem Teil mit Haut (nicht in v1)"
                        return
                    end if
                else if (skin_directions) then
                    error = "Eckpunktprogramm des Materials „" // material // "“ liest skin-direction ohne Haut"
                    return
                end if
                reads_skin_directions = reads_skin_directions .or. skin_directions
                do k = 0, 1
                    if (iand(vertex_reads, UV_READS_SKIN_DIRECTION(k)) == 0) cycle
                    reads_attributes = .true.
                    if (btest(parsed%parts(part)%attribute_present, k)) cycle
                    error = "Eckpunktprogramm des Materials „" // material // "“ liest skin-direction " // achar(48 + k) // &
                            ", das Primitiv hat kein _MP_" // achar(48 + k) // &
                            " (oder set-model-uv-inputs … {:attributes true} fehlt)"
                    return
                end do
                do k = 0, 3
                    if (iand(vertex_reads, UV_READS_ATTRIBUTE(k)) == 0) cycle
                    reads_attributes = .true.
                    if (btest(parsed%parts(part)%attribute_present, k)) cycle
                    error = "Eckpunktprogramm des Materials „" // material // "“ liest attribute " // achar(48 + k) // &
                            ", das Primitiv hat kein _MP_" // achar(48 + k) // &
                            " (oder set-model-uv-inputs … {:attributes true} fehlt)"
                    return
                end do
            end if
            do k = 1, size(NAMES)
                if (iand(inputs, 2**(k - 1)) == 0 .or. iand(parsed%parts(part)%uv_present, 2**(k - 1)) /= 0) cycle
                error = "UV-Programm des Materials „" // material // "“ verlangt " // trim(NAMES(k)) // &
                        ", das Primitiv hat keine"
                if (k >= 4) error = error // " (oder set-model-uv-inputs fehlt)"
                return
            end do
            if (iand(maps, parsed%parts(part)%map_custom) /= 0) then
                error = "UV-Programm des Materials „" // material // "“ auf einer Karte mit eigener UV-Lage oder " // &
                        "Transformation (set-model-material-uvs)"
                return
            end if
            if (any(parsed%parts(part)%uv_scroll /= 0.0_c_float)) then
                error = "UV-Programm des Materials „" // material // "“ zusammen mit uv_scroll"
                return
            end if
            ! basis braucht die Tangenten der Datei (set-model-full-materials); ohne sie gäbe es keine Basis.
            ! Dasselbe für from-basis.
            if (iand(inputs, ior(UV_USES_BASIS, UV_USES_FROM_BASIS)) /= 0 .and. &
                .not. allocated(parsed%mesh%tangents)) then
                error = "UV-Programm des Materials „" // material // "“ liest basis, das Modell hat keine Tangenten " // &
                        "(TANGENT mit set-model-full-materials)"
                return
            end if
            if (iand(inputs, UV_USES_SAMPLE) /= 0) then
                call self%uv_programs%get_dependent(path, material, wanted, found)
                if (found) found = len(wanted%image) > 0
                if (.not. found) then
                    error = "UV-Programm des Materials „" // material // "“ liest sample 0 ohne Abhängigkeitskarte " // &
                            "(set-model-dependent-map)"
                    return
                end if
                dependent_maps(part) = wanted
            end if
        end do
        ok = .true.
        error = ""

    contains

        ! Für Farb- und Lichtprogramm: Teilkarten für map 3..5 (Glanzstärke, Glanzfarbe, Emission) hat der Teil,
        ! Programmkarten für sample 1/2 und der Würfel für cube sind gesetzt (dann in sampled_maps und cube_maps des
        ! Teils). Sonst error und falsch.
        logical function reads_present(wanted_reads, label) result(present_all)
            integer, intent(in) :: wanted_reads
            character(len=*), intent(in) :: label
            logical :: present_map
            integer :: j
            present_all = .false.
            do j = 3, 5
                if (iand(wanted_reads, UV_READS_MAP(j)) == 0) cycle
                present_map = .false.
                select case (j)
                case (3)
                    if (allocated(parsed%parts(part)%specular_path)) &
                        present_map = len(parsed%parts(part)%specular_path) > 0
                case (4)
                    if (allocated(parsed%parts(part)%specular_color_path)) &
                        present_map = len(parsed%parts(part)%specular_color_path) > 0
                case default
                    if (allocated(parsed%parts(part)%emissive_path)) &
                        present_map = len(parsed%parts(part)%emissive_path) > 0
                end select
                if (.not. present_map) then
                    error = label // " des Materials „" // material // "“ liest map " // achar(48 + j) // &
                            " (" // trim(PART_MAPS(j)) // "), der Teil hat diese Karte nicht (set-model-full-materials?)"
                    return
                end if
            end do
            do j = 1, 2
                if (iand(wanted_reads, UV_READS_SAMPLE(j)) == 0) cycle
                call self%uv_programs%get_program_map(path, material, j, wanted, found)
                if (found) found = len(wanted%image) > 0
                if (.not. found) then
                    error = label // " des Materials „" // material // "“ liest sample " // achar(48 + j) // &
                            " ohne Programmkarte (set-model-program-map)"
                    return
                end if
                ! Liest das Programm eine Schicht, die das Schichtbild nicht hat, sähe es still die letzte.
                if (sample_layers(j) > uv_map_layers(wanted%image)) then
                    error = label // " des Materials „" // material // "“ liest sample " // achar(48 + j) // &
                            " Schicht " // achar(47 + sample_layers(j)) // ", die Programmkarte hat " // &
                            achar(48 + uv_map_layers(wanted%image)) // " (set-model-program-map … :image [a b …])"
                    return
                end if
                sampled_maps(j, part) = wanted
            end do
            ! cube 3 und cube 4 lesen die Würfel (Programmkarten 3 und 4). Beide teilen eine Bindung (SDL
            ! erlaubt 16 Sampler je Stufe), deshalb muss ihr Samplerzustand übereinstimmen.
            if (iand(wanted_reads, UV_READS_CUBE) /= 0) then
                call self%uv_programs%get_program_map(path, material, UV_CUBE_MAP, wanted, found)
                if (found) found = len(wanted%image) > 0
                if (.not. found) then
                    error = label // " des Materials „" // material // "“ liest cube 3 ohne Würfel " // &
                            "(set-model-program-map … 3)"
                    return
                end if
                cube_maps(1, part) = wanted
            end if
            if (iand(wanted_reads, UV_READS_CUBE2) /= 0) then
                call self%uv_programs%get_program_map(path, material, UV_CUBE_MAP2, wanted, found)
                if (found) found = len(wanted%image) > 0
                if (.not. found) then
                    error = label // " des Materials „" // material // "“ liest cube 4 ohne zweite Würfelkarte " // &
                            "(set-model-program-map … 4)"
                    return
                end if
                cube_maps(2, part) = wanted
            end if
            if (allocated(cube_maps(1, part)%image) .and. allocated(cube_maps(2, part)%image)) then
                if (cube_maps(1, part)%color_space /= cube_maps(2, part)%color_space .or. &
                    (cube_maps(1, part)%nearest .neqv. cube_maps(2, part)%nearest) .or. &
                    (cube_maps(1, part)%mips .neqv. cube_maps(2, part)%mips) .or. &
                    (map_mip_nearest(cube_maps(1, part)) .neqv. map_mip_nearest(cube_maps(2, part))) .or. &
                    cube_maps(1, part)%anisotropy /= cube_maps(2, part)%anisotropy) then
                    error = label // " des Materials „" // material // "“ liest zwei Würfel mit verschiedenem " // &
                            "Samplerzustand; beide teilen eine Bindung, Farbraum, Filter, Mips, Mipfilter und " // &
                            "Anisotropie müssen übereinstimmen."
                    return
                end if
            end if
            present_all = .true.
        end function reads_present
    end subroutine describe_programs

    ! Hängt die Indizes der gerechneten Stufen (parsed%lods) hinter die des feinen Netzes und nennt in levels je
    ! Stufe und Teil den Bereich im gemeinsamen Feld. Ein Teil, der in einer Stufe so viele Indizes hat wie in der
    ! vorigen, ist dort unverändert (jeder Kollaps nimmt seinem Teil mindestens ein Dreieck) und zeigt auf deren
    ! Bereich, statt ihn zu wiederholen: So kosten Teile, die fein bleiben, keinen Speicher.
    subroutine append_lods(parsed, levels)
        type(source_model), intent(inout) :: parsed
        type(built_level), allocatable, intent(out) :: levels(:)

        integer(c_int32_t), allocatable :: joined(:)
        integer :: count, parts, level, part, total, before_first, before_count, at

        count = 0
        if (allocated(parsed%lods)) count = min(size(parsed%lods), DETAIL_LEVELS)
        parts = size(parsed%parts)
        allocate (levels(count))
        total = size(parsed%mesh%indices)
        do level = 1, count
            associate (lod => parsed%lods(level))
                allocate (levels(level)%first(parts), levels(level)%count(parts))
                levels(level)%error = lod%error
                do part = 1, parts
                    if (level == 1) then
                        before_first = parsed%parts(part)%first_index
                        before_count = parsed%parts(part)%index_count
                    else
                        before_first = levels(level - 1)%first(part)
                        before_count = levels(level - 1)%count(part)
                    end if
                    if (lod%index_count(part) == before_count) then
                        levels(level)%first(part) = before_first
                        levels(level)%count(part) = before_count
                    else
                        levels(level)%first(part) = total
                        levels(level)%count(part) = lod%index_count(part)
                        total = total + lod%index_count(part)
                    end if
                end do
            end associate
        end do
        if (total == size(parsed%mesh%indices)) return
        allocate (joined(total))
        at = size(parsed%mesh%indices)
        joined(:at) = parsed%mesh%indices
        do level = 1, count
            associate (lod => parsed%lods(level))
                do part = 1, parts
                    if (levels(level)%first(part) /= at) cycle
                    if (levels(level)%count(part) == 0) cycle
                    joined(at + 1:at + lod%index_count(part)) = &
                        lod%indices(lod%first_index(part) + 1:lod%first_index(part) + lod%index_count(part))
                    at = at + lod%index_count(part)
                end do
            end associate
        end do
        call move_alloc(joined, parsed%mesh%indices)
    end subroutine append_lods

    ! Mitte des Quaders um die Eckpunkte, die der Teil part benutzt; der Ursprung, wenn er keine hat.
    pure function part_center(parsed, part) result(center)
        type(source_model), intent(in) :: parsed
        integer, intent(in) :: part
        real(c_float) :: center(3)

        real(c_float) :: low(3), high(3)
        integer :: i, vertex

        center = 0.0_c_float
        if (parsed%parts(part)%index_count <= 0) return
        low = huge(1.0_c_float)
        high = -huge(1.0_c_float)
        do i = parsed%parts(part)%first_index + 1, parsed%parts(part)%first_index + parsed%parts(part)%index_count
            vertex = parsed%mesh%indices(i) + 1
            low = min(low, parsed%mesh%vertices(1:3, vertex))
            high = max(high, parsed%mesh%vertices(1:3, vertex))
        end do
        center = 0.5_c_float * (low + high)
    end function part_center

    ! Bietet ein Modell an, das nicht aus einer Datei kommt (Stücke eines Geländes): Wer als Nächstes das Modell
    ! mit dem Namen path verlangt, bekommt dieses. Der Name darf keiner Datei gehören.
    subroutine offer_model(path, made, allow_details)
        character(len=*), intent(in) :: path
        type(source_model), intent(in) :: made
        logical, intent(in), optional :: allow_details

        offered_details=.false.
        if(present(allow_details)) offered_details=allow_details
        offered_path = path
        offered = made
    end subroutine offer_model

    subroutine report(self)
        class(model_cache), intent(in) :: self

        character(len=:), allocatable :: sources

        ! Was vom Nachladen noch auf seine Summenzeile wartet.
        call report_scene_parts(flush=.true.)
        print '(a, i0, a, i0, a, i0, a, i0, a)', "Modelle: ", self%requests, " Anfragen, ", &
            self%loaded_count - self%fallbacks, " geladen, ", self%cache_hits, " aus dem Cache, ", self%fallbacks, " Ersatz"
        print '(a, f0.6, a)', "Bewegte Modellhüllen: ", self%bound_seconds, " s"
        sources = self%clip_sources%summary()
        if (len(sources) > 0) print '(a)', sources
    end subroutine report

    ! Gibt alle Meshes frei; vor game_window%close aufrufen. Die Texturen gehören dem Textur-Cache.
    subroutine destroy(self)
        class(model_cache), intent(inout) :: self

        integer :: i

        call self%close_model(.false.)
        do i = 1, self%loaded_count
            if (.not. allocated(self%sources(i)%path)) cycle
            ! Die Buffer einer automatischen Stufe gehören ihrem Eigner.
            if (self%sources(i)%owner > 0) cycle
            ! Ersatzmodelle teilen sich das Mesh des Würfels; es wird unten einmal freigegeben.
            call release_file_heights(self,self%loaded(i))
            if (.not. same_buffers(self%loaded(i)%mesh, self%cube)) call release_model_mesh(self%device, self%loaded(i))
        end do
        if(allocated(self%height_watches)) deallocate(self%height_watches)
        call self%height_gpu%destroy(self%device)
        call self%heights%destroy()
        call self%parallax%destroy()
        call self%uv_programs%destroy()
        call self%map_samplers%clear()
        call clear_model_file_rules()
        call release_mesh(self%device, self%cube)
        self%loaded_count = 0
        self%device = c_null_ptr
    end subroutine destroy

    pure function same_buffers(a, b) result(same)
        use, intrinsic :: iso_c_binding, only: c_associated
        type(gpu_mesh), intent(in) :: a, b
        logical :: same

        same = c_associated(a%vertex_buffer, b%vertex_buffer)
    end function same_buffers

    ! ---------------------------------------------------------------- Netz aus dem Skript (api_meshes.f90)

    ! Warum das Modell auf dem Platz index nicht bearbeitet werden kann; leer, wenn es geht. Bearbeitet wird genau
    ! der Vertex- und Indexbuffer von mesh; Stufen hängen an anderen Bereichen und folgten nicht.
    function edit_refusal(self, index) result(reason)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index
        character(len=:), allocatable :: reason

        reason = ""
        if (.not. self%is_loaded(index)) then
            reason = "Modell nicht geladen"
        else if (index == self%open_index) then
            reason = "Material wird neu angewandt"
        else if (self%sources(index)%fallback) then
            reason = "Ersatzwürfel (Datei nicht ladbar)"
        else if (self%sources(index)%owner > 0) then
            reason = "automatische Detailstufe"
        else if (self%sources(index)%lod_count > 0) then
            reason = "Modell mit automatischen Detailstufen"
        else if (self%loaded(index)%mesh%index_count <= 0 .or. self%loaded(index)%mesh%vertex_count <= 0) then
            reason = "Modell ohne Netz"
        end if
    end function edit_refusal

    ! Ob das Modell weiter genau seinen Vertex- und Indexbuffer zeichnet (keine Stufen); billig genug für jede Prüfung
    ! eines Eintrags.
    pure logical function edit_allowed(self, index) result(allowed)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index

        allowed = .false.
        if (index == self%open_index) return
        if (.not. self%is_loaded(index)) return
        if (self%sources(index)%fallback .or. self%sources(index)%owner > 0 .or. self%sources(index)%lod_count > 0) return
        allowed = .true.
    end function edit_allowed

    ! Liest die Datei des Modells noch einmal mit denselben Pfadregeln wie build und
    ! prüft, dass sie dasselbe Netz ergibt: Eckpunkte, Indizes und Teile wie im geladenen gpu_mesh. So bekommt die
    ! Bearbeitung ihre CPU-Kopie ohne zweite Ladelogik und ohne Kopie beim gewöhnlichen Laden.
    logical function load_edit_geometry(self, index, parsed, error) result(ok)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index
        type(source_model), intent(out) :: parsed
        character(len=:), allocatable, intent(out) :: error

        character(len=:), allocatable :: path
        integer :: inputs_mode

        ok = .false.
        error = self%edit_refusal(index)
        if (len(error) > 0) return
        path = self%sources(index)%path
        if (.not. file_is_built(self, index)) then
            error = "Datei seit dem Laden geändert oder kein Modell aus einer Datei"
            return
        end if
        inputs_mode = self%path_rules%get(path, RULE_UV_INPUTS)
        if (.not. load_model_file(path, parsed, error, full_materials=self%path_rules%get(path, RULE_FULL_MATERIALS) == 1, &
                                  material_uvs=self%path_rules%get(path, RULE_MATERIAL_UVS) == 1, &
                                  uv_programs=self%uv_programs%has_programs(path), uv_attributes=btest(inputs_mode, 0), &
                                  raw_weights=raw_skin_of(self, path), program_attributes=btest(inputs_mode, 1), &
                                  keep_nodes=self%path_rules%get(path, RULE_KEEP_NODES) == 1, &
                                  source_normals=self%path_rules%get(path, RULE_SOURCE_NORMALS) == 1)) then
            if (len(error) == 0) error = "Datei nicht lesbar"
            error = "kein Modell aus einer Datei: " // error
            return
        end if
        if (size(parsed%mesh%vertices, 2) /= self%loaded(index)%mesh%vertex_count .or. &
            size(parsed%mesh%indices) /= self%loaded(index)%mesh%index_count .or. &
            size(parsed%parts) /= size(self%loaded(index)%parts)) then
            error = "die Datei ergibt ein anderes Netz als das geladene"
            return
        end if
        error = ""
        ok = .true.
    end function load_edit_geometry

    ! Vergibt eine neue Fassung der Bearbeitung an das Modell und liefert sie (siehe model%edit_serial).
    integer function mark_edited(self, index) result(serial)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index

        serial = 0
        if (index == self%open_index) return
        if (.not. self%is_loaded(index)) return
        if (next_edit_serial == huge(next_edit_serial)) next_edit_serial = 0
        next_edit_serial = next_edit_serial + 1
        self%loaded(index)%edit_serial = next_edit_serial
        serial = next_edit_serial
    end function mark_edited

    pure integer function edit_serial_of(self, index) result(serial)
        class(model_cache), intent(in) :: self
        integer, intent(in) :: index

        serial = 0
        if (self%is_loaded(index)) serial = self%loaded(index)%edit_serial
    end function edit_serial_of

    ! Neue Hülle nach geänderten Lagen; part_centers (je Teil) nur, wenn gegeben.
    subroutine set_edit_hull(self, index, center, bound, low, high, part_centers)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index
        real(c_float), intent(in) :: center(3), bound, low(3), high(3)
        real(c_float), intent(in), optional :: part_centers(:, :)

        integer :: part

        if (index == self%open_index) return
        if (.not. self%is_loaded(index)) return
        associate (item => self%loaded(index))
            item%center = center
            item%bound = bound
            item%low = low
            item%high = high
            if (present(part_centers)) then
                do part = 1, min(size(item%parts), size(part_centers, 2))
                    item%parts(part)%center = part_centers(:, part)
                end do
            end if
        end associate
    end subroutine set_edit_hull

    ! Kollisionspunkte starrer Modelle (Netzkörper beim nächsten body-set-mesh, Auswahl) nach geänderten Lagen; der
    ! vorbereitete Baum gehört zur alten Lage und fällt.
    subroutine set_edit_points(self, index, points)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index
        real(c_float), intent(in) :: points(:, :)

        if (index == self%open_index) return
        if (.not. self%is_loaded(index)) return
        associate (item => self%loaded(index))
            if (allocated(item%collision_tree)) deallocate (item%collision_tree)
            if (.not. allocated(item%collision_points)) return
            if (any(shape(item%collision_points) /= shape(points))) return
            item%collision_points = points
        end associate
    end subroutine set_edit_points

    ! Neue Dreiecke: der ganze Indexbuffer (Teile hintereinander, first und count je Teil in Indizes), die Zahl der
    ! Dreiecke und bei starren Modellen die Kollisionsliste. Der vorbereitete Baum fällt.
    logical function set_edit_triangles(self, index, indices, first, count) result(ok)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in) :: first(:), count(:)

        integer :: part

        ok = .false.
        if (index == self%open_index) return
        if (.not. self%is_loaded(index)) return
        associate (item => self%loaded(index))
            if (size(first) /= size(item%parts) .or. size(count) /= size(item%parts)) return
            if (.not. replace_index_buffer(self%device, item%mesh, indices)) return
            do part = 1, size(item%parts)
                item%parts(part)%first_index = first(part)
                item%parts(part)%index_count = count(part)
                item%parts(part)%original_first = first(part)
                item%parts(part)%original_count = count(part)
            end do
            if (allocated(item%collision_indices)) item%collision_indices = indices
            if (allocated(item%collision_tree)) deallocate (item%collision_tree)
        end associate
        self%sources(index)%triangles = sum(count) / 3
        ok = .true.
    end function set_edit_triangles

    ! Neuer Zusatzpuffer (geänderte Tangenten) aus data, das dieselben Felder wie beim Laden trägt.
    logical function set_edit_extras(self, index, data) result(ok)
        class(model_cache), intent(inout) :: self
        integer, intent(in) :: index
        type(mesh_data), intent(in) :: data

        ok = .false.
        if (index == self%open_index) return
        if (.not. self%is_loaded(index)) return
        ok = replace_extras(self%device, self%loaded(index)%mesh, data)
    end function set_edit_extras

    ! Der Name eines Bilds aus der Quelle des Laders (nicht angelegt: keins).
    pure function map_text(path) result(text)
        character(len=:), allocatable, intent(in) :: path
        character(len=:), allocatable :: text

        if (allocated(path)) then
            text = path
        else
            text = ""
        end if
    end function map_text

end module models
