! Skript-API: Modelle. Die Nummer eines Modells zu seinem Pfad, seine Fernfassung und Sichtweite, und was seine
! Materialien über das Grundmodell hinaus können (Streuung, Klarlack, Samtglanz, gerichteter Glanz), für alle Teile
! eines Modells auf einmal.
module api_models
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_int8_t, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: derived_maps, only: derived_options
    use :: scatter, only: MAX_LAYERS
    use :: prefetch, only: prefetch_is_ready,prefetch_collision_at
    use :: string_map_module, only: string_map
    use :: project, only: asset_path, game_directory
    use :: model_reader, only: set_model_maps_rule, set_model_sides_rule, set_model_blend_rule
    use :: images, only: PACK_PREFIX
    use :: diffuse_models, only: diffuse_model_code
    use :: gltf_images, only: embedded_image_name, gltf_image_bytes
    use :: models, only: set_part_blend, blend_mode_code, DETAIL_LEVELS, environment_bounded, specular_bounded, &
        ENVIRONMENT_ADD, ENVIRONMENT_DOUBLE, model, DITHER_CUTOFF, PART_MAP_COLOR, PART_MAP_NORMAL, PART_MAP_SURFACE, &
        PART_MAP_EMISSION, WISH_OFF, WISH_ON, set_part_swap
    use :: animation, only: node_find
    use :: engine_world, only: BILLBOARD_VIEW
    use :: engine_world, only: camera, detail_band, greenery, scene_entities, physics, shared_text, time_tools
    use :: engine_world, only: MAX_TEXTURE_SWAPS, swap_count, swap_entity, swap_marks, swap_part, swap_texture
    use :: engine_world, only: MAX_MODELS, model_bounds, model_centers, model_high, model_low, model_draw_distance, model_far, model_far_distance, model_sway, &
        model_files, texture_files
    implicit none
    private
    integer, target :: swap_slots(MAX_TEXTURE_SWAPS)
    public :: api_model_prepare_collision,api_model_valid

    public :: api_set_model_map_sampler, api_set_model_maps, api_set_model_two_sided, api_model_part_two_sided, &
        api_set_model_blend_rule, &
        api_model_part_file_map
    public :: api_model_set_surface, api_model_part_name
    public :: api_set_derived_maps
    public :: api_set_model_full_materials, api_set_model_tangent_handedness
    public :: api_set_model_skin_weights, api_set_model_skin_normals
    public :: api_set_model_keep_nodes, api_set_model_source_normals
    public :: api_set_model_material_uvs
    public :: api_model_clip_source, api_model_clip_sources_clear, api_model_clip_sources_forget_all
    public :: api_model_clip_edits_clear, api_model_clip_edit, api_model_clip_edit_event
    public :: api_model_clip_edit_root, api_model_clip_edit_pace
    public :: api_model_clip_edit_mirror, api_model_clip_mirror_names, api_model_clip_edits_report
    public :: api_model_clip_edit_offset, api_model_clip_edit_curve
    public :: api_model_set_coat, api_model_set_detail, api_model_set_draw_distance, api_model_set_grain, &
        api_model_set_sway, &
        api_model_set_scatter, api_model_set_sheen, api_model_set_uv_scroll, api_model_set_node_billboard, api_set_detail_fade, model_number, api_model_ready, apply_model_detail, api_model_hold, &
        api_model_drop, api_release_unused_models, api_model_part_count, api_model_part_find, api_model_set_blend, &
        part_chosen, api_model_set_unlit, api_model_set_diffuse, api_model_set_texture, api_model_set_environment, api_model_set_specular, &
        api_model_set_file_environment, &
        api_entity_set_texture, forget_texture_swaps, &
        api_model_set_auto_detail, api_set_detail_tolerance, api_model_detail_count, &
        api_model_detail_triangles, api_model_detail_error, refresh_auto_detail, renew_model_details, view_model_details, prepare_view_details, view_detail_basis, &
        api_model_part_material, api_model_set_base_color, api_model_set_metal, api_model_set_roughness, &
        api_model_set_emission, api_model_set_normal_strength, api_model_set_occlusion_strength, api_model_set_alpha_cutoff, &
        api_model_set_part_scatter, api_model_set_part_coat, api_model_set_part_grain, api_model_set_part_sheen, &
        api_model_round_path, api_model_round_begin, api_model_open, api_model_close, api_model_round_end, &
        api_model_due, api_model_environment_due, api_model_can_reset, api_model_decide, api_model_open_status, api_model_reload_allowed, &
        api_model_set_part_map, api_model_rules_live, api_model_rebuild, api_model_generation, &
        api_model_part_derived
    public :: api_model_set_part_uv_scroll

    ! Automatische Detailstufen: Gewechselt wird, wo der Fehler der Stufe im Bild unter der Schwelle liegt, gerechnet
    ! für die feste Bildhöhe des Maßstabs (1440 Bildpunkte, Schwelle 1), nicht für die des Fensters: So zeigen
    ! Prüfbilder bei kleiner Größe dieselben Stufen wie das Spiel.
    real(c_float), parameter :: DETAIL_SCREEN_HEIGHT = 1440.0_c_float
    ! Der Fehler, den der Rechenkern meldet, ist ein Mittel über die Ebenen eines Eckpunkts, kein größter Abstand:
    ! An der Kugel liegt er bei 60 bis 70 % der wahren Abweichung. Die Entfernung rechnet deshalb mit dem
    ! Anderthalbfachen.
    real(c_float), parameter :: DETAIL_ERROR_FACTOR = 1.5_c_float
    ! Der Fehler misst nur Orte. Wo er 0 ist (ebene Flächen), können sich Texturkoordinaten und Farben trotzdem
    ! verschieben; als kleinster Fehler gilt deshalb dieser Anteil des Radius der Hüllkugel: Solange das Modell
    ! das Bild füllt, bleibt es fein.
    real(c_float), parameter :: DETAIL_ERROR_FLOOR = 0.002_c_float
    ! Schwelle in Bildpunkten und der Öffnungswinkel, für den die Entfernungen zuletzt gerechnet sind.
    real(c_float), save :: detail_tolerance = 1.0_c_float
    real(c_float), save :: detail_lens = -1.0_c_float

    ! Fernfassungen nach Pfad, für Modelle, die noch nicht geladen sind: Die Verbindung gilt, sobald das Modell
    ! geladen wird (apply_model_detail). So lädt das Verbinden einer ganzen Welt kein einziges Modell.
    type :: detail_link
        character(len=:), allocatable :: far_path
        real(c_float) :: distance = 0.0_c_float
    end type detail_link
    type(string_map), save :: link_by_path
    type(detail_link), allocatable, save :: links(:)
    integer, save :: link_count = 0

    ! Nur die Nebenansicht besitzt diesen vorbereiteten Satz. Pfade werden bei einer Modelländerung gelesen,
    ! die Linsenrechnung selbst bleibt ein reiner Kern ohne Zeichenketten oder Speicheranlage.
    type :: view_detail_basis
        integer :: far(MAX_MODELS) = 0
        real(c_float) :: distance(MAX_MODELS) = 0.0_c_float
        real(c_float) :: error(MAX_MODELS) = 0.0_c_float, tolerance(MAX_MODELS) = 1.0_c_float
        logical :: automatic(MAX_MODELS) = .false.
    end type view_detail_basis

    real(c_float), target, save :: part_material_values(60) = 0.0_c_float
    ! Die Meldung, dass Regeln an geladenen Modellen nur im Entwicklungsmodus gehen, steht einmal je Lauf.
    logical, save :: told_release = .false.

contains

    ! Regeln an geladenen Modellen und der Neuaufbau gibt es nur im Entwicklungsmodus; mit --release eine Zeile,
    ! einmal, wie die Zeitwerkzeuge (api_time).
    function development_allowed(name) result(flag)
        character(len=*), intent(in) :: name
        logical :: flag

        flag = time_tools
        if (flag .or. told_release) return
        told_release = .true.
        print '(2a)', name, ": Regeln an geladenen Modellen und der Neuaufbau gibt es nur im Entwicklungsmodus (ohne --release)."
    end function development_allowed

    function api_set_model_map_sampler(path, material, channel, inherit, anisotropy) result(ok)
        character(len=*), intent(in) :: path, material
        integer(c_int), intent(in) :: channel, anisotropy
        logical(c_bool), intent(in) :: inherit
        logical(c_bool) :: ok
        character(len=:), allocatable :: resolved
        ok = .false.
        if (len_trim(path) == 0) then
            print '(a)', 'Teilkarten-Sampler: leerer Modellpfad; alter Stand bleibt.'
            return
        end if
        resolved = asset_path(path)
        if (model_files%has(resolved)) then
            if (.not. model_files%rules_live(resolved)) then
                print '(3a)', 'Teilkarten-Sampler: Angabe für ', path, ' muss vor dem Laden gesetzt werden; alter Stand bleibt.'
                return
            end if
        end if
        ok = logical(model_files%map_samplers%set(resolved, material, int(channel), logical(inherit), &
                                                int(anisotropy)), c_bool)
        if (.not. ok) print '(a)', 'Teilkarten-Sampler: ungültige Angabe; alter Stand bleibt.'
    end function api_set_model_map_sampler

    ! Karten je Material als Regel vor dem Laden (model_map_rules): Bilddateien für Farbe, Normale, Oberfläche
    ! (orm gepackt wie glTF: R Verdeckung, G Rauheit, B Metall) oder drei Graubilder occlusion/rough/metal, die die
    ! Engine beim Laden zu einer Oberflächenkarte packt, und Emission. Leere Texte nennen keine Karte (die der Datei
    ! bleibt). Material leer meint das ganze Modell, ein Materialname geht vor; inherit nimmt den Satz zurück. Wie jede
    ! Regel vor dem Laden: am geladenen Modell nur mit model_rules_live (Editor, danach rebuild-model).
    ! packed sagt, dass die Oberflächenkarte schon gepackt ist (R Verdeckung, G Rauheit, B Metall, A Emissionsmaske)
    ! wie der gebackene Satz: Der Teil lädt dann im Shadermodus 2.
    function api_set_model_maps(path, material, inherit, color, normal, orm, occlusion, rough, metal, emission, packed) result(ok)
        character(len=*), intent(in) :: path, material, color, normal, orm, occlusion, rough, metal, emission
        logical(c_bool), intent(in) :: inherit, packed
        logical(c_bool) :: ok

        character(len=:), allocatable :: resolved, surface

        ok = .false.
        if (.not. rule_allowed(path, 'Karten', resolved)) return
        if (has_bar(color) .or. has_bar(normal) .or. has_bar(orm) .or. has_bar(occlusion) .or. has_bar(rough) .or. &
            has_bar(metal) .or. has_bar(emission)) then
            print '(a)', 'Karten: ein Pfad mit | ist nicht erlaubt; alter Stand bleibt.'
            return
        end if
        if (packed .and. .not. inherit .and. len_trim(orm) + len_trim(occlusion) + len_trim(rough) + len_trim(metal) == 0) then
            print '(3a)', 'Karten: ', path, ': packed ohne Oberflächenkarte (orm); alter Stand bleibt.'
            return
        end if
        surface = ''
        if (len_trim(orm) > 0) then
            surface = asset_path(trim(orm))
            if (len_trim(occlusion) + len_trim(rough) + len_trim(metal) > 0) print '(3a)', 'Karten: ', path, &
                ': orm und Einzelbilder (rough, metal, occlusion) zugleich; orm gilt.'
        else if (len_trim(occlusion) + len_trim(rough) + len_trim(metal) > 0) then
            surface = PACK_PREFIX // resolved_or_empty(occlusion) // '|' // resolved_or_empty(rough) // '|' // &
                      resolved_or_empty(metal)
        end if
        call set_model_maps_rule(resolved, trim(material), logical(inherit), resolved_or_empty(color), &
                                 resolved_or_empty(normal), surface, resolved_or_empty(emission), logical(packed))
        ok = .true.

    contains

        function resolved_or_empty(given) result(full)
            character(len=*), intent(in) :: given
            character(len=:), allocatable :: full

            full = ''
            if (len_trim(given) > 0) full = asset_path(trim(given))
        end function resolved_or_empty

        logical function has_bar(given)
            character(len=*), intent(in) :: given

            has_bar = index(given, '|') > 0
        end function has_bar
    end function api_set_model_maps

    ! Zweiseitig je Material als Regel vor dem Laden; both wahr verdoppelt die Dreiecke wie doubleSided, falsch macht
    ! auch ein doubleSided-Material einseitig, inherit nimmt die Regel zurück (die Datei entscheidet). Nur glTF.
    function api_set_model_two_sided(path, material, inherit, both) result(ok)
        character(len=*), intent(in) :: path, material
        logical(c_bool), intent(in) :: inherit, both
        logical(c_bool) :: ok

        character(len=:), allocatable :: resolved

        ok = .false.
        if (.not. rule_allowed(path, 'Zweiseitig', resolved)) return
        if (is_obj(resolved)) then
            print '(3a)', 'Zweiseitig: ', path, ' ist eine OBJ-Datei; nur glTF kennt zweiseitige Materialien.'
            return
        end if
        call set_model_sides_rule(resolved, trim(material), logical(inherit), logical(both))
        ok = .true.

    contains

        ! Ob der Pfad (ohne #meshN) eine OBJ-Datei nennt, gleich in welcher Schreibung.
        logical function is_obj(full)
            character(len=*), intent(in) :: full

            character(len=:), allocatable :: file
            integer :: marker, k, code

            file = full
            marker = index(file, '#', back=.true.)
            if (marker > 0) file = file(:marker - 1)
            do k = 1, len(file)
                code = iachar(file(k:k))
                if (code >= iachar('A') .and. code <= iachar('Z')) file(k:k) = achar(code + 32)
            end do
            is_obj = .false.
            if (len(file) >= 4) is_obj = file(len(file) - 3:) == '.obj'
        end function is_obj
    end function api_set_model_two_sided

    ! Mischart je Material als Regel vor dem Laden (Material leer für alle, Material vor Modell), mit den Arten von
    ! model_set_blend ohne „wie in der Datei“: Der Bau setzt sie am Teil wie model_set_blend gleich nach dem Laden, und
    ! die Prüfungen beim Laden sehen sie (:scene-depth verlangt blend oder add). inherit nimmt die Regel zurück (dann
    ! die Datei).
    function api_set_model_blend_rule(path, material, inherit, mode) result(ok)
        character(len=*), intent(in) :: path, material, mode
        logical(c_bool), intent(in) :: inherit
        logical(c_bool) :: ok

        character(len=:), allocatable :: resolved
        integer :: code

        ok = .false.
        code = 0
        if (.not. inherit) then
            code = blend_mode_code(mode)
            if (code == 0) then
                print '(3a)', 'Mischart: unbekannte Art "', mode, &
                    '" (opaque, alpha, add, multiply, multiply2, multiply-add oder screen); alter Stand bleibt.'
                return
            end if
        end if
        if (.not. rule_allowed(path, 'Mischart', resolved)) return
        call set_model_blend_rule(resolved, trim(material), logical(inherit), code)
        ok = .true.
    end function api_set_model_blend_rule

    ! Was die Modelldatei für den Teil (ab 1) zu „zweiseitig“ sagt, ohne Regel: 1 ja, 0 nein, -1 ohne Modell oder Teil.
    function api_model_part_two_sided(path, part) result(sided)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: part
        integer(c_int) :: sided

        type(model), pointer :: shape
        integer :: model_index

        sided = -1
        model_index = model_number(path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (part < 1 .or. part > size(shape%parts)) return
        sided = merge(1_c_int, 0_c_int, shape%parts(part)%file_two_sided)
    end function api_model_part_two_sided

    ! Das Bild, das die glb selbst dem Teil (ab 1) für die Karte channel (color, normal, surface, emission) gibt,
    ! auch wenn eine Kartenregel es ersetzt hat (model_part_map nennt das wirksame). Leer ohne Karte, Modell oder Teil.
    function api_model_part_file_map(path, part, channel) result(name)
        character(len=*), intent(in) :: path, channel
        integer(c_int), intent(in) :: part
        type(c_ptr) :: name

        type(model), pointer :: shape
        integer :: model_index, slot

        name = shared_text("")
        select case (channel)
        case ("color")
            slot = PART_MAP_COLOR
        case ("normal")
            slot = PART_MAP_NORMAL
        case ("surface")
            slot = PART_MAP_SURFACE
        case ("emission")
            slot = PART_MAP_EMISSION
        case default
            return
        end select
        model_index = model_number(path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (part < 1 .or. part > size(shape%parts)) return
        if (.not. allocated(shape%parts(part)%glb_maps(slot)%text)) return
        name = shared_text(shape%parts(part)%glb_maps(slot)%text)
    end function api_model_part_file_map

    ! Gemeinsame Abweisung der Regeln vor dem Laden (wie der Teilkarten-Sampler): leerer Pfad oder geladenes Modell ohne
    ! model_rules_live.
    function rule_allowed(path, label, resolved) result(allowed)
        character(len=*), intent(in) :: path, label
        character(len=:), allocatable, intent(out) :: resolved
        logical :: allowed

        allowed = .false.
        resolved = ''
        if (len_trim(path) == 0) then
            print '(2a)', label, ': leerer Modellpfad; alter Stand bleibt.'
            return
        end if
        resolved = asset_path(path)
        if (model_files%has(resolved)) then
            if (.not. model_files%rules_live(resolved)) then
                print '(4a)', label, ': Angabe für ', path, ' muss vor dem Laden gesetzt werden; alter Stand bleibt.'
                return
            end if
        end if
        allowed = .true.
    end function rule_allowed

    function api_model_prepare_collision(path,x,y,z) result(ok)
        character(len=*), intent(in) :: path
        real(c_float), intent(in) :: x,y,z
        logical(c_bool) :: ok
        ok=prefetch_collision_at(asset_path(path),[x,y,z],.false.)
    end function

    subroutine api_set_model_full_materials(path, enabled)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: enabled
        if (len(path) == 0) return
        call model_files%set_full_materials(asset_path(path), logical(enabled))
    end subroutine api_set_model_full_materials

    ! mode 1 interpoliertes w, 0 die Vorgabe sign(w); andere Werte gelten als Vorgabe.
    subroutine api_set_model_tangent_handedness(path, mode)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: mode
        if (len(path) == 0) return
        call model_files%set_tangent_handedness(asset_path(path), mode == 1)
    end subroutine api_set_model_tangent_handedness

    ! 1 Hautgewichte roh aus _WEIGHTS_RAW_0, sonst normiert aus WEIGHTS_0. Vor dem Laden.
    subroutine api_set_model_skin_weights(path, mode)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: mode
        if (len(path) == 0) return
        call model_files%set_skin_weights(asset_path(path), int(mode))
    end subroutine api_set_model_skin_weights

    ! 1 direkte gewichtete Hautnormalen, sonst inverse Transponierte. Vor dem Laden.
    subroutine api_set_model_skin_normals(path, mode)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: mode
        if (len(path) == 0) return
        call model_files%set_skin_normals(asset_path(path), int(mode))
    end subroutine api_set_model_skin_normals

    ! Unabhängige Ladeoptionen, beide in der Vorgabe aus.
    subroutine api_set_model_keep_nodes(path, enabled)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: enabled
        if (len(path) == 0) return
        call model_files%set_keep_nodes(asset_path(path), logical(enabled))
    end subroutine api_set_model_keep_nodes

    subroutine api_set_model_source_normals(path, enabled)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: enabled
        if (len(path) == 0) return
        call model_files%set_source_normals(asset_path(path), logical(enabled))
    end subroutine api_set_model_source_normals

    ! UV-Lage und feste Transformation je Materialkarte aus der glTF-Datei, vor dem ersten Laden.
    subroutine api_set_model_material_uvs(path, enabled)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: enabled
        if (len(path) == 0) return
        call model_files%set_material_uvs(asset_path(path), logical(enabled))
    end subroutine api_set_model_material_uvs

    ! Eine Ablaufquelle für ein Modell vormerken (Reihenfolge = Vorrang). Der Name der Quelle ist der Dateiname
    ! ohne Endung, wenn name leer bleibt. Die Quelle wird beim Bau des Modells einmal gelesen und ihre Abläufe kopiert.
    subroutine api_model_clip_source(path, source, name, positions_all)
        character(len=*), intent(in) :: path, source, name
        logical(c_bool), intent(in) :: positions_all
        if (len(path) == 0 .or. len(source) == 0) return
        call model_files%clip_sources%add_source(asset_path(path), asset_path(source), name, logical(positions_all))
    end subroutine api_model_clip_source

    ! Die Ablaufquellen eines Modells vergessen (eine geänderte oder entfernte .model).
    subroutine api_model_clip_sources_clear(path)
        character(len=*), intent(in) :: path
        if (len(path) == 0) return
        call model_files%clip_sources%clear_sources(asset_path(path))
    end subroutine api_model_clip_sources_clear

    ! Weltleeren und Projektwechsel vergessen Quellen und gelesene Gerüste.
    subroutine api_model_clip_sources_forget_all()
        call model_files%clip_sources%forget_all()
    end subroutine api_model_clip_sources_forget_all

    ! Die Nachbesserungen einer Datei mit Abläufen (<Datei>.clips) vergessen; das Skript meldet danach den neuen
    ! Stand. Gilt beim nächsten Bau eines Modells oder Lesen der Quelle (F6 baut betroffene Modelle neu).
    subroutine api_model_clip_edits_clear(path)
        character(len=*), intent(in) :: path
        if (len(path) == 0) return
        call model_files%clip_sources%clear_edits(asset_path(path))
    end subroutine api_model_clip_edits_clear

    ! Die Nachbesserung eines Ablaufs der Datei path anhängen (Felder siehe clip_edits.f90).
    subroutine api_model_clip_edit(path, name, base, derived, has_trim, trim_start, trim_end, seam, speed)
        character(len=*), intent(in) :: path, name, base
        logical(c_bool), intent(in) :: derived, has_trim
        real(c_float), intent(in) :: trim_start, trim_end, seam, speed
        if (len(path) == 0 .or. len(name) == 0) return
        call model_files%clip_sources%add_edit(asset_path(path), name, base, logical(derived), logical(has_trim), &
                                               trim_start, trim_end, seam, speed)
    end subroutine api_model_clip_edit

    ! Ein Ereignis zur zuletzt angehängten Nachbesserung des Ablaufs clip.
    subroutine api_model_clip_edit_event(path, clip, event, ordinal, has_at, at, off)
        character(len=*), intent(in) :: path, clip, event
        integer(c_int), intent(in) :: ordinal
        logical(c_bool), intent(in) :: has_at, off
        real(c_float), intent(in) :: at
        if (len(path) == 0 .or. len(clip) == 0 .or. len(event) == 0) return
        call model_files%clip_sources%add_edit_event(asset_path(path), clip, event, int(ordinal), logical(has_at), at, &
                                                     logical(off))
    end subroutine api_model_clip_edit_event

    ! Zeile root der zuletzt angehängten Nachbesserung von clip: Knoten, Weg aus der Pose (motion: Bits 1 x, 2 y,
    ! 4 z) und Gier (turn); ohne beides nur die Spur für Abfragen.
    subroutine api_model_clip_edit_root(path, clip, node, motion, turn)
        character(len=*), intent(in) :: path, clip, node
        integer(c_int), intent(in) :: motion
        logical(c_bool), intent(in) :: turn
        if (len(path) == 0 .or. len(clip) == 0 .or. len(node) == 0) return
        call model_files%clip_sources%add_edit_root(asset_path(path), clip, node, &
                                                    iand(int(motion), 7) + merge(8, 0, logical(turn)))
    end subroutine api_model_clip_edit_root

    ! Zeile pace (m/s) der zuletzt angehängten Nachbesserung von clip.
    subroutine api_model_clip_edit_pace(path, clip, natural)
        character(len=*), intent(in) :: path, clip
        real(c_float), intent(in) :: natural
        if (len(path) == 0 .or. len(clip) == 0) return
        call model_files%clip_sources%add_edit_pace(asset_path(path), clip, natural)
    end subroutine api_model_clip_edit_pace

    ! Zeile mirror der zuletzt angehängten Nachbesserung von clip (axis 1: x).
    subroutine api_model_clip_edit_mirror(path, clip, axis)
        character(len=*), intent(in) :: path, clip
        integer(c_int), intent(in) :: axis
        if (len(path) == 0 .or. len(clip) == 0) return
        call model_files%clip_sources%add_edit_mirror(asset_path(path), clip, int(axis))
    end subroutine api_model_clip_edit_mirror

    ! Zeile offset (has_at falsch) oder key der zuletzt angehängten Nachbesserung von clip: Knoten, Drehung in Grad
    ! (x, y, z wie transform.rotation), Ort in Metern; before: vor dem Spiegeln (geerbt in einem gespiegelten Ablauf).
    subroutine api_model_clip_edit_offset(path, clip, node, has_at, at, rx, ry, rz, px, py, pz, before)
        character(len=*), intent(in) :: path, clip, node
        logical(c_bool), intent(in) :: has_at, before
        real(c_float), intent(in) :: at, rx, ry, rz, px, py, pz
        if (len(path) == 0 .or. len(clip) == 0 .or. len(node) == 0) return
        if (.not. (abs(at) <= huge(at) .and. abs(rx) <= huge(rx) .and. abs(ry) <= huge(ry) .and. &
                   abs(rz) <= huge(rz) .and. abs(px) <= huge(px) .and. abs(py) <= huge(py) .and. &
                   abs(pz) <= huge(pz))) return
        call model_files%clip_sources%add_edit_offset(asset_path(path), clip, node, logical(has_at), at, &
                                                      [rx, ry, rz], [px, py, pz], logical(before))
    end subroutine api_model_clip_edit_offset

    ! Zeile curve der zuletzt angehängten Nachbesserung von clip: Schlüssel der Wertkurve name (at, value); nicht
    ! endliche Zahlen fallen weg. Zeile clip-tangents: tangent (0 keine, 1 auto, 2 flach, 3 frei, 4 gebrochen) und die
    ! Steigungen in Werteinheiten je Sekunde (bei frei gilt slope_in für beide Seiten).
    subroutine api_model_clip_edit_curve(path, clip, name, at, value, before, inherited, tangent, slope_in, slope_out)
        character(len=*), intent(in) :: path, clip, name
        real(c_float), intent(in) :: at, value
        logical(c_bool), intent(in) :: before, inherited
        integer(c_int), intent(in) :: tangent
        real(c_float), intent(in) :: slope_in, slope_out
        if (len(path) == 0 .or. len(clip) == 0 .or. len(name) == 0) return
        if (.not. (abs(at) <= huge(at) .and. abs(value) <= huge(value))) return
        if (.not. (abs(slope_in) <= huge(slope_in) .and. abs(slope_out) <= huge(slope_out))) return
        call model_files%clip_sources%add_edit_curve(asset_path(path), clip, name, at, value, logical(before), &
                                                     logical(inherited), int(tangent), slope_in, slope_out)
    end subroutine api_model_clip_edit_curve

    ! Namensregeln der Datei (Zeile mirror-names): Stücke im Wechsel links, rechts, durch Tabulator getrennt.
    subroutine api_model_clip_mirror_names(path, text)
        character(len=*), intent(in) :: path, text
        if (len(path) == 0) return
        call model_files%clip_sources%set_mirror_names(asset_path(path), text)
    end subroutine api_model_clip_mirror_names

    ! Bericht des letzten Anwendens der Nachbesserungen der Datei path ("" ohne Befund).
    function api_model_clip_edits_report(path) result(text)
        character(len=*), intent(in) :: path
        type(c_ptr) :: text
        text = shared_text("")
        if (len(path) == 0) return
        text = shared_text(model_files%clip_sources%edit_report(asset_path(path)))
    end function api_model_clip_edits_report

    subroutine api_model_set_surface(path, material, surface)
        character(len=*), intent(in) :: path, material
        integer(c_int), intent(in) :: surface
        character(len=:), allocatable :: resolved
        integer :: i, k, body, part

        if (len(path) == 0) return
        resolved = asset_path(path)
        call model_files%set_surface(resolved, material, int(surface))
        ! Namen gehören dem Kollisionsnetz: Modellfreigabe, Modellwechsel und Cacheplatz-Recycling sind unabhängig.
        do i = 1, physics%mesh_count
            if (.not. allocated(physics%meshes(i)%model_path)) cycle
            if (physics%meshes(i)%model_path /= resolved) cycle
            do k = 1, size(physics%meshes(i)%materials)
                physics%meshes(i)%materials(k)%surface = &
                    model_files%surface_for(resolved, physics%meshes(i)%materials(k)%name)
            end do
        end do
        ! Bereits Aufliegendes (auch Schlafendes) bekommt die neue Zuordnung sofort.
        do k = 1, size(physics%ground_body)
            if (.not. physics%grounded(k)) cycle
            body = physics%ground_body(k)
            if (body < 1) cycle
            if (physics%ground_revision(k) /= physics%body_revision(body)) cycle
            i = physics%mesh_index(body)
            if (i < 1) cycle
            if (.not. allocated(physics%meshes(i)%model_path)) cycle
            if (physics%meshes(i)%model_path /= resolved) cycle
            part = physics%ground_part(k)
            physics%ground_surface(k) = physics%meshes(i)%surface_of(part, physics%surface(body))
        end do
    end subroutine api_model_set_surface

    function api_model_part_name(path, part) result(name)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: part
        type(c_ptr) :: name
        type(model), pointer :: shape
        integer :: model_index

        name = shared_text("")
        model_index = model_number(path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (part < 1 .or. part > size(shape%parts)) return
        name = shared_text(shape%parts(part)%material)
    end function api_model_part_name

    ! Ein einziger vollständiger Parametersatz für global, Modell oder benanntes Material; lädt kein neues Modell.
    subroutine api_set_derived_maps(path, material, inherit, normal, surface, wrap, invert_height, &
                                    invert_roughness, blur, highpass, strength, rough_min, rough_max, contrast, &
                                    variance, metal_rule, metal, threshold, lightmap_relief, lightmap_occlusion)
        character(len=*), intent(in) :: path, material
        logical(c_bool), intent(in) :: inherit, normal, surface, wrap, invert_height, invert_roughness
        integer(c_int), intent(in) :: blur, highpass, metal_rule
        real(c_float), intent(in) :: strength, rough_min, rough_max, contrast, variance, metal, threshold, lightmap_relief
        logical(c_bool), intent(in) :: lightmap_occlusion
        type(derived_options) :: options
        character(len=:), allocatable :: resolved

        options%normal = normal
        options%surface = surface
        options%wrap = wrap
        options%invert_height = invert_height
        options%invert_roughness = invert_roughness
        options%blur = int(blur)
        options%highpass = int(highpass)
        options%strength = strength
        options%rough_min = rough_min
        options%rough_max = rough_max
        options%contrast = contrast
        options%variance = variance
        options%metal_rule = int(metal_rule)
        options%metal = metal
        options%threshold = threshold
        options%lightmap_relief = lightmap_relief
        options%lightmap_occlusion = lightmap_occlusion
        resolved = ''
        if (len(path) > 0) resolved = asset_path(path)
        call model_files%set_derived(resolved, material, options, logical(inherit), texture_files)
    end subroutine api_set_derived_maps

    ! Nummer des Modells zu einem Pfad, geladen, falls noch nicht geschehen; 0, wenn es zu viele Modelle gibt.
    function model_number(model_path) result(model_index)
        character(len=*), intent(in) :: model_path
        integer :: model_index

        model_index = model_files%index_of(asset_path(model_path), texture_files)
        if (model_index > MAX_MODELS) then
            model_index = 0
            return
        end if
        if (model_index == model_files%open_index) return
        associate (loaded => model_files%loaded_model(model_index))
            model_bounds(model_index) = loaded%bound
            model_centers(:, model_index) = loaded%center
            model_low(:, model_index) = loaded%low
            model_high(:, model_index) = loaded%high
        end associate
        if (model_far(model_index) == 0) call apply_model_detail(model_files%path_of(model_index), model_index)
    end function model_number

    subroutine api_model_set_detail(model_path, far_path, distance)
        character(len=*), intent(in) :: model_path, far_path
        real(c_float), intent(in) :: distance

        type(detail_link), allocatable :: larger(:)
        character(len=:), allocatable :: near
        integer :: found

        near = asset_path(model_path)
        ! Gemerkt wird nach Pfad; geladen wird dafür nichts.
        if (.not. link_by_path%find(near, found)) then
            if (.not. allocated(links)) allocate (links(64))
            if (link_count == size(links)) then
                allocate (larger(2 * size(links)))
                larger(:link_count) = links(:link_count)
                call move_alloc(larger, links)
            end if
            link_count = link_count + 1
            found = link_count
            call link_by_path%set(near, found)
        end if
        links(found)%far_path = ""
        links(found)%distance = 0.0_c_float
        if (len_trim(far_path) > 0 .and. distance > 0.0_c_float) then
            links(found)%far_path = asset_path(trim(far_path))
            links(found)%distance = distance
            ! Von Hand gemachte Stufen haben Vorrang: Für beide Enden der Verbindung entsteht nichts automatisch.
            call model_files%set_manual(near, .true.)
            call model_files%set_manual(links(found)%far_path, .true.)
        else
            call model_files%set_manual(near, .false.)
        end if
        ! Ein Modell, das schon geladen ist, bekommt seine Fernfassung gleich.
        if (model_files%has(near)) then
            found = model_files%index_of(near, texture_files)
            if (found <= MAX_MODELS) call apply_model_detail(near, found)
        end if
    end subroutine api_model_set_detail

    ! Gibt dem geladenen Modell model_index (Pfad wie im Cache) seine Fernfassung: die für seinen Pfad von Hand
    ! gemerkte (sie wird dabei geladen, und deren eigene Fernfassung ebenso), sonst seine automatischen Stufen.
    recursive subroutine apply_model_detail(path, model_index)
        character(len=*), intent(in) :: path
        integer, intent(in) :: model_index

        integer :: found, far_index
        logical :: linked

        linked = .false.
        if (link_count > 0) linked = link_by_path%find(path, found)
        if (linked) linked = len(links(found)%far_path) > 0
        if (.not. linked) then
            call auto_chain(model_index)
            return
        end if
        far_index = model_files%index_of(links(found)%far_path, texture_files)
        if (far_index > MAX_MODELS) far_index = 0
        ! Ein Modell als seine eigene Fernfassung liefe im Kreis.
        if (far_index == model_index) far_index = 0
        model_far(model_index) = far_index
        model_far_distance(model_index) = links(found)%distance
        if (far_index > 0) then
            associate (loaded => model_files%loaded_model(far_index))
                model_bounds(far_index) = loaded%bound
                model_centers(:, far_index) = loaded%center
                model_low(:, far_index) = loaded%low
                model_high(:, far_index) = loaded%high
            end associate
            if (model_far(far_index) == 0) call apply_model_detail(links(found)%far_path, far_index)
        end if
    end subroutine apply_model_detail

    ! Verkettet das Modell model_index mit seinen automatischen Stufen und rechnet die Entfernungen aus deren Fehler
    ! (für eine Stufe selbst: die Kette ihres feinen Modells). Ein Modell mit einer Stufe von Hand bleibt, wie es ist;
    ! eines ohne Stufen bekommt keine Fernfassung.
    subroutine auto_chain(model_index)
        integer, intent(in) :: model_index

        character(len=:), allocatable :: path
        real(c_float) :: tolerance, error, scale, distances(DETAIL_LEVELS)
        integer :: owner, level, slot, near, found, count, slots(DETAIL_LEVELS)

        owner = model_index
        if (model_files%owner_of(owner) > 0) owner = model_files%owner_of(owner)
        if (owner < 1 .or. owner > MAX_MODELS) return
        path = model_files%path_of(owner)
        if (link_count > 0) then
            if (link_by_path%find(path, found)) then
                if (len(links(found)%far_path) > 0) return
            end if
        end if
        model_far(owner) = 0
        model_far_distance(owner) = 0.0_c_float
        tolerance = model_files%tolerance_of(path)
        if (tolerance <= 0.0_c_float) tolerance = detail_tolerance
        ! Ein Fehler e erscheint im Abstand d mit e * H / (2 d tan(fov / 2)) Bildpunkten.
        scale = DETAIL_ERROR_FACTOR * DETAIL_SCREEN_HEIGHT / (2.0_c_float * tolerance * tan(0.5_c_float * camera%fov_y))
        near = owner
        count = 0
        associate (fine => model_files%loaded_model(owner))
            do level = 1, model_files%detail_count(owner)
                slot = model_files%detail_slot(owner, level)
                if (slot < 1 .or. slot > MAX_MODELS) exit
                count = level
                slots(level) = slot
                error = max(model_files%detail_error(slot), DETAIL_ERROR_FLOOR * fine%bound)
                distances(level) = scale * error
                if (level > 1) distances(level) = max(distances(level), distances(level - 1))
                model_far(slot) = 0
                model_far_distance(slot) = 0.0_c_float
                model_bounds(slot) = fine%bound
                model_centers(:, slot) = fine%center
                model_low(:, slot) = fine%low
                model_high(:, slot) = fine%high
                model_sway(slot) = model_sway(owner)
                model_draw_distance(slot) = model_draw_distance(owner)
            end do
        end associate
        do level = 1, count
            ! Gilt die nächste Stufe schon ab derselben Entfernung (der kleinste Fehler deckt beide), entfällt diese:
            ! Sonst blendete das Bild auf eine Stufe über, die nie allein zu sehen ist, und spränge von ihr weiter.
            if (level < count) then
                if (distances(level + 1) <= distances(level)) cycle
            end if
            model_far(near) = slots(level)
            model_far_distance(near) = distances(level)
            near = slots(level)
        end do
    end subroutine auto_chain

    ! Liest die Fehlerbasis der vorhandenen automatischen Ketten, ohne Hauptfelder zu ändern.
    subroutine prepare_view_details(basis)
        type(view_detail_basis), intent(out) :: basis
        character(len=:), allocatable :: path
        integer :: owner, level, slot, near, found
        real(c_float) :: tolerance, peak
        logical :: manual

        basis%far = model_far
        basis%distance = model_far_distance
        do owner = 1, min(model_files%count(), MAX_MODELS)
            if (model_files%detail_count(owner) == 0) cycle
            if (model_files%owner_of(owner) > 0) cycle
            path = model_files%path_of(owner)
            manual = .false.
            if (link_count > 0) then
                if (link_by_path%find(path, found)) manual = len(links(found)%far_path) > 0
            end if
            if (manual) cycle
            tolerance = model_files%tolerance_of(path)
            if (tolerance <= 0.0_c_float) tolerance = detail_tolerance
            peak = 0.0_c_float
            near = owner
            associate (fine => model_files%loaded_model(owner))
                do level = 1, model_files%detail_count(owner)
                    slot = model_files%detail_slot(owner, level)
                    if (slot < 1 .or. slot > MAX_MODELS) exit
                    peak = max(peak, model_files%detail_error(slot), DETAIL_ERROR_FLOOR * fine%bound)
                    ! Gleiche Wechselentfernungen sind im Hauptverzeichnis bereits übersprungen. Ihre Fehler
                    ! bleiben im Maximum; die Linse skaliert alle Stufen desselben Modells um denselben Faktor.
                    if (basis%far(near) /= slot) cycle
                    basis%automatic(near) = .true.
                    basis%error(near) = peak
                    basis%tolerance(near) = tolerance
                    near = slot
                end do
            end associate
        end do
    end subroutine prepare_view_details

    ! Reiner Linsenkern: dieselbe Formel und Bezugsbildhöhe wie auto_chain, ausschließlich in Nebenfelder.
    pure subroutine view_model_details(lens, basis, far, distance)
        real(c_float), intent(in) :: lens
        type(view_detail_basis), intent(in) :: basis
        integer, contiguous, intent(out) :: far(:)
        real(c_float), contiguous, intent(out) :: distance(:)
        integer :: i

        do concurrent (i = 1:size(far))
            far(i) = basis%far(i)
            distance(i) = basis%distance(i)
            if (basis%automatic(i)) distance(i) = &
                (DETAIL_ERROR_FACTOR * DETAIL_SCREEN_HEIGHT / &
                 (2.0_c_float * basis%tolerance(i) * tan(0.5_c_float * lens))) * basis%error(i)
        end do
    end subroutine view_model_details

    ! Rechnet die Entfernungen aller automatischen Stufen neu, wenn sich der Öffnungswinkel der Kamera seit dem
    ! letzten Mal geändert hat (oder mit always: in jedem Fall). Einmal je Bild gerufen; ohne Änderung ein Vergleich.
    subroutine refresh_auto_detail(always)
        logical, intent(in), optional :: always

        integer :: i
        logical :: needed

        needed = camera%fov_y /= detail_lens
        if (present(always)) needed = needed .or. always
        if (.not. needed) return
        detail_lens = camera%fov_y
        do i = 1, min(model_files%count(), MAX_MODELS)
            if (model_files%detail_count(i) > 0) call auto_chain(i)
        end do
    end subroutine refresh_auto_detail

    ! Nach dem Neuladen geänderter Dateien: Maße und Stufen aller Modelle gelten neu; was ein frei gewordener Platz
    ! über sein früheres Modell wusste, gilt nicht mehr.
    subroutine renew_model_details(only)
        integer, optional, intent(in) :: only
        integer :: i, first, last

        first = 1
        last = min(model_files%count(), MAX_MODELS)
        if (present(only)) then
            first = only
            last = min(only, last)
        end if
        do i = first, last
            if (.not. model_files%is_loaded(i)) then
                call forget_model_slot(i)
                cycle
            end if
            associate (shown => model_files%loaded_model(i))
                model_sway(i) = 0.0_c_float
                if (size(shown%parts) > 0) model_sway(i) = maxval(shown%parts%sway)
                model_bounds(i) = shown%bound
                model_centers(:, i) = shown%center
                model_low(:, i) = shown%low
                model_high(:, i) = shown%high
            end associate
            ! Eine Kette, deren Stufe es nicht mehr gibt, endet vor ihr.
            if (model_far(i) > 0) then
                if (.not. model_files%is_loaded(model_far(i))) model_far(i) = 0
            end if
        end do
        do i = first, last
            if (.not. model_files%is_loaded(i)) cycle
            if (model_files%owner_of(i) == 0) call apply_model_detail(model_files%path_of(i), i)
        end do
    end subroutine renew_model_details

    subroutine forget_model_slot(i)
        integer, intent(in) :: i

        model_far(i) = 0
        model_far_distance(i) = 0.0_c_float
        model_draw_distance(i) = 0.0_c_float
        model_sway(i) = 0.0_c_float
        model_bounds(i) = 0.0_c_float
        model_centers(:, i) = 0.0_c_float
        model_low(:, i) = 0.0_c_float
        model_high(:, i) = 0.0_c_float
    end subroutine forget_model_slot

    ! Wünscht automatische Detailstufen für ein Modell oder verbietet sie; tolerance ist eine eigene Schwelle in
    ! Bildpunkten (0: die allgemeine). Die Stufen entstehen beim Lesen: Für ein schon geladenes Modell gilt der
    ! Wunsch erst, wenn es neu gelesen wird; eine andere Schwelle gilt sofort.
    subroutine api_model_set_auto_detail(model_path, on, tolerance)
        character(len=*), intent(in) :: model_path
        logical(c_bool), intent(in) :: on
        real(c_float), intent(in) :: tolerance

        character(len=:), allocatable :: path
        integer :: found

        path = asset_path(model_path)
        call model_files%set_wish(path, merge(WISH_ON, WISH_OFF, logical(on)), tolerance)
        if (model_files%has(path)) then
            found = model_files%index_of(path, texture_files)
            if (found <= MAX_MODELS) call auto_chain(found)
        end if
    end subroutine api_model_set_auto_detail

    ! Die Schwelle aller automatischen Stufen in Bildpunkten (Vorgabe 1): Größer wechselt früher.
    subroutine api_set_detail_tolerance(pixels)
        real(c_float), intent(in) :: pixels

        if (.not. pixels > 0.0_c_float) return
        detail_tolerance = pixels
        call refresh_auto_detail(always=.true.)
    end subroutine api_set_detail_tolerance

    ! Zahl der automatischen Stufen des Modells (geladen, falls noch nicht geschehen).
    function api_model_detail_count(model_path) result(count)
        character(len=*), intent(in) :: model_path
        integer(c_int) :: count

        count = int(model_files%detail_count(model_number(model_path)), c_int)
    end function api_model_detail_count

    ! Dreiecke der Stufe level (0: das feine Modell); -1, wenn es die Stufe nicht gibt.
    function api_model_detail_triangles(model_path, level) result(triangles)
        character(len=*), intent(in) :: model_path
        integer(c_int), intent(in) :: level
        integer(c_int) :: triangles

        integer :: model_index

        triangles = -1
        model_index = model_number(model_path)
        if (model_index == 0) return
        if (level > 0) model_index = model_files%detail_slot(model_index, int(level))
        if (model_index == 0 .or. level < 0) return
        triangles = int(model_files%triangles_of(model_index), c_int)
    end function api_model_detail_triangles

    ! Fehler der Stufe level in Einheiten des Modells; -1, wenn es die Stufe nicht gibt.
    function api_model_detail_error(model_path, level) result(error)
        character(len=*), intent(in) :: model_path
        integer(c_int), intent(in) :: level
        real(c_float) :: error

        integer :: model_index

        error = -1.0_c_float
        model_index = model_number(model_path)
        if (model_index == 0 .or. level < 1) return
        model_index = model_files%detail_slot(model_index, int(level))
        if (model_index == 0) return
        error = model_files%detail_error(model_index)
    end function api_model_detail_error

    ! Hält das Modell fest, auch wenn es noch nicht geladen ist: Bis zum passenden model_drop wird es nicht
    ! freigegeben. Erst dadurch gehört es zu den Modellen, die überhaupt frei werden können.
    subroutine api_model_hold(model_path)
        character(len=*), intent(in) :: model_path

        call model_files%hold(asset_path(model_path))
    end subroutine api_model_hold

    subroutine api_model_drop(model_path)
        character(len=*), intent(in) :: model_path

        call model_files%drop(asset_path(model_path))
    end subroutine api_model_drop

    ! Gibt Modelle frei, die je festgehalten wurden, jetzt von niemandem mehr gehalten werden und die nichts mehr
    ! zeigt (keine Entity, keine Schicht Bewuchs, nicht als Fernfassung eines bleibenden Modells), und danach die
    ! Texturen, die kein geladenes Modell mehr braucht. Liefert die Zahl der freigegebenen Modelle.
    function api_release_unused_models() result(freed)
        integer(c_int) :: freed

        logical, allocatable :: used(:)
        integer :: count, layer, i, models_freed, textures_freed

        freed = 0
        count = min(model_files%count(), MAX_MODELS)
        if (count == 0) return
        allocate (used(count))
        used = .false.
        call scene_entities%mark_models(used)
        do layer = 1, MAX_LAYERS
            if (.not. greenery%layers(layer)%used) cycle
            if (greenery%layers(layer)%model >= 1 .and. greenery%layers(layer)%model <= count) then
                used(greenery%layers(layer)%model) = .true.
            end if
        end do
        call model_files%release_unused(used, model_far(:count), texture_files, models_freed, textures_freed)
        ! Was ein freier Platz über sein früheres Modell wusste, gilt für das nächste nicht mehr.
        do i = 1, count
            if (.not. model_files%is_loaded(i)) call forget_model_slot(i)
        end do
        freed = int(models_freed, c_int)
    end function api_release_unused_models

    ! Ob das Modell ohne Lesen aufgestellt werden kann: schon geladen oder vom Laden im Hintergrund fertig gelesen.
    ! Die zweite Hälfte hängt am Stand des Threads, auch in festen Schritten: Ein Skript darf darauf warten
    ! (anfordern, warten, aufstellen), aber in Läufen, die wiederholbar sein sollen, nichts davon abhängig machen, was
    ! es in welchem Schritt tut.
    function api_model_ready(model_path) result(ready)
        character(len=*), intent(in) :: model_path
        logical(c_bool) :: ready

        character(len=:), allocatable :: path

        path = asset_path(model_path)
        ready = logical(model_files%has(path) .or. prefetch_is_ready(path), c_bool)
    end function api_model_ready

    function api_model_valid(model_path) result(ok)
        character(len=*), intent(in) :: model_path
        logical(c_bool) :: ok
        ok=logical(model_files%valid(asset_path(model_path)),c_bool)
    end function api_model_valid

    ! Die drei folgenden stellen ein, was ein Material über das Grundmodell hinaus kann, für alle Teile eines
    ! Modells: für Formate, die das nicht ausdrücken (OBJ), und zum Ausprobieren.
    subroutine api_model_set_scatter(model_path, amount, red, green, blue)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: amount, red, green, blue

        type(model), pointer :: shape
        integer :: model_index, part

        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do part = 1, size(shape%parts)
            shape%parts(part)%scatter = [red, green, blue, min(max(amount, 0.0_c_float), 1.0_c_float)]
        end do
        call model_files%follow(model_index)
    end subroutine api_model_set_scatter

    subroutine api_model_set_coat(model_path, strength, roughness)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: strength, roughness

        type(model), pointer :: shape
        integer :: model_index, part

        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do part = 1, size(shape%parts)
            shape%parts(part)%coat(1:2) = [min(max(strength, 0.0_c_float), 1.0_c_float), &
                                           min(max(roughness, 0.03_c_float), 1.0_c_float)]
        end do
        call model_files%follow(model_index)
    end subroutine api_model_set_coat

    subroutine api_model_set_grain(model_path, strength, turn_degrees)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: strength, turn_degrees

        type(model), pointer :: shape
        integer :: model_index, part

        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do part = 1, size(shape%parts)
            shape%parts(part)%coat(3:4) = [min(max(strength, 0.0_c_float), 1.0_c_float), &
                                           turn_degrees * atan(1.0_c_float) / 45.0_c_float]
        end do
        call model_files%follow(model_index)
    end subroutine api_model_set_grain

    ! Weiches Überblenden der Detailstufen: Anteil der Wechselentfernung, über den zwei Stufen ineinander übergehen
    ! und über den ein Objekt vor seiner Sichtweite ausblendet; 0 wechselt hart.
    subroutine api_set_detail_fade(share)
        real(c_float), intent(in) :: share

        detail_band = min(max(share, 0.0_c_float), 0.9_c_float)
    end subroutine api_set_detail_fade

    ! Lässt einen Knoten eines Modells sich im Bild der Kamera zudrehen: mode 0 nicht, 1 nur um die Hochachse,
    ! 2 ganz zum Auge, 3 parallel zur Bildebene. Gilt für Modelle, die ihre Knoten behalten (mit Bewegungsabläufen, Haut, Verformungen oder einem
    ! Knoten, der schon in der Datei billboard trägt); bei anderen und bei unbekanntem Knoten geschieht nichts.
    subroutine api_model_set_node_billboard(model_path, node_name, mode)
        character(len=*), intent(in) :: model_path, node_name
        integer(c_int), intent(in) :: mode

        type(model), pointer :: shape
        integer :: model_index, node

        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. allocated(shape%skeleton)) return
        node = node_find(shape%skeleton, node_name)
        if (node == 0) return
        if (.not. allocated(shape%skeleton%billboard)) then
            allocate (shape%skeleton%billboard(size(shape%skeleton%parent)))
            shape%skeleton%billboard = 0
        end if
        shape%skeleton%billboard(node) = min(max(int(mode), 0), BILLBOARD_VIEW)
        call model_files%follow(model_index)
    end subroutine api_model_set_node_billboard

    ! Lässt die Texturen aller Teile eines Modells wandern: Verschiebung der Texturkoordinaten je Sekunde.
    subroutine api_model_set_uv_scroll(model_path, u, v)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: u, v

        type(model), pointer :: shape
        integer :: model_index, part

        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        ! Teile mit UV-Programmen oder Farbprogramm lesen ihre Lagen roh: dort weist der Setzer ab, atomar.
        if (any(shape%parts(:)%uv_program(1) /= 0 .or. shape%parts(:)%uv_program(2) /= 0 &
                .or. shape%parts(:)%uv_program(3) /= 0 .or. shape%parts(:)%uv_program(9) /= 0)) then
            print '(3a)', "UV-Programm: ", model_path, " hat Teile mit UV-Programmen; uv_scroll bleibt unverändert."
            return
        end if
        do part = 1, size(shape%parts)
            shape%parts(part)%uv_scroll = [u, v]
        end do
        call model_files%follow(model_index)
    end subroutine api_model_set_uv_scroll

    ! Setzt nur passende Teile. Die Modelldatei bleibt als Rücksetzwert erhalten.
    function api_model_set_part_uv_scroll(model_path, number, material, from_file, u, v) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        logical(c_bool), intent(in) :: from_file
        real(c_float), intent(in) :: u, v
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, part
        logical :: refused

        count = 0
        if (len_trim(model_path) == 0 .or. number < 0) return
        if (.not. from_file) then
            if (.not. all(ieee_is_finite([u, v]))) return
        end if
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return

        refused = .false.
        do part = 1, size(shape%parts)
            if (.not. part_chosen(shape, part, int(number), material)) cycle
            associate (piece => shape%parts(part))
                if (any(piece%uv_program(1:3) /= 0) .or. piece%uv_program(9) /= 0) then
                    refused = .true.
                    cycle
                end if
                if (from_file) then
                    piece%uv_scroll = piece%file_uv_scroll
                else
                    piece%uv_scroll = [u, v]
                end if
                count = count + 1
            end associate
        end do
        if (refused .and. .not. from_file) then
            print '(3a)', "UV-Programm: ", model_path, " hat Teile mit UV-Programmen; uv_scroll bleibt unverändert."
        end if
        if (count > 0) call model_files%follow(model_index)
    end function api_model_set_part_uv_scroll

    function api_model_part_count(model_path) result(count)
        character(len=*), intent(in) :: model_path
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        count = int(size(shape%parts), c_int)
    end function api_model_part_count

    ! Nummer (ab 1) des ersten Teils mit diesem Material; 0, wenn keiner so heißt.
    function api_model_part_find(model_path, material) result(part)
        character(len=*), intent(in) :: model_path, material
        integer(c_int) :: part

        type(model), pointer :: shape
        integer :: model_index, k

        part = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (shape%parts(k)%material == material) then
                part = int(k, c_int)
                return
            end if
        end do
    end function api_model_part_find

    ! Ob der Teil k des Modells gemeint ist, wenn ein Skript die Nummer number und den Materialnamen material
    ! nennt: Eine Nummer über 0 meint genau diesen Teil, sonst ein Name alle Teile mit diesem Material, sonst alle.
    pure function part_chosen(shape, k, number, material) result(chosen)
        type(model), intent(in) :: shape
        integer, intent(in) :: k, number
        character(len=*), intent(in) :: material
        logical :: chosen

        if (number > 0) then
            chosen = k == number
        else if (len(material) > 0) then
            chosen = shape%parts(k)%material == material
        else
            chosen = .true.
        end if
    end function part_chosen

    ! Eine ausdrückliche Teilnummer gilt ab 1 bis zur Zahl der Teile; 0 ist die bestehende Form (Materialname
    ! oder alle). Negativ oder über die Zahl der Teile meint keinen Teil und wird abgewiesen (der Leser tut dasselbe).
    pure function part_number_valid(shape, number) result(valid)
        type(model), intent(in) :: shape
        integer, intent(in) :: number
        logical :: valid

        valid = number >= 0 .and. number <= size(shape%parts)
    end function part_number_valid

    ! Stellt die Mischart von Teilen eines Modells ein: "add" addieren, "alpha" mischen, "opaque" deckend, die
    ! Zielmischungen "multiply", "multiply2", "multiply-add" und "screen" (destination_of), leer wie in der Datei.
    ! Liefert die Zahl der gemeinten Teile.
    function api_model_set_blend(model_path, number, material, mode) result(count)
        character(len=*), intent(in) :: model_path, material, mode
        integer(c_int), intent(in) :: number
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k, destination

        count = 0
        destination = destination_of(mode)
        if (mode /= "add" .and. mode /= "alpha" .and. mode /= "opaque" .and. mode /= "" .and. destination == 0) then
            print '(3a)', 'model_set_blend: unbekannte Mischart "', mode, &
                '" (add, alpha, opaque, multiply, multiply2, multiply-add, screen oder leer)'
            return
        end if
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            associate (part => shape%parts(k))
                if (part%destination_blend /= 0 .or. destination /= 0) &
                    model_files%uv_programs%built = model_files%uv_programs%built + 1
                if (mode == "") then
                    part%destination_blend = 0
                    part%transparent = part%file_transparent
                    part%additive = part%file_additive
                    part%surface(4) = part%file_cutoff
                else
                    ! Dieselbe Abbildung wie die Regel vor dem Laden (models%set_part_blend); deckend lässt das
                    ! Ausgestanzte der Datei.
                    call set_part_blend(part, blend_mode_code(mode))
                end if
            end associate
        end do
        shape%has_transparent_part = any(shape%parts%transparent)
        call model_files%follow(model_index)
    end function api_model_set_blend

    ! Tauscht die Farbtextur von Teilen eines Modells; ein leerer Pfad stellt die der Datei wieder her. Liefert die
    ! Zahl der gemeinten Teile. Das Modell hält die Datei über texture_ids und den Tausch über map_ids.
    function api_model_set_texture(model_path, number, material, texture_path) result(count)
        character(len=*), intent(in) :: model_path, material, texture_path
        integer(c_int), intent(in) :: number
        integer(c_int) :: count

        type(model), pointer :: shape
        type(c_ptr) :: image
        integer :: model_index, k

        logical :: previous
        integer :: freed

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (part_chosen(shape, k, int(number), material)) count = count + 1
        end do
        if (count == 0) return
        image = c_null_ptr
        if (len_trim(texture_path) > 0) then
            previous = texture_files%for_models
            texture_files%for_models = .true.
            image = texture_files%get(asset_path(texture_path))
            texture_files%for_models = previous
        end if
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            if (len_trim(texture_path) > 0) then
                ! Ohne Grafik nennt mean_color keine Farbe (alle Texturen c_null_ptr): die des getauschten Bilds hier
                ! merken, damit das Laufzeitlicht beide Wege gleich färbt (engine_light%stamp_entity).
                shape%parts(k)%texture_swap_mean = texture_files%mean_of(texture_files%last)
                call set_part_swap(shape%parts(k), PART_MAP_COLOR, .true., image, texture_files%last)
            else
                call set_part_swap(shape%parts(k), PART_MAP_COLOR, .false., c_null_ptr, 0)
            end if
        end do
        call model_files%follow(model_index)
        call model_files%release_unused_textures(texture_files, freed)
    end function api_model_set_texture

    ! Gibt Teilen eines Modells ein Bild als Karte (channel color, normal, surface, emission): source ist eine
    ! Bilddatei oder ein eingebettetes Bild `<Datei>#image<N>` (wie model_part_map es nennt); ein leerer Name stellt
    ! die Karte der Datei wieder her. Liefert die Zahl der gemeinten Teile. Werkzeug der Vorschau des
    ! Materialeditors: Ein glb-Material zeigt damit auf einem fremden Vorschaukörper dieselben Bilder wie am Modell
    ! selbst (Normale und Oberfläche als Zahlen, Packung wie in der Datei). Die Glanzkarten (specular,
    ! specular-color) kennt der Leser nicht als eigene Dateikarte; sie bleiben bei der glb.
    ! Die Karte gehört dem Teil (model_part%map_ids): Ersetzen und Zurückstellen geben die alte Bindung frei, damit
    ! ihre Textur aus dem Cache fällt, wenn kein anderes Modell und kein fremder Nutzer sie mehr braucht.
    function api_model_set_part_map(model_path, number, material, channel, source) result(count)
        character(len=*), intent(in) :: model_path, material, channel, source
        integer(c_int), intent(in) :: number
        integer(c_int) :: count

        type(model), pointer :: shape
        type(c_ptr) :: image
        integer(c_int8_t), allocatable :: bytes(:)
        character(len=:), allocatable :: file, linked, error
        integer :: model_index, k, image_number, freed
        logical :: numeric, models_before

        count = 0
        if (channel /= "color" .and. channel /= "normal" .and. channel /= "surface" .and. channel /= "emission") then
            print '(3a)', 'model_set_part_map: unbekannte Karte "', channel, '" (color, normal, surface, emission)'
            return
        end if
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (part_chosen(shape, k, int(number), material)) count = count + 1
        end do
        if (count == 0) return
        ! Normale und Oberfläche liest der Shader als Zahlen, Farbe und Eigenleuchten als Farbe (wie beim Lader).
        numeric = channel == "normal" .or. channel == "surface"
        image = c_null_ptr
        if (len_trim(source) > 0) then
            if (embedded_image_name(source, file, image_number)) then
                call gltf_image_bytes(file, image_number, bytes, linked, error)
                if (len(error) > 0) call gltf_image_bytes(asset_path(file), image_number, bytes, linked, error)
                if (len(error) > 0) then
                    print '(4a)', "model_set_part_map: ", source, ": ", error
                    return
                end if
                ! Die Karte gehört dem Teil, nicht einem fremden Nutzer: Sonst bliebe sie für immer im Cache.
                models_before = texture_files%for_models
                texture_files%for_models = .true.
                if (len(linked) > 0) then
                    image = texture_files%get(asset_path(linked), linear=numeric)
                else
                    ! Nach Inhalt der gelesenen Bytes: dieselben wie im gebauten Modell teilen dessen Platz,
                    ! andere (Datei seitdem geändert) bekommen einen eigenen.
                    image = texture_files%get_embedded(source, bytes, linear=numeric, by_content=.true.)
                end if
                texture_files%for_models = models_before
            else
                models_before = texture_files%for_models
                texture_files%for_models = .true.
                image = texture_files%get(asset_path(source), linear=numeric)
                texture_files%for_models = models_before
            end if
        end if
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            associate (part => shape%parts(k))
                ! Farbe, Normale, Oberfläche: Tauschschicht (set_part_swap, Halte-ID map_ids). Sichtbar setzt compose_part:
                ! unter einem prozeduralen Satz bleibt der Satz, zurückgenommen gilt der Grund (abgeleitet, solange er
                ! gilt, samt Kennzeichen der Verdeckung, sonst die Datei).
                select case (channel)
                case ("color")
                    if (len_trim(source) > 0) then
                        part%texture_swap_mean = texture_files%mean_of(texture_files%last)
                        call set_part_swap(part, PART_MAP_COLOR, .true., image, texture_files%last)
                    else
                        call set_part_swap(part, PART_MAP_COLOR, .false., c_null_ptr, 0)
                    end if
                case ("normal")
                    if (len_trim(source) > 0) then
                        call set_part_swap(part, PART_MAP_NORMAL, .true., image, texture_files%last)
                    else
                        call set_part_swap(part, PART_MAP_NORMAL, .false., c_null_ptr, 0)
                    end if
                case ("surface")
                    if (len_trim(source) > 0) then
                        call set_part_swap(part, PART_MAP_SURFACE, .true., image, texture_files%last)
                    else
                        call set_part_swap(part, PART_MAP_SURFACE, .false., c_null_ptr, 0)
                    end if
                case ("emission")
                    if (len_trim(source) > 0) then
                        part%emissive_texture = image
                        part%map_ids(PART_MAP_EMISSION) = texture_files%last
                        part%emissive_mapped = .true.
                    else
                        part%emissive_texture = part%file_emissive_texture
                        part%map_ids(PART_MAP_EMISSION) = 0
                        part%emissive_mapped = part%file_emissive_mapped
                    end if
                end select
            end associate
        end do
        call model_files%follow(model_index)
        ! Die alte Bindung ist fort: Ihre Textur fällt aus dem Cache, wenn sie niemand mehr braucht.
        call model_files%release_unused_textures(texture_files, freed)
    end function api_model_set_part_map

    ! Gibt Teilen eines Modells eine Umgebungskarte mit Stärke und Mischart ("add", leer wie add, oder "double"); ein
    ! leerer Pfad stellt Karte, Stärke und Mischart der Datei wieder her. Liefert die Zahl der gemeinten Teile. Der Teil
    ! hält das Bild über environment_id; das der Datei bleibt über texture_ids geladen.
    function api_model_set_environment(model_path, number, material, texture_path, strength, mode) result(count)
        character(len=*), intent(in) :: model_path, material, texture_path, mode
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: strength
        integer(c_int) :: count
        count = set_environment(model_path, int(number), material, texture_path, strength, mode, .false.)
    end function api_model_set_environment

    ! Nur für die Materialschicht: wie api_model_set_environment für ein Material, merkt aber im Entwicklungsmodus
    ! den Inhalt als Umgebung der Datei (environment_due). Ein Skript überdeckt sie, ohne diesen Stand zu ändern.
    function api_model_set_file_environment(model_path, material, texture_path, strength, mode) result(count)
        character(len=*), intent(in) :: model_path, material, texture_path, mode
        real(c_float), intent(in) :: strength
        integer(c_int) :: count
        count = set_environment(model_path, 0, material, texture_path, strength, mode, .true.)
    end function api_model_set_file_environment

    function set_environment(model_path, number, material, texture_path, strength, mode, from_file) result(count)
        character(len=*), intent(in) :: model_path, material, texture_path, mode
        integer, intent(in) :: number
        real(c_float), intent(in) :: strength
        logical, intent(in) :: from_file
        integer(c_int) :: count

        type(model), pointer :: shape, built
        type(c_ptr) :: image
        integer :: model_index, k, chosen_mode, slot, freed
        logical :: previous

        count = 0
        if (mode /= "add" .and. mode /= "double" .and. mode /= "") then
            print '(3a)', 'model_set_environment: unbekannte Mischart "', mode, '" (add, double oder leer)'
            return
        end if
        chosen_mode = merge(ENVIRONMENT_DOUBLE, ENVIRONMENT_ADD, mode == "double")
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        built => model_files%loaded_model(model_index)
        do k = 1, size(shape%parts)
            if (part_chosen(shape, k, number, material)) count = count + 1
        end do
        if (count == 0) return
        image = c_null_ptr
        slot = 0
        if (len_trim(texture_path) > 0) then
            previous = texture_files%for_models
            texture_files%for_models = .true.
            image = texture_files%get(asset_path(texture_path))
            slot = texture_files%last
            texture_files%for_models = previous
        end if
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, number, material)) cycle
            associate (part => shape%parts(k))
                if (from_file .and. edited_keeps(k)) then
                    ! Bearbeitetes Netz: behält das gebaute Bild dieser Datei (environment_due meldet es).
                    if (.not. associated(shape, built)) then
                        part%environment = built%parts(k)%environment
                        part%environment_id = built%parts(k)%environment_id
                        part%environment_file_id = built%parts(k)%environment_file_id
                        part%environment_built = built%parts(k)%environment_built
                    end if
                else
                    part%environment_id = slot
                    if (from_file) then
                        ! Das Bild der Datei bleibt gehalten, auch wenn ein Skript es später überdeckt.
                        part%environment_file_id = slot
                        if (allocated(part%environment_built)) deallocate(part%environment_built)
                    end if
                    if (len_trim(texture_path) > 0) then
                        part%environment = image
                        if (from_file) call texture_files%remember_image(slot, 0, part%environment_built)
                    else
                        part%environment = part%file_environment
                    end if
                end if
                if (len_trim(texture_path) > 0) then
                    part%environment_mode = chosen_mode
                    part%environment_strength = environment_bounded(strength, chosen_mode)
                else
                    part%environment_mode = part%file_environment_mode
                    part%environment_strength = part%file_environment_strength
                end if
            end associate
        end do
        call model_files%follow(model_index)
        ! Ein abgelöstes Bild fällt, wenn es niemand mehr hält.
        call model_files%release_unused_textures(texture_files, freed)
    contains
        logical function edited_keeps(k) result(keeps)
            integer, intent(in) :: k
            keeps = .false.
            if (built%edit_serial == 0 .or. len_trim(texture_path) == 0) return
            if (k > size(built%parts)) return
            if (.not. allocated(built%parts(k)%environment_built)) return
            if (size(built%parts(k)%environment_built) /= 1) return
            if (built%parts(k)%environment_built(1)%key /= asset_path(texture_path)) return
            keeps = texture_files%image_due(built%parts(k)%environment_built(1))
        end function edited_keeps
    end function set_environment

    ! Ob die Umgebung image an den Teilen des Materials material des geladenen Modells path inzwischen einen
    ! anderen angenommenen Inhalt hat (die Materialschicht baut das Modell dann neu).
    function api_model_environment_due(path, material, image) result(due)
        character(len=*), intent(in) :: path, material, image
        logical(c_bool) :: due
        due = model_files%environment_due(asset_path(path), material, asset_path(image), texture_files)
    end function api_model_environment_due

    ! Stellt den Glanzanteil des Nichtmetalls für Teile eines Modells ein: factor von 0 (kein Glanz) bis 1 (die üblichen
    ! 4 %), die Farbe färbt ihn (über 1 hebt sie ihn über 4 %). Ein negativer Faktor stellt wieder her, was die Datei
    ! sagt. Liefert die Zahl der gemeinten Teile.
    function api_model_set_specular(model_path, number, material, factor, red, green, blue) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: factor, red, green, blue
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (factor < 0.0_c_float) then
                shape%parts(k)%specular(1:4) = shape%parts(k)%file_specular
            else
                shape%parts(k)%specular(1:4) = specular_bounded([red, green, blue], factor)
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_specular

    ! Unbeleuchtete Grundfarbe je Material; -1 stellt die Datei wieder her.
    function api_model_set_unlit(model_path, number, material, on) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number, on
        integer(c_int) :: count
        type(model), pointer :: shape
        integer :: model_index, k
        logical :: enabled

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            enabled = on > 0
            if (on < 0) enabled = shape%parts(k)%file_unlit
            shape%parts(k)%specular(5) = merge(1.0_c_float, 0.0_c_float, enabled)
            count = count + 1
        end do
        call model_files%follow(model_index)
    end function api_model_set_unlit

    ! Diffusmodell je Teil (Namen in diffuse_models.f90); ein leerer Name nimmt die eigene Wahl zurück, dann gilt das
    ! Modell der Welt. Liefert die Zahl der gemeinten Teile, -1 bei unbekanntem Namen (dann ändert sich nichts).
    ! Wie die anderen Materialsetzer: gilt für das geladene Modell, bleibt beim Weltleeren, Freigeben und
    ! Asset-Neuladen nehmen es zurück; automatische Stufen folgen.
    function api_model_set_diffuse(model_path, number, material, name) result(count)
        character(len=*), intent(in) :: model_path, material, name
        integer(c_int), intent(in) :: number
        integer(c_int) :: count
        type(model), pointer :: shape
        integer :: model_index, k, code

        code = -1
        if (len_trim(name) > 0) then
            code = diffuse_model_code(name)
            if (code < 0) then
                count = -1
                return
            end if
        end if
        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            shape%parts(k)%specular(6) = real(code, c_float)
            count = count + 1
        end do
        call model_files%follow(model_index)
    end function api_model_set_diffuse

    ! Dasselbe für eine einzelne Entity: als Einträge in engine_world, die das Zusammenstellen der Szene über die
    ! Textur des Modells legt. Ein leerer Pfad nimmt die Einträge der gemeinten Teile zurück.
    function api_entity_set_texture(entity_handle, number, material, texture_path) result(count)
        integer(c_int), intent(in) :: entity_handle, number
        character(len=*), intent(in) :: material, texture_path
        integer(c_int) :: count

        type(model), pointer :: shape
        type(c_ptr) :: image
        integer :: entity, model_index, k, i

        logical :: previous
        integer :: freed

        count = 0
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        model_index = scene_entities%model_of(entity + 1)
        if (model_index < 1 .or. model_index > min(model_files%count(), MAX_MODELS)) return
        shape => model_files%loaded_model(model_index)
        do k = 1, size(shape%parts)
            if (part_chosen(shape, k, int(number), material)) count = count + 1
        end do
        if (count == 0) return
        image = c_null_ptr
        if (len_trim(texture_path) > 0) then
            previous = texture_files%for_models
            texture_files%for_models = .true.
            image = texture_files%get(asset_path(texture_path))
            texture_files%for_models = previous
        end if
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            ! Ein früherer Tausch desselben Teils geht zuerst.
            i = 1
            do while (i <= swap_count)
                if (swap_entity(i) == entity .and. swap_part(i) == k) then
                    call drop_swap(i)
                else
                    i = i + 1
                end if
            end do
            if (len_trim(texture_path) == 0) cycle
            if (swap_count == MAX_TEXTURE_SWAPS) then
                print '(a, i0, a)', "entity_set_texture: zu viele getauschte Texturen (höchstens ", MAX_TEXTURE_SWAPS, ")"
                count = count - 1
                cycle
            end if
            swap_count = swap_count + 1
            swap_entity(swap_count) = entity
            swap_part(swap_count) = k
            swap_slots(swap_count) = texture_files%last
            texture_files%entity_images => entity_image_slots
            swap_texture(swap_count) = image
            swap_marks(entity) = swap_marks(entity) + 1
        end do
        call model_files%release_unused_textures(texture_files, freed)
    end function api_entity_set_texture

    ! Nimmt den Eintrag i aus der Liste der getauschten Texturen; der letzte rückt an seine Stelle.
    subroutine entity_image_slots(slots)
        integer, pointer, intent(out) :: slots(:)
        slots => swap_slots(:swap_count)
    end subroutine

    subroutine drop_swap(i)
        integer, intent(in) :: i

        swap_marks(swap_entity(i)) = swap_marks(swap_entity(i)) - 1
        swap_entity(i) = swap_entity(swap_count)
        swap_part(i) = swap_part(swap_count)
        swap_slots(i) = swap_slots(swap_count)
        swap_texture(i) = swap_texture(swap_count)
        swap_count = swap_count - 1
    end subroutine drop_swap

    ! Vergisst alle getauschten Texturen der Entity entity (Platz ab 0): beim Anlegen, Entfernen und wenn sie ein
    ! anderes Modell bekommt.
    subroutine forget_texture_swaps(entity)
        integer, intent(in) :: entity

        integer :: i

        if (swap_marks(entity) == 0) return
        i = 1
        do while (i <= swap_count)
            if (swap_entity(i) == entity) then
                call drop_swap(i)
            else
                i = i + 1
            end if
        end do
        swap_marks(entity) = 0
    end subroutine forget_texture_swaps

    subroutine api_model_set_sheen(model_path, red, green, blue)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: red, green, blue

        type(model), pointer :: shape
        integer :: model_index, part

        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        do part = 1, size(shape%parts)
            shape%parts(part)%sheen(1:3) = [red, green, blue]
        end do
        call model_files%follow(model_index)
    end subroutine api_model_set_sheen

    ! Wiegen im Wind je Teil (Knoten wind am Eckpunkt-Ausgang der .material). Der Fuß der Entity bleibt stehen, nach
    ! oben hin neigt sich das Teil immer weiter; amount ist der Anteil der Höhe, um den sich die Spitze im Sturm etwa
    ! neigt (0 oder negativ: gar nicht). model_sway behält den größten Wert der Teile: Culling und Verdeckung schonen
    ! wiegende Modelle.
    function api_model_set_sway(model_path, number, material, amount) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: amount
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k
        logical :: changed
        real(c_float) :: strongest

        count = 0
        changed = .false.
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (shape%parts(k)%sway /= max(amount, 0.0_c_float)) changed = .true.
            shape%parts(k)%sway = max(amount, 0.0_c_float)
        end do
        ! Die Materialdatei setzt jeden Teil beim Laden, meist auf 0: Ohne Änderung bleiben die Stufen stehen. Der
        ! größte Wert gleicht trotzdem ab (ein Neuaufbau setzt die Teile auf 0, model_sway bliebe sonst stehen).
        if (model_index == model_files%open_index) return
        if (changed) call model_files%follow(model_index)
        strongest = 0.0_c_float
        if (size(shape%parts) > 0) strongest = maxval(shape%parts%sway)
        if (strongest /= model_sway(model_index)) then
            model_sway(model_index) = strongest
            call auto_chain(model_index)
        end if
    end function api_model_set_sway

    ! Werte eines Teils für den Materialeditor, erst wirksam, dann die der Datei. Feste Folge (60 Zahlen):
    !   1..4 Grundfarbe, 5 Metall, 6 Rauheit, 7 Normalenstärke, 8 Verdeckungsstärke, 9..11 Eigenleuchten,
    !   12 Alphaschwelle, 13..16 Streuung, 17..20 Klarlack (x Stärke, y Rauheit, z Glanzstärke, w Glanzrichtung),
    !   21..24 Samtglanz; 25..28 Grundfarbe der Datei, 29 Metall, 30 Rauheit, 31 Normalenstärke,
    !   32 Verdeckungsstärke, 33..35 Eigenleuchten, 36 Alphaschwelle, 37..40 Streuung, 41..44 Klarlack, 45..48 Samtglanz;
    !   49 gültig (1), 50..53 Glanzanteil wirksam (Farbe, Faktor), 54..57 Glanzanteil der Datei, 58 Mischart wirksam,
    !   59 Mischart der Datei (blend_code: 0 deckend, 1 ausgestanzt, 2 durchsichtig, 3 addierend, 4..7 die Zielmischungen,
    !   8 gerastert).
    !   60 Wiegen im Wind des Teils.
    ! Gültig bis zum nächsten Aufruf; ohne Teil alles 0.

    ! Die Zielmischung (model_part%destination_blend) einer Mischart der Skript-API, 0 für alle anderen: 1 multiply
    ! (S·D), 2 multiply2 (2·S·D), 3 multiply-add (S·S.a + D·S), 4 screen (S + D·(1 − S), DESTINATION_SCREEN in
    ! pipelines.f90).
    pure integer function destination_of(mode) result(destination)
        character(len=*), intent(in) :: mode
        select case (mode)
        case ("multiply"); destination = 1
        case ("multiply2"); destination = 2
        case ("multiply-add"); destination = 3
        case ("screen"); destination = 4
        case default; destination = 0
        end select
    end function destination_of

    ! Die Mischart eines Teils als Zahl für model_part_material (0 deckend, 1 ausgestanzt, 2 durchsichtig,
    ! 3 addierend, 4 multiply, 5 multiply2, 6 multiply-add, 7 screen: 3 + Zielmischung, 8 gerastert: Schwelle über 1).
    pure integer function blend_code(transparent, additive, destination, cutoff) result(code)
        logical, intent(in) :: transparent, additive
        integer, intent(in) :: destination
        real(c_float), intent(in) :: cutoff
        if (destination /= 0) then
            code = 3 + destination
        else if (additive) then
            code = 3
        else if (transparent) then
            code = 2
        else if (cutoff > 1.0_c_float) then
            code = 8
        else if (cutoff > 0.0_c_float) then
            code = 1
        else
            code = 0
        end if
    end function blend_code

    function api_model_part_material(path, number) result(address)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: number
        type(c_ptr) :: address

        type(model), pointer :: shape
        integer :: model_index, k

        address = c_loc(part_material_values)
        part_material_values = 0.0_c_float
        model_index = model_number(path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (number < 1 .or. number > size(shape%parts)) return
        k = int(number)
        associate (part => shape%parts(k))
            part_material_values(1:4) = part%base_color
            part_material_values(5) = part%surface(1)
            part_material_values(6) = part%surface(2)
            part_material_values(7) = part%normal_scale
            part_material_values(8) = part%occlusion_strength
            part_material_values(9:11) = part%emissive
            part_material_values(12) = part%surface(4)
            part_material_values(13:16) = part%scatter
            part_material_values(17:20) = part%coat
            part_material_values(21:24) = part%sheen
            part_material_values(25:28) = part%file_base_color
            part_material_values(29) = part%file_surface(1)
            part_material_values(30) = part%file_surface(2)
            part_material_values(31) = part%file_normal_scale
            part_material_values(32) = part%file_occlusion_strength
            part_material_values(33:35) = part%file_emissive
            part_material_values(36) = part%file_cutoff
            part_material_values(37:40) = part%file_scatter
            part_material_values(41:44) = part%file_coat
            part_material_values(45:48) = part%file_sheen
            part_material_values(49) = 1.0_c_float   ! gültiger Teil
            part_material_values(50:53) = part%specular(1:4)
            part_material_values(54:57) = part%file_specular
            part_material_values(58) = real(blend_code(part%transparent, part%additive, part%destination_blend, &
                                                       part%surface(4)), c_float)
            part_material_values(59) = real(blend_code(part%file_transparent, part%file_additive, 0, part%file_cutoff), &
                                            c_float)
            part_material_values(60) = part%sway
        end associate
    end function api_model_part_material

    ! Grundfarbe eines Teils (0..1, Deckkraft als vierter Wert); negativ stellt die Datei wieder her.
    function api_model_set_base_color(model_path, number, material, red, green, blue, alpha) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: red, green, blue, alpha
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (red < 0.0_c_float .or. green < 0.0_c_float .or. blue < 0.0_c_float .or. alpha < 0.0_c_float) then
                shape%parts(k)%base_color = shape%parts(k)%file_base_color
            else
                shape%parts(k)%base_color = [min(red, 1.0_c_float), min(green, 1.0_c_float), &
                                             min(blue, 1.0_c_float), min(alpha, 1.0_c_float)]
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_base_color

    ! Metall und Rauheit eines Teils; negativ stellt die Datei wieder her.
    function api_model_set_metal(model_path, number, material, level) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: level
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (level < 0.0_c_float) then
                shape%parts(k)%surface(1) = shape%parts(k)%file_surface(1)
            else
                shape%parts(k)%surface(1) = min(level, 1.0_c_float)
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_metal

    function api_model_set_roughness(model_path, number, material, level) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: level
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (level < 0.0_c_float) then
                shape%parts(k)%surface(2) = shape%parts(k)%file_surface(2)
            else
                ! Ganz glatte Flächen hätten unendlich scharfe Glanzlichter; wie beim Laden ein Mindestwert.
                shape%parts(k)%surface(2) = min(max(level, 0.05_c_float), 1.0_c_float)
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_roughness

    function api_model_set_emission(model_path, number, material, red, green, blue) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: red, green, blue
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (red < 0.0_c_float .or. green < 0.0_c_float .or. blue < 0.0_c_float) then
                shape%parts(k)%emissive = shape%parts(k)%file_emissive
            else
                shape%parts(k)%emissive = [red, green, blue]
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_emission

    function api_model_set_normal_strength(model_path, number, material, level) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: level
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (level < 0.0_c_float) then
                shape%parts(k)%normal_scale = shape%parts(k)%file_normal_scale
            else
                shape%parts(k)%normal_scale = level
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_normal_strength

    function api_model_set_occlusion_strength(model_path, number, material, level) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: level
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (level < 0.0_c_float) then
                shape%parts(k)%occlusion_strength = shape%parts(k)%file_occlusion_strength
            else
                shape%parts(k)%occlusion_strength = min(level, 1.0_c_float)
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_occlusion_strength

    ! Alphaschwelle eines Teils (Ausstanzen, auch unabhängig von der Mischart); negativ stellt die Datei wieder her.
    ! Über 1 heißt gerastert (Mischart dither): surface(4) = DITHER_CUTOFF, kein Alpha erreicht diese Schwelle, die
    ! Shader lesen sie als Raster statt Schwelle (shaders/dither.glsl).
    function api_model_set_alpha_cutoff(model_path, number, material, level) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: level
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (level < 0.0_c_float) then
                shape%parts(k)%surface(4) = shape%parts(k)%file_cutoff
            else if (level == 0.0_c_float) then
                ! 0 heißt nicht ausstanzen (Mischart deckend der Materialdatei).
                shape%parts(k)%surface(4) = 0.0_c_float
            else if (level > 1.0_c_float) then
                shape%parts(k)%surface(4) = DITHER_CUTOFF
            else
                shape%parts(k)%surface(4) = min(max(level, 1.0e-3_c_float), 1.0_c_float)
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_alpha_cutoff

    ! Streuung, Klarlack, Samtglanz und Glanzrichtung je Teil (die anderen Setzer meinen alle Teile).
    function api_model_set_part_scatter(model_path, number, material, amount, red, green, blue) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: amount, red, green, blue
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (amount < 0.0_c_float .or. red < 0.0_c_float .or. green < 0.0_c_float .or. blue < 0.0_c_float) then
                shape%parts(k)%scatter = shape%parts(k)%file_scatter
            else
                shape%parts(k)%scatter = [red, green, blue, min(amount, 1.0_c_float)]
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_part_scatter

    function api_model_set_part_coat(model_path, number, material, strength, roughness) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: strength, roughness
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (strength < 0.0_c_float) then
                shape%parts(k)%coat(1:2) = shape%parts(k)%file_coat(1:2)
            else
                shape%parts(k)%coat(1:2) = [min(strength, 1.0_c_float), min(max(roughness, 0.03_c_float), 1.0_c_float)]
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_part_coat

    function api_model_set_part_grain(model_path, number, material, strength, turn_degrees) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: strength, turn_degrees
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (strength < 0.0_c_float) then
                shape%parts(k)%coat(3:4) = shape%parts(k)%file_coat(3:4)
            else
                shape%parts(k)%coat(3:4) = [min(strength, 1.0_c_float), &
                                            turn_degrees * atan(1.0_c_float) / 45.0_c_float]
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_part_grain

    function api_model_set_part_sheen(model_path, number, material, red, green, blue) result(count)
        character(len=*), intent(in) :: model_path, material
        integer(c_int), intent(in) :: number
        real(c_float), intent(in) :: red, green, blue
        integer(c_int) :: count

        type(model), pointer :: shape
        integer :: model_index, k

        count = 0
        model_index = model_number(model_path)
        if (model_index == 0) return
        shape => model_files%material_model(model_index)
        if (.not. part_number_valid(shape, int(number))) return
        do k = 1, size(shape%parts)
            if (.not. part_chosen(shape, k, int(number), material)) cycle
            count = count + 1
            if (red < 0.0_c_float .or. green < 0.0_c_float .or. blue < 0.0_c_float) then
                shape%parts(k)%sheen(1:3) = shape%parts(k)%file_sheen(1:3)
            else
                shape%parts(k)%sheen(1:3) = [red, green, blue]
            end if
        end do
        call model_files%follow(model_index)
    end function api_model_set_part_sheen

    ! Nimmt Regeln (Programme, Karten, Sampler) auch für ein geladenes Modell an, bis rebuild_model sie anwendet. Ohne
    ! diesen Aufruf weist ein geladenes Modell Regeln ab. Nur im Entwicklungsmodus: Ein Paket (--release) soll auch mit
    ! einem Skript keine Regeln am geladenen Modell annehmen.
    function api_model_rules_live(path, on) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: on
        logical(c_bool) :: ok

        character(len=:), allocatable :: resolved

        ok = .false.
        if (.not. development_allowed("Modelle")) return
        if (len_trim(path) == 0) return
        resolved = asset_path(path)
        call model_files%set_rules_live(resolved, logical(on))
        ok = .true.
    end function api_model_rules_live

    function api_model_reload_allowed() result(allowed)
        logical(c_bool) :: allowed
        allowed = time_tools
    end function api_model_reload_allowed

    function api_model_open(path, building) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: building
        logical(c_bool) :: ok

        ok = api_model_open_status(path, building) == 1
    end function api_model_open

    function api_model_open_status(path, building) result(status)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: building
        integer(c_int) :: status
        character(len=:), allocatable :: resolved
        logical :: reported

        status = 0
        if (.not. development_allowed("Materialkandidat")) return
        if (len_trim(path) == 0) return
        resolved = asset_path(path)
        call model_files%set_rules_live(resolved, .false.)
        if (model_files%open_model(resolved, logical(building), texture_files, reported)) status = 1
        if (reported) status = -1
    end function api_model_open_status

    function api_model_close(path, keep) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: keep
        logical(c_bool) :: ok
        integer :: slot, generation

        slot = model_files%open_index
        ok = .false.
        if (slot == 0) return
        if (model_files%path_of(slot) /= asset_path(path)) return
        generation = model_files%geometry_generation_of(slot)
        call model_files%close_model(logical(keep))
        if (keep) then
            if (generation == model_files%geometry_generation_of(slot)) then
                call renew_model_details(slot)
            else
                call renew_model_details()
            end if
        end if
        ok = .true.
    end function api_model_close

    function api_model_round_path(slot) result(address)
        integer(c_int), intent(in) :: slot
        type(c_ptr) :: address
        character(:), allocatable :: path,root
        address=c_null_ptr
        if(.not.model_files%round_active.or.slot<1.or.slot>model_files%count()) return
        path=model_files%path_of(int(slot))
        root=game_directory()
        if(root/='') then
            if(index(path,root//'/')==1) path=path(len(root)+2:)
        end if
        address=shared_text(path)
    end function

    subroutine api_model_round_begin()
        call model_files%round_begin(texture_files)
    end subroutine

    function api_model_due(path) result(due)
        character(len=*), intent(in) :: path
        logical(c_bool) :: due
        due = model_files%due(asset_path(path),texture_files)
    end function

    function api_model_can_reset(path) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool) :: ok
        ok = model_files%valid(asset_path(path))
    end function

    subroutine api_model_decide(path)
        character(len=*), intent(in) :: path
        call model_files%decide(asset_path(path))
    end subroutine

    subroutine api_model_round_end()
        call model_files%round_end(texture_files)
    end subroutine api_model_round_end

    ! Baut ein geladenes Modell in place neu (Teile neu beschreiben, Netze neu bauen); Nummer und Entities
    ! bleiben. Danach gilt für Regeln wieder die Abweisung, auch wenn der Neuaufbau scheitert oder es den Pfad nicht
    ! mehr gibt: Die Freigabe endet auf jedem Weg. Nach dem Neuaufbau gelten Maße und Stufen aller Modelle neu
    ! (renew_model_details), wie nach dem Neuladen einer geänderten Datei; sonst zeigte eine Fernfassung auf einen
    ! geräumten Platz. Nur im Entwicklungsmodus.
    function api_model_rebuild(path) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool) :: ok

        character(len=:), allocatable :: resolved
        logical :: rebuilt, built_ok

        ok = .false.
        if (.not. development_allowed("Modelle")) return
        if (len_trim(path) == 0) return
        resolved = asset_path(path)
        if (.not. model_files%has(resolved)) then
            call model_files%set_rules_live(resolved, .false.)
            return
        end if
        rebuilt = model_files%rebuild(resolved, texture_files, built_ok)
        call model_files%set_rules_live(resolved, .false.)
        if (rebuilt) call renew_model_details()
        ok = logical(rebuilt .and. built_ok, c_bool)
    end function api_model_rebuild

    ! Nummer des Baus, aus dem das geladene Modell stammt; 0, wenn es nicht geladen ist.
    function api_model_generation(path) result(generation)
        character(len=*), intent(in) :: path
        integer(c_int) :: generation

        character(len=:), allocatable :: resolved

        generation = 0
        if (len_trim(path) == 0) return
        resolved = asset_path(path)
        if (model_files%has(resolved)) &
            generation = int(model_files%geometry_generation_of(model_files%index_of(resolved, texture_files)), c_int)
    end function api_model_generation

    ! Ob ein Teil dieses Materials eine abgeleitete Karte trägt, gleich woher die Regel kommt (Datei, .model, global).
    function api_model_part_derived(path, material) result(derived)
        character(len=*), intent(in) :: path, material
        logical(c_bool) :: derived

        type(model), pointer :: shape
        character(len=:), allocatable :: resolved
        integer :: k

        derived = .false.
        if (len_trim(path) == 0) return
        resolved = asset_path(path)
        if (.not. model_files%has(resolved)) return
        shape => model_files%material_model(model_files%index_of(resolved, texture_files))
        do k = 1, size(shape%parts)
            if (part_chosen(shape, k, 0, material)) derived = derived .or. any(shape%parts(k)%derived_ids > 0)
        end do
    end function api_model_part_derived

    subroutine api_model_set_draw_distance(model_path, distance)
        character(len=*), intent(in) :: model_path
        real(c_float), intent(in) :: distance

        integer :: model_index

        model_index = model_number(model_path)
        if (model_index > 0) model_draw_distance(model_index) = max(distance, 0.0_c_float)
        if (model_index > 0) call auto_chain(model_index)
    end subroutine api_model_set_draw_distance

end module api_models
