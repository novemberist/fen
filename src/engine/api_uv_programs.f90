! Skript-API der UV-Programme: Anlegen über feste Arbeitsbereiche, Regeln vor dem Laden, die 16 Materialuhren und
! das CPU-Orakel; die Angabe der wirksamen Farbe/Normale vor dem Laden und, für engine_scene, die Uhrwerte und der
! gepackte Vorrat je Bild; bis zu vier Eckpunktprogramme je Regel und das Orakel mit vollen Vierern; die
! Abhängigkeitskarte für sample (Regel vor dem Laden) und eine Karte als Daten für das Orakel. Dazu
! Materialprogramme mit mehreren Ausgängen, ihr Orakel, Materialregeln und Programmkarten; Farbprogramme,
! Programmkarten 1 und 2, Würfel, rohe Attribute und Modellmatrix wirken im Bild, Lichtprogramme nur spezialisiert.
! Parameter eines Materialprogramms je Entity und Materialteil zur Laufzeit, ohne neues Übersetzen oder Laden, und
! drei weitere unabhängige Materialvierer (Projektorspalten, dyn 0..2) je Entity und Materialteil, ohne die vier
! Parameter der Regel zu berühren. Das Orakel liest zwei Würfelplätze und cube-bias.
module api_uv_programs
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_double, c_float, c_int, c_int32_t, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use, intrinsic :: iso_fortran_env, only: real64
    use :: uv_programs
    use :: material_grid, only: grid_job, grid_size_ok, GRID_VALUE, GRID_COLOR, GRID_NORMAL
    use :: images, only: read_recipe_name
    use :: procedural_recipe, only: texture_recipe
    use :: engine_world, only: hud
    use :: uv_program_rules, only: uv_assignment, uv_dependent_map, material_assignment, UV_PART_COLOR, &
                                   UV_PART_PIPELINE, UV_PART_PARAMS
    use :: uv_program_maps, only: uv_sample_map, make_uv_sample_map, MAX_UV_MAP_SIDE, UV_MIP_FOLLOW, UV_COLOR_NUMERIC, &
                                  UV_COLOR_SRGB
    use :: project, only: asset_path
    use :: engine_world, only: model_files, scene_entities, texture_files, ENTITY_CAPACITY, MAX_MODELS, shared_text
    use :: models, only: model, model_part
    use :: renderer, only: draw_batch
    implicit none
    private
    public :: api_uv_program_code, api_uv_program_constants, api_uv_program_inputs, api_uv_program
    public :: api_retain_uv_program, api_drop_uv_program
    public :: api_remove_uv_program, api_uv_program_count, api_set_model_uv_program
    public :: api_evaluate_uv_program, api_uv_program_result
    public :: api_set_material_clock, api_material_clock, api_material_clock_rate
    public :: advance_material_clocks, reset_material_clocks
    public :: api_set_model_uv_inputs, api_set_model_uv_input_mode, material_clock_values, shared_uv_programs, &
        shared_uv_parts
    public :: api_set_model_dependent_map, api_uv_program_map_texels, api_uv_program_map
    public :: api_set_model_dependent_map_sampler, api_set_model_dependent_map_mip
    public :: api_set_entity_material_clock, api_entity_material_clock, api_entity_material_clock_routes, &
        api_evaluate_entity_uv_program
    public :: material_clock_run, model_clock_mask, forget_entity_material_clocks
    public :: api_material_program, api_evaluate_material_program, api_material_program_result
    public :: api_material_program_params, api_set_model_material_program, api_set_model_program_map
    public :: material_params_given
    public :: api_set_model_program_map_mip
    public :: program_map_image
    public :: api_set_model_material_params, api_model_material_param
    public :: api_set_entity_material_params, api_clear_entity_material_params, api_entity_material_param
    public :: api_entity_material_param_mask, material_param_run, entity_param_words, material_params_active, &
        any_entity_material_params, forget_entity_material_params, reset_entity_material_params
    public :: api_set_entity_material_extra, api_clear_entity_material_extra, api_entity_material_extra
    public :: api_entity_material_extra_mask, entity_extra_words
    public :: api_set_entity_program_map, api_clear_entity_program_map, api_entity_program_map
    public :: entity_program_map_texture, entity_program_map_run, entity_program_maps_active, &
        any_entity_program_maps, forget_entity_program_maps, reset_entity_program_maps
    ! Je Platz die vollständige Kennung: Wiederverwendung erbt niemals die Wahl der alten Entity.
    ! Zwei Wörter je Stufe, acht Vierbitfelder je Wort: Ziel XOR Quelle; null bedeutet Identität.
    type :: entity_clock_route
        integer :: owner = -1
        integer(c_int32_t) :: route(2, 0:1) = 0
    end type
    type(entity_clock_route), allocatable, save :: entity_routes(:)
    logical, protected, save :: entity_clock_routes_used = .false.
    integer, save :: routed_entities = 0
    ! Die abweichenden Bindungen einer Entity als Zahlenreihe für den Abzug. Feste Adresse, damit ein Spielstand je
    ! Entity mit einem Aufruf auskommt statt mit 32 Abfragen; erst die Zahl, dann je Bindung Stufe, Uhrplatz und
    ! Zieluhr. Höchstens 2 Stufen mal 16 Plätze.
    integer, parameter :: CLOCK_ROUTE_SLOTS = 1 + 3 * 2 * UV_CLOCKS
    integer(c_int), save, target :: clock_route_values(CLOCK_ROUTE_SLOTS) = 0
    ! Parameter eines Materialprogramms je Entity und Materialteil. Ein Eintrag gehört zu einer Entity (erste
    ! vollständige Kennung) und einem Teil (ab 1); mask sagt, welche der vier Vierer ausdrücklich gesetzt sind, die
    ! übrigen bleiben die der Materialregel. extra_mask und extra_words tragen dazu die drei zusätzlichen
    ! Materialvierer (dyn 0..2, Vorgabe null), unabhängig von den Parametern der Regel. Die Entities halten eine Kette
    ! von Einträgen; frei gewordene liegen an der Freiliste. Ohne gesetzte Angabe gibt es weder Feld noch Suche.
    type :: entity_param_entry
        integer :: part = 0
        integer :: owner = -1
        integer :: next = -1
        integer :: mask = 0
        integer :: extra_mask = 0
        integer(c_int32_t) :: words(16) = 0
        integer(c_int32_t) :: extra_words(12) = 0
    end type
    type(entity_param_entry), allocatable, save :: param_entries(:)
    integer, allocatable, save :: param_first(:)
    integer, save :: param_entry_count = 0, param_live = 0, param_free = -1
    ! Würfel-Programmkarten (Plätze 3 und 4) je Entity und Materialteil zur Laufzeit. Ein Eintrag gehört zur
    ! Entity (erste vollständige Kennung) und einem Teil; je Platz steht der Pfad, den das Skript schrieb, der
    ! aufgelöste Pfad und der Farbraum. texture ist das fertig gebaute Cube-Array beider Plätze (der nicht
    ! überschriebene Platz kommt aus dem Modell), partner merkt die Modellpfade, mit denen es gebaut wurde.
    ! Ohne Eintrag gibt es keine Suche und kein anderes Bild.
    type :: map_string
        character(len=:), allocatable :: text
    end type map_string
    type :: entity_map_slot
        logical :: used = .false.
        logical :: numeric = .false.
        type(map_string) :: given, resolved
    end type entity_map_slot
    type :: entity_map_entry
        integer :: part = 0
        integer :: owner = -1
        integer :: next = -1
        logical :: bound = .false.
        logical :: stale = .true.
        type(entity_map_slot) :: map(2)
        type(map_string) :: partner(2)
        logical :: partner_numeric(2) = .false.
        type(c_ptr) :: texture = c_null_ptr
    end type entity_map_entry
    type(entity_map_entry), allocatable, save :: map_entries(:)
    integer, allocatable, save :: map_first(:)
    integer, save :: map_entry_count = 0, map_live = 0, map_free = -1
    ! Rückgabe von api_set_entity_program_map: 0 abgewiesen, 1 schon gebunden, 2 wird beim nächsten Bild gebunden.
    integer, parameter :: ENTITY_MAP_READY = 1, ENTITY_MAP_PENDING = 2
    ! Sentinel der Leseabfrage für einen nicht gesetzten Parameter (wie material_program_result).
    real(c_double), parameter :: PARAM_ABSENT = -1.0e30_c_double
    ! Eingaben des Orakels als Floats: drei UV-Lagen, Farbe, Normale, Blick, vier Eckpunktergebnisse als Vierer, Basis
    ! T/B/N, Ergebnis jeder Abtastung; dahinter Teilkarten, Parameter, Attribute, Grundfarbe, Schattierungsnormale,
    ! Licht, Modellmatrix, Würfel, sample 1 und 2, die drei zusätzlichen Materialvierer (dyn 0..2), der feste
    ! Tiefenwert des Orakels, die Bildschirmlage (clip) und die Projektionsgrößen (projection), Ort im Modell, Weltort
    ! und Weltnormale (object, world, world-normal), die rohe Eckpunktfarbe, die Bildschirm-UV und der feste Abstand
    ! von scene-distance, die Größe des Bildpunkts für noise.
    integer, parameter :: UV_INPUT_FLOATS = 174
    ! Feste Adressen: Weltleeren und F5 ändern nur Inhalte.
    ! Platz für das längste Programm einer Stufe: Fragment 112, Eckpunkt 64, Licht 24.
    integer(c_int), save, target :: code_buffer(4, max(MAX_UV_VERTEX_INSTRUCTIONS, MAX_UV_FRAGMENT_INSTRUCTIONS)) = 0
    real(c_float), save, target :: constant_buffer(4, MAX_UV_CONSTANTS) = 0
    real(c_float), save, target :: input_buffer(UV_INPUT_FLOATS) = 0
    real(real64), save :: evaluated(4) = 0
    ! Ausgänge der letzten Auswertung eines Materialprogramms (Wert, Status) und die Parameter der nächsten
    ! Materialregel (vier Vierer, vor set_model_material_program gefüllt).
    real(real64), save :: outputs_evaluated(4, MAX_UV_OUTPUTS) = 0
    integer, save :: outputs_status(MAX_UV_OUTPUTS) = UV_FAILED, outputs_kind(MAX_UV_OUTPUTS) = 0
    real(c_float), save, target :: params_buffer(4, UV_PARAMS) = 0
    ! Die Karte des Orakels als gespeicherte Werte 0..1 (je Texel RGBA, zeilenweise, oberste Zeile zuerst) und die
    ! daraus angelegte Karte; ohne Karte (Breite 0) liefert sample den festen Wert aus uv_program_inputs.
    real(c_float), save, target :: map_buffer(4, MAX_UV_MAP_SIDE * MAX_UV_MAP_SIDE) = 0
    type(uv_sample_map), save :: oracle_map
    ! Nur vorbereitete Aufträge belegen Speicher. Die Generation überlebt Abbruch und Weltleeren.
    integer, parameter :: GRID_SLOTS = 32
    type :: grid_slot
        integer :: generation = 0
        type(grid_job), allocatable :: job
    end type
    type(grid_slot), save :: grids(GRID_SLOTS)
    public :: api_material_grid_begin, api_recipe_grid_begin, api_material_grid_step, api_material_grid_publish
    public :: api_remove_material_grid, clear_material_grids
    type(uv_clock_set), save :: clocks
    ! Der gepackte Vorrat für den Renderer (uv_program_pool%gpu_words) und der Stand, aus dem er stammt.
    integer(c_int32_t), allocatable, save, target :: packed_words(:,:)
    integer, save :: packed_version = -1
    ! Teile geladener Modelle mit Programm, je verschiedener Pipeline einer, und der Stand, aus dem sie stammen.
    type(draw_batch), allocatable, save, target :: prepared_parts(:)
    integer, save :: prepared_count = 0, prepared_built = -1
contains
    ! Stufe 0 Fragment, 1 Eckpunkt; target -1 nimmt genau diese Umleitung zurück.
    function api_set_entity_material_clock(entity, stage, source, target) result(ok)
        integer(c_int), intent(in) :: entity, stage, source, target
        logical(c_bool) :: ok
        integer :: slot, word, shift, destination
        integer(c_int32_t) :: mask
        ok = .false.
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (stage < 0 .or. stage > 1 .or. source < 0 .or. source >= UV_CLOCKS) return
        if (target < -1 .or. target >= UV_CLOCKS) return
        destination = int(target)
        if (target == -1) destination = int(source)
        ok = .true.
        if (.not. allocated(entity_routes)) then
            if (destination == source) return
            allocate (entity_routes(0:ENTITY_CAPACITY - 1))
        end if
        if (any(entity_routes(slot)%route /= 0)) routed_entities = routed_entities - 1
        if (entity_routes(slot)%owner /= entity) then
            entity_routes(slot)%owner = int(entity)
            entity_routes(slot)%route = 0
        end if
        word = source / 8 + 1
        shift = mod(source, 8) * 4
        mask = shiftl(15_c_int32_t, shift)
        entity_routes(slot)%route(word, stage) = &
            ior(iand(entity_routes(slot)%route(word, stage), not(mask)), &
                shiftl(int(ieor(destination, int(source)), c_int32_t), shift))
        if (any(entity_routes(slot)%route /= 0)) routed_entities = routed_entities + 1
        entity_clock_routes_used = routed_entities > 0
    end function

    subroutine forget_entity_material_clocks(slot)
        integer, intent(in) :: slot
        if (.not. allocated(entity_routes)) return
        if (slot < 0 .or. slot >= size(entity_routes)) return
        if (any(entity_routes(slot)%route /= 0)) routed_entities = routed_entities - 1
        entity_routes(slot) = entity_clock_route()
        entity_clock_routes_used = routed_entities > 0
    end subroutine

    function api_entity_material_clock(entity, stage, source) result(target)
        integer(c_int), intent(in) :: entity, stage, source
        integer(c_int) :: target
        integer :: slot
        integer(c_int32_t) :: route(2, 0:1)
        target = -1
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (stage < 0 .or. stage > 1 .or. source < 0 .or. source >= UV_CLOCKS) return
        route = clock_route_of(slot)
        target = ieor(source, int(ibits(route(source / 8 + 1, stage), mod(source, 8) * 4, 4), c_int))
    end function

    ! Alle vom Programm abweichenden Bindungen dieser Entity in fester Folge (erst Fragment, dann Eckpunkt; je Stufe
    ! der Uhrplatz aufsteigend). Ohne Wahl und ohne Feld bleibt die Zahl 0; eine unbekannte Kennung meldet -1.
    function api_entity_material_clock_routes(entity) result(address)
        integer(c_int), intent(in) :: entity
        type(c_ptr) :: address
        integer :: slot, stage, source, destination, count
        integer(c_int32_t) :: route(2, 0:1)
        address = c_loc(clock_route_values)
        clock_route_values = 0
        clock_route_values(1) = -1_c_int
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        clock_route_values(1) = 0
        if (.not. allocated(entity_routes)) return
        route = clock_route_of(slot)
        count = 0
        do stage = 0, 1
            do source = 0, UV_CLOCKS - 1
                destination = ieor(source, int(ibits(route(source / 8 + 1, stage), mod(source, 8) * 4, 4), c_int))
                if (destination /= source) then
                    clock_route_values(2 + 3 * count) = int(stage, c_int)
                    clock_route_values(3 + 3 * count) = int(source, c_int)
                    clock_route_values(4 + 3 * count) = int(destination, c_int)
                    count = count + 1
                end if
            end do
        end do
        clock_route_values(1) = int(count, c_int)
    end function

    function clock_route_of(slot, mask) result(route)
        integer, intent(in) :: slot
        integer(c_int32_t), optional, intent(in) :: mask(2)
        integer(c_int32_t) :: route(2, 0:1)
        route = 0
        if (.not. allocated(entity_routes)) return
        if (slot < 0 .or. slot >= size(entity_routes)) return
        if (entity_routes(slot)%owner /= scene_entities%handle_of(slot)) return
        route = entity_routes(slot)%route
        if (present(mask)) then
            route(:, 0) = iand(route(:, 0), mask)
            route(:, 1) = iand(route(:, 1), mask)
        end if
    end function

    ! Ohne aktive Wahl keine Teile durchsuchen; Modelle ohne gelesene Uhr teilen ihre Aufträge wie zuvor.
    function model_clock_mask(shown) result(mask)
        type(model), intent(in) :: shown
        integer(c_int32_t) :: mask(2), clocks_read
        integer :: part, clock, word
        mask = 0
        if (.not. entity_clock_routes_used) return
        clocks_read = 0
        do part = 1, size(shown%parts)
            clocks_read = ior(clocks_read, shown%parts(part)%uv_program(4))
        end do
        do clock = 0, UV_CLOCKS - 1
            if (.not. btest(clocks_read, clock)) cycle
            word = clock / 8 + 1
            mask(word) = ior(mask(word), shiftl(15_c_int32_t, mod(clock, 8) * 4))
        end do
    end function

    ! Ein zusammenhängender Lauf gleicher Bindungen. Keine Umordnung (auch bei Durchsichtigem), keine neue Liste.
    ! Aufgerufen vor dem Ersetzen der Entityplätze durch Knoten-/Hautmatrizen, in beiden Kameraaufbereitungen.
    subroutine material_clock_run(order, first, count, mask, route)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first
        integer, intent(inout) :: count
        integer(c_int32_t), intent(in) :: mask(2)
        integer(c_int32_t), intent(out) :: route(2, 0:1)
        integer :: i
        route = 0
        if (all(mask == 0) .or. count <= 0) return
        route = clock_route_of(int(order(first + 1)), mask)
        do i = 2, count
            if (any(clock_route_of(int(order(first + i)), mask) /= route)) then
                count = i - 1
                return
            end if
        end do
    end subroutine

    function api_evaluate_entity_uv_program(entity, program, single) result(status)
        integer(c_int), intent(in) :: entity, program
        logical(c_bool), intent(in) :: single
        integer(c_int) :: status
        status = -1
        evaluated = 0
        if (scene_entities%resolve(int(entity)) < 0) return
        status = api_evaluate_uv_program(program, single, entity)
    end function

    function api_uv_program_code() result(address)
        type(c_ptr) :: address
        address = c_loc(code_buffer)
    end function
    function api_uv_program_constants() result(address)
        type(c_ptr) :: address
        address = c_loc(constant_buffer)
    end function
    function api_uv_program_inputs() result(address)
        type(c_ptr) :: address
        address = c_loc(input_buffer)
    end function

    function api_uv_program(stage, instructions, constants, result) result(id)
        integer(c_int), intent(in) :: stage, instructions, constants, result
        integer(c_int) :: id
        type(uv_program) :: program
        character(len=:), allocatable :: error
        integer :: limit
        id = -1
        limit = MAX_UV_FRAGMENT_INSTRUCTIONS
        if (stage == UV_STAGE_VERTEX) limit = MAX_UV_VERTEX_INSTRUCTIONS
        if (instructions < 1 .or. instructions > limit) then
            print '(a)', 'UV-Programm: Zahl der Anweisungen außerhalb des Arbeitsbereichs.'
            return
        end if
        if (constants < 0 .or. constants > MAX_UV_CONSTANTS) then
            print '(a)', 'UV-Programm: Zahl der Konstantenvierer außerhalb 0..64.'
            return
        end if
        call make_uv_program(int(stage), int(code_buffer(:, :instructions), c_int32_t), &
                             constant_buffer(:, :constants), int(result), program, error)
        if (len(error) == 0) id = int(model_files%uv_programs%programs%publish(program, error), c_int)
        if (len(error) > 0) print '(a)', error
    end function api_uv_program

    function api_retain_uv_program(program) result(ok)
        integer(c_int), intent(in) :: program
        logical(c_bool) :: ok
        ok = model_files%uv_programs%programs%retain(int(program))
    end function

    subroutine api_drop_uv_program(program)
        integer(c_int), intent(in) :: program
        call model_files%uv_programs%programs%drop(int(program))
    end subroutine

    subroutine api_remove_uv_program(program)
        integer(c_int), intent(in) :: program
        call model_files%uv_programs%programs%remove(int(program))
    end subroutine

    function api_uv_program_count() result(n)
        integer(c_int) :: n
        n = int(model_files%uv_programs%programs%count(), c_int)
    end function

    ! Regel vor dem Laden: Ein geladenes Modell lehnt jede Änderung ab (wie set_model_full_materials), damit der
    ! spätere Ladeweg Attribute und Pipelines einmal festlegt.
    function api_set_model_uv_program(path, material, map, inherit, fragment, vertex_a, vertex_b, vertex_c, vertex_d, &
                                      basis) result(ok)
        character(len=*), intent(in) :: path, material
        integer(c_int), intent(in) :: map, fragment, vertex_a, vertex_b, vertex_c, vertex_d, basis
        logical(c_bool), intent(in) :: inherit
        logical(c_bool) :: ok
        type(uv_assignment) :: a
        character(len=:), allocatable :: error, resolved
        ok = .false.
        resolved = asset_path(path)
        if (model_files%has(resolved)) then
            if (.not. model_files%rules_live(resolved)) then
                print '(3a)', 'UV-Programm: Zuweisung für ', path, ' muss vor dem Laden gesetzt werden; alter Stand bleibt.'
                return
            end if
        end if
        a%fragment = int(fragment); a%basis = int(basis)
        a%vertex = [int(vertex_a), int(vertex_b), int(vertex_c), int(vertex_d)]
        ok = logical(model_files%uv_programs%set(resolved, material, int(map), logical(inherit), a, error), c_bool)
        if (.not. ok) print '(2a)', error, ' Alter Stand bleibt.'
    end function api_set_model_uv_program

    ! Orakel über die Eingaben in uv_program_inputs und die Materialuhren: 0 Ergebnis, 1 festes Fehlerergebnis
    ! ((0, 0), im Eckpunkt (0, 0, 0, 0)), -1 unbekannte Kennung. Das Ergebnis liest uv_program_result (0..3).
    function api_evaluate_uv_program(program, single, entity) result(status)
        integer(c_int), intent(in) :: program
        logical(c_bool), intent(in) :: single
        integer(c_int) :: status
        integer(c_int), optional, intent(in) :: entity
        integer :: clock, target
        type(uv_program) :: code
        type(uv_inputs) :: inputs
        real(c_float) :: uv32(2), whole32(4)
        real(real64) :: uv64(2)
        logical :: found
        integer :: outcome
        evaluated = 0; status = -1
        call model_files%uv_programs%programs%fetch(int(program), code, found)
        if (.not. found) return
        call oracle_inputs(inputs)
        if (present(entity)) then
            do clock = 0, UV_CLOCKS - 1
                target = api_entity_material_clock(entity, int(code%stage, c_int), int(clock, c_int))
                if (target < 0) return
                inputs%clocks(clock) = clocks%value(target)
            end do
        end if
        if (single .and. oracle_map%valid()) then
            call evaluate_uv32(code, inputs, uv32, outcome, whole=whole32, texels=oracle_map)
            evaluated = whole32
        else if (single) then
            call evaluate_uv32(code, inputs, uv32, outcome, whole=whole32)
            evaluated = whole32
        else if (oracle_map%valid()) then
            call evaluate_uv64(code, inputs, uv64, outcome, whole=evaluated, texels=oracle_map)
        else
            call evaluate_uv64(code, inputs, uv64, outcome, whole=evaluated)
        end if
        status = int(outcome, c_int)
    end function api_evaluate_uv_program

    ! Die Eingaben des Orakels aus input_buffer und die Materialuhren.
    subroutine oracle_inputs(inputs)
        type(uv_inputs), intent(out) :: inputs
        inputs%uv = reshape(real(input_buffer(1:6), real64), [2, UV_LAYERS])
        inputs%color = input_buffer(7:10)
        inputs%normal = input_buffer(11:13)
        inputs%view = input_buffer(14:16)
        inputs%vertex = reshape(real(input_buffer(17:32), real64), [4, UV_VERTEX_RESULTS])
        inputs%basis = reshape(real(input_buffer(33:41), real64), [3, 3])
        inputs%sampled = input_buffer(42:45)
        inputs%maps = reshape(real(input_buffer(46:69), real64), [4, UV_PART_MAPS])
        inputs%params = reshape(real(input_buffer(70:85), real64), [4, UV_PARAMS])
        inputs%attributes = reshape(real(input_buffer(86:101), real64), [4, UV_ATTRIBUTES])
        inputs%base_color = input_buffer(102:105)
        inputs%shading_normal = input_buffer(106:108)
        inputs%light = input_buffer(109:111)
        ! Zeilen der Modellmatrix nacheinander.
        inputs%model = transpose(reshape(real(input_buffer(112:120), real64), [3, 3]))
        inputs%cubed = input_buffer(121:124)
        inputs%sampled_maps = reshape(real(input_buffer(125:132), real64), [4, UV_SAMPLE_MAPS - 1])
        inputs%dynamic = reshape(real(input_buffer(133:144), real64), [4, UV_DYNAMICS])
        ! Fester Vierer des zweiten Würfelplatzes (cube 4), hinter den übrigen Eingaben.
        inputs%cubed2 = input_buffer(145:148)
        ! Fester Tiefenwert des Orakels, Bildschirmlage und Projektionsgrößen (scene-depth, clip, projection).
        inputs%scene_depth = input_buffer(149)
        inputs%clip = input_buffer(150:153)
        inputs%projection = input_buffer(154:157)
        inputs%object = input_buffer(158:160)
        inputs%world = input_buffer(161:163)
        inputs%world_normal = input_buffer(164:166)
        inputs%vertex_color = input_buffer(167:170)
        inputs%screen_uv = input_buffer(171:172)
        inputs%scene_distance = input_buffer(173)
        inputs%footprint = input_buffer(174)
        inputs%clocks = clocks%value
    end subroutine oracle_inputs

    ! Materialprogramm aus den Arbeitsbereichen; outputs trägt je Ausgang ein Byte (Art · 8 + Register, erster
    ! Ausgang im niedrigsten Byte, Arten 1 uv, 2 albedo, 3 emission, 4 final, 5 diffuse, 6 vertex). Kennung oder -1.
    function api_material_program(stage, instructions, constants, outputs) result(id)
        integer(c_int), intent(in) :: stage, instructions, constants, outputs
        integer(c_int) :: id
        type(uv_program) :: program
        character(len=:), allocatable :: error
        integer :: kinds(MAX_UV_OUTPUTS), registers(MAX_UV_OUTPUTS), n, word, k, limit
        id = -1
        limit = MAX_UV_FRAGMENT_INSTRUCTIONS
        if (stage == UV_STAGE_VERTEX) limit = MAX_UV_VERTEX_INSTRUCTIONS
        if (stage == UV_STAGE_LIGHT) limit = MAX_UV_LIGHT_INSTRUCTIONS
        if (instructions < 1 .or. instructions > limit) then
            print '(a)', 'Materialprogramm: Zahl der Anweisungen außerhalb des Arbeitsbereichs.'
            return
        end if
        if (constants < 0 .or. constants > MAX_UV_CONSTANTS) then
            print '(a)', 'Materialprogramm: Zahl der Konstantenvierer außerhalb 0..64.'
            return
        end if
        word = int(outputs); n = 0
        do k = 1, MAX_UV_OUTPUTS
            if (word <= 0) exit
            n = n + 1
            kinds(n) = modulo(word, 256) / 8; registers(n) = modulo(word, 8)
            word = word / 256
        end do
        if (n == 0 .or. word /= 0 .or. any(kinds(:n) == 0)) then
            print '(a)', 'Materialprogramm: Ausgänge als 1..4 Bytes (Art · 8 + Register) ohne Lücke.'
            return
        end if
        call make_material_program(int(stage), int(code_buffer(:, :instructions), c_int32_t), &
                                   constant_buffer(:, :constants), kinds(:n), registers(:n), program, error)
        if (len(error) == 0) id = int(model_files%uv_programs%programs%publish(program, error), c_int)
        if (len(error) > 0) print '(a)', error
    end function api_material_program

    integer function reserve_grid(width, height) result(id)
        integer, intent(in) :: width, height
        integer :: slot
        id = -1
        do slot=1,GRID_SLOTS
            if (allocated(grids(slot)%job) .or. grids(slot)%generation >= huge(0)/GRID_SLOTS) cycle
            allocate(grids(slot)%job)
            allocate(grids(slot)%job%pixels(4,width,height))
            id = grids(slot)%generation*GRID_SLOTS+slot
            return
        end do
    end function

    integer function grid_index(id) result(slot)
        integer, intent(in) :: id
        slot = 0
        if (id <= 0) return
        slot = modulo(id-1,GRID_SLOTS)+1
        if (.not. allocated(grids(slot)%job) .or. grids(slot)%generation /= (id-1)/GRID_SLOTS) slot = 0
    end function

    function api_material_grid_begin(program, width, height, output, channel, fixed_clock, clock_time) result(id)
        integer(c_int), intent(in) :: program, width, height, output, channel
        logical(c_bool), intent(in) :: fixed_clock
        real(c_double), intent(in) :: clock_time
        integer(c_int) :: id
        type(uv_program) :: code
        logical :: found
        id = -1
        if (fixed_clock .and. .not. ieee_is_finite(clock_time)) return
        if (.not. grid_size_ok(width,height) .or. channel<GRID_COLOR .or. channel>GRID_NORMAL) return
        call model_files%uv_programs%programs%fetch(int(program), code, found)
        if (.not. found) return
        if (output < 1 .or. output > code%outputs) return
        id = reserve_grid(width,height)
        if (id < 0) return
        associate (job => grids(grid_index(id))%job)
            job%program = code
            call oracle_inputs(job%inputs)
            if (fixed_clock) job%inputs%clocks = clock_time
            job%texels = oracle_map
            job%output = output
            job%channel = channel
        end associate
    end function

    function api_recipe_grid_begin(name) result(id)
        character(len=*), intent(in) :: name
        integer(c_int) :: id
        type(texture_recipe) :: recipe
        character(len=:), allocatable :: channel, error
        integer :: width, height
        id = -1
        call read_recipe_name(name,recipe,width,height,channel,error)
        if (len(error)>0) return
        if (.not. grid_size_ok(width,height)) return
        id = reserve_grid(width,height)
        if (id < 0) return
        associate (job => grids(grid_index(id))%job)
            job%from_recipe = .true.
            job%recipe = recipe
            select case (channel)
            case ("value")
                job%channel = GRID_VALUE
            case ("normal")
                job%channel = GRID_NORMAL
                allocate(job%heights(width*height))
            end select
        end associate
    end function

    function api_material_grid_step(id, rows) result(status)
        integer(c_int), intent(in) :: id, rows
        integer(c_int) :: status
        integer :: slot
        status = -1
        slot = grid_index(id)
        if (slot == 0) return
        status = grids(slot)%job%advance(rows)
        if (status < 0) call api_remove_material_grid(id)
    end function

    function api_material_grid_publish(id, image) result(handle)
        integer(c_int), intent(in) :: id, image
        integer(c_int) :: handle
        integer :: slot
        handle = -1
        slot = grid_index(id)
        if (slot == 0) return
        associate (job => grids(slot)%job)
            if (job%next /= size(job%pixels,3)) return
            handle = hud%boxes%images%write(image,job%pixels)
        end associate
        if (handle > 0) call api_remove_material_grid(id)
    end function

    subroutine api_remove_material_grid(id)
        integer(c_int), intent(in) :: id
        integer :: slot
        slot = grid_index(id)
        if (slot == 0) return
        deallocate(grids(slot)%job)
        grids(slot)%generation = grids(slot)%generation+1
    end subroutine

    subroutine clear_material_grids()
        integer :: slot
        do slot=1,GRID_SLOTS
            if (allocated(grids(slot)%job)) call api_remove_material_grid(grids(slot)%generation*GRID_SLOTS+slot)
        end do
    end subroutine

    ! Orakel aller Ausgänge über uv_program_inputs und die Materialuhren; -1 unbekannte Kennung, sonst die Zahl
    ! der Ausgänge. Werte und Status liest material_program_result.
    function api_evaluate_material_program(program, single) result(count)
        integer(c_int), intent(in) :: program
        logical(c_bool), intent(in) :: single
        integer(c_int) :: count
        type(uv_program) :: code
        type(uv_inputs) :: inputs
        real(c_float) :: values32(4, MAX_UV_OUTPUTS)
        logical :: found
        count = -1
        outputs_evaluated = 0; outputs_status = UV_FAILED; outputs_kind = 0
        call model_files%uv_programs%programs%fetch(int(program), code, found)
        if (.not. found) return
        call oracle_inputs(inputs)
        if (single .and. oracle_map%valid()) then
            call evaluate_program32(code, inputs, values32, outputs_status, texels=oracle_map)
            outputs_evaluated = values32
        else if (single) then
            call evaluate_program32(code, inputs, values32, outputs_status)
            outputs_evaluated = values32
        else if (oracle_map%valid()) then
            call evaluate_program64(code, inputs, outputs_evaluated, outputs_status, texels=oracle_map)
        else
            call evaluate_program64(code, inputs, outputs_evaluated, outputs_status)
        end if
        outputs_kind = code%output_kind
        count = int(code%outputs, c_int)
    end function api_evaluate_material_program

    ! Ausgang output (0..3) der letzten Auswertung: component 0..3 der Vierer, 4 der Status (0 Wert, 1 festes
    ! Fehlerergebnis), 5 die Art (0 kein Ausgang); -1e30 bei anderen Nummern.
    function api_material_program_result(output, component) result(value)
        integer(c_int), intent(in) :: output, component
        real(c_double) :: value
        value = -1.0e30_c_double
        if (output < 0 .or. output >= MAX_UV_OUTPUTS) return
        select case (component)
        case (0:3); value = outputs_evaluated(component + 1, output + 1)
        case (4); value = outputs_status(output + 1)
        case (5); value = outputs_kind(output + 1)
        end select
    end function

    ! Die vier Parametervierer des Arbeitsbereichs (für decal_set_material).
    function material_params_given() result(values)
        real(c_float) :: values(4, 4)
        values = params_buffer(:, 1:4)
    end function

    function api_material_program_params() result(address)
        type(c_ptr) :: address
        address = c_loc(params_buffer)
    end function

    ! Materialregel vor dem Laden (wie set_model_uv_program); Parameter aus material_program_params. color, light und
    ! vertex 0 heißen keins, alle 0 ausdrücklich kein Materialprogramm. Eine Regel mit Farbprogramm wirkt im Bild (auch
    ! mit Würfel, Attributen, Modellmatrix), ebenso eine mit Lichtprogramm. scene_depth gibt die Tiefe nach dem
    ! deckenden Durchgang frei (scene-depth, clip, projection), nur für durchscheinend gezeichnete Teile und nicht mit
    ! cube. shadow ist ein Programm der Maske im Schatten (nur Ausgang surface), 0 keins.
    function api_set_model_material_program(path, material, inherit, color, light, vertex_a, vertex_b, specular, fog, &
                                            basis, scene_depth, shadow) result(ok)
        character(len=*), intent(in) :: path, material
        logical(c_bool), intent(in) :: inherit
        integer(c_int), intent(in) :: color, light, vertex_a, vertex_b, specular, fog, basis, shadow
        logical(c_bool), intent(in) :: scene_depth
        logical(c_bool) :: ok
        type(material_assignment) :: a
        character(len=:), allocatable :: error, resolved
        ok = .false.
        resolved = asset_path(path)
        if (model_files%has(resolved)) then
            if (.not. model_files%rules_live(resolved)) then
                print '(3a)', 'Materialregel: Angabe für ', path, ' muss vor dem Laden gesetzt werden; alter Stand bleibt.'
                return
            end if
        end if
        a%color = int(color); a%light = int(light); a%vertex = [int(vertex_a), int(vertex_b)]
        a%specular = int(specular); a%fog = int(fog); a%basis = int(basis); a%params = params_buffer
        a%scene_depth = logical(scene_depth)
        a%shadow = int(shadow)
        ok = logical(model_files%uv_programs%set_material(resolved, material, logical(inherit), a, error), c_bool)
        if (.not. ok) print '(2a)', error, ' Alter Stand bleibt.'
    end function api_set_model_material_program

    ! Ändert den Parametervierer index (0..3) der ausdrücklichen Materialregel (Pfad, Material; leer: die des
    ! Modells) zur Laufzeit, ohne Neuladen und ohne Zeichenaufträge je Entity: Der Wert geht in die gespeicherte Regel
    ! (später gebaute Teile und ein Neuaufbau lesen ihn) und in die Teilwörter 13..28 der geladenen Teile, die diese
    ! Regel bestimmt; jede Entity des Modells zeichnet ihn, soweit sie keine eigene Angabe hat. Atomar: Abgewiesen
    ! wird (false, nichts ändert sich) ohne diese Regel mit Farb- oder Lichtprogramm, bei einem Vierer außerhalb 0..3
    ! oder einem nicht endlichen Wert (außerhalb von Float32 ebenso).
    function api_set_model_material_params(path, material, index, red, green, blue, alpha) result(ok)
        character(len=*), intent(in) :: path, material
        integer(c_int), intent(in) :: index
        real(c_double), intent(in) :: red, green, blue, alpha
        logical(c_bool) :: ok
        real(c_float) :: values(4)
        character(len=:), allocatable :: resolved, loaded_path
        type(model), pointer :: shown
        integer :: i, part, k, at
        logical :: staging
        ok = .false.
        values = [real(red, c_float), real(green, c_float), real(blue, c_float), real(alpha, c_float)]
        if (.not. all(ieee_is_finite(values))) return
        resolved = asset_path(path)
        staging = .false.
        if (model_files%open_index > 0) staging = model_files%path_of(model_files%open_index) == resolved
        if (.not. model_files%uv_programs%set_material_params(resolved, material, int(index), values, staging)) return
        do i = 1, min(model_files%count(), MAX_MODELS)
            if (staging .and. i /= model_files%open_index) cycle
            loaded_path = model_files%path_of(i)
            if (len(loaded_path) < len(resolved)) cycle
            if (loaded_path(:len(resolved)) /= resolved) cycle
            ! Dasselbe Modell oder eine seiner automatischen Stufen ("<pfad>@lod<n>").
            if (len(loaded_path) > len(resolved)) then
                if (loaded_path(len(resolved) + 1:min(len(loaded_path), len(resolved) + 4)) /= '@lod') cycle
            end if
            shown => model_files%material_model(i)
            if (.not. allocated(shown%parts)) cycle
            do part = 1, size(shown%parts)
                if (shown%parts(part)%uv_program(UV_PART_COLOR) == 0) cycle
                if (allocated(shown%parts(part)%material)) then
                    if (.not. model_files%uv_programs%rule_governs(resolved, material, shown%parts(part)%material)) cycle
                else
                    if (.not. model_files%uv_programs%rule_governs(resolved, material, '')) cycle
                end if
                at = UV_PART_PARAMS + 4 * int(index)
                do k = 1, 4
                    shown%parts(part)%uv_program(at + k - 1) = transfer(values(k), 0_c_int32_t)
                end do
            end do
        end do
        ok = .true.
    end function api_set_model_material_params

    ! Komponente component (0..3) des Parametervierers index der ausdrücklichen Materialregel (Pfad, Material);
    ! -1e30 ohne diese Regel oder bei ungültigem Vierer.
    function api_model_material_param(path, material, index, component) result(value)
        character(len=*), intent(in) :: path, material
        integer(c_int), intent(in) :: index, component
        real(c_double) :: value
        real(c_float) :: values(4)
        logical :: found
        value = PARAM_ABSENT
        if (component < 0 .or. component > 3) return
        call model_files%uv_programs%material_params(asset_path(path), material, int(index), values, found)
        if (found) value = real(values(component + 1), c_double)
    end function api_model_material_param

    ! Programmkarte slot 1..4 vor dem Laden (Angaben wie set_model_dependent_map_sampler); 1 und 2 wirken als Karte,
    ! 3 und 4 als Würfel. Die Mipstufe folgt dem Filter (eigener Mipfilter in ..._mip).
    function api_set_model_program_map(path, material, slot, inherit, image, color_space, wrap_u, wrap_v, nearest, &
                                       mips, anisotropy) result(ok)
        character(len=*), intent(in) :: path, material, image
        integer(c_int), intent(in) :: slot, color_space, wrap_u, wrap_v, anisotropy
        logical(c_bool), intent(in) :: inherit, nearest, mips
        logical(c_bool) :: ok
        ok = api_set_model_program_map_mip(path, material, slot, inherit, image, color_space, wrap_u, wrap_v, &
            nearest, mips, anisotropy, int(UV_MIP_FOLLOW, c_int))
    end function api_set_model_program_map

    ! Wie api_set_model_program_map, dazu mip_filter 0 wie der Filter, 1 nächste Mipstufe, 2 linear zwischen
    ! Stufen; ``:mips false`` bleibt Stufe 0 und macht ihn wirkungslos. Auch die Würfelplätze 3 und 4 nehmen einen
    ! eigenen Mipfilter an (ein Sampler für beide zusammen, deshalb muss er übereinstimmen).
    function api_set_model_program_map_mip(path, material, slot, inherit, image, color_space, wrap_u, wrap_v, nearest, &
                                           mips, anisotropy, mip_filter) result(ok)
        character(len=*), intent(in) :: path, material, image
        integer(c_int), intent(in) :: slot, color_space, wrap_u, wrap_v, anisotropy, mip_filter
        logical(c_bool), intent(in) :: inherit, nearest, mips
        logical(c_bool) :: ok
        type(uv_dependent_map) :: map
        character(len=:), allocatable :: error, resolved
        ok = .false.
        resolved = asset_path(path)
        if (model_files%has(resolved)) then
            if (.not. model_files%rules_live(resolved)) then
                print '(3a)', 'Programmkarte: Angabe für ', path, ' muss vor dem Laden gesetzt werden; alter Stand bleibt.'
                return
            end if
        end if
        map%image = ''
        if (len(image) > 0) map%image = program_map_image(image)
        map%color_space = int(color_space); map%wrap = [int(wrap_u), int(wrap_v)]
        map%nearest = logical(nearest); map%mips = logical(mips); map%anisotropy = int(anisotropy)
        map%mip_filter = int(mip_filter)
        ok = logical(model_files%uv_programs%set_program_map(resolved, material, int(slot), logical(inherit), map, &
                                                             error), c_bool)
        if (.not. ok) print '(2a)', error, ' Alter Stand bleibt.'
    end function api_set_model_program_map_mip

    ! Bild einer Programmkarte 1 oder 2: ein Pfad (aufgelöst) oder mehrere, durch | getrennt, als Schichtbild
    ! layers:<a>|<b>|… mit aufgelösten Pfaden in derselben Folge (Schicht 0 zuerst).
    function program_map_image(image) result(resolved)
        character(len=*), intent(in) :: image
        character(len=:), allocatable :: resolved
        integer :: first, bar
        if (index(image, '|') == 0) then
            resolved = asset_path(image)
            return
        end if
        resolved = 'layers:'
        first = 1
        do
            bar = index(image(first:), '|')
            if (bar == 0) then
                resolved = resolved // asset_path(image(first:))
                exit
            end if
            resolved = resolved // asset_path(image(first:first + bar - 2)) // '|'
            first = first + bar
        end do
    end function program_map_image

    function api_uv_program_result(component) result(value)
        integer(c_int), intent(in) :: component
        real(c_double) :: value
        value = -1.0e30_c_double
        if (component >= 0 .and. component <= 3) value = evaluated(component + 1)
    end function

    function api_set_material_clock(clock, start, rate) result(ok)
        integer(c_int), intent(in) :: clock
        real(c_double), intent(in) :: start, rate
        logical(c_bool) :: ok
        ok = logical(clocks%set(int(clock), real(start, real64), real(rate, real64)), c_bool)
        if (.not. ok) print '(a)', 'Materialuhr: Nummer 0..15, Wert und Rate endlich; alter Stand bleibt.'
    end function

    function api_material_clock(clock) result(value)
        integer(c_int), intent(in) :: clock
        real(c_double) :: value
        value = -1.0e30_c_double
        if (clock >= 0 .and. clock < UV_CLOCKS) value = clocks%value(clock)
    end function

    function api_material_clock_rate(clock) result(value)
        integer(c_int), intent(in) :: clock
        real(c_double) :: value
        value = -1.0e30_c_double
        if (clock >= 0 .and. clock < UV_CLOCKS) value = clocks%rate(clock)
    end function

    ! Vor dem Laden; _UV_COLOR und _UV_NORMAL werden Eingaben der UV-Programme dieses Modells. false, wenn das
    ! Modell schon geladen ist und die Angabe abweicht (alter Stand bleibt).
    function api_set_model_uv_inputs(path, enabled) result(ok)
        character(len=*), intent(in) :: path
        logical(c_bool), intent(in) :: enabled
        logical(c_bool) :: ok
        ok = .false.
        if (len(path) == 0) return
        ok = logical(model_files%set_uv_inputs(asset_path(path), logical(enabled)), c_bool)
    end function api_set_model_uv_inputs

    ! Wie api_set_model_uv_inputs mit Bits (1 _UV_COLOR/_UV_NORMAL, 2 rohe Attribute _MP_k); andere Werte false.
    function api_set_model_uv_input_mode(path, mode) result(ok)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: mode
        logical(c_bool) :: ok
        ok = .false.
        if (len(path) == 0 .or. mode < 0 .or. mode > 3) return
        ok = logical(model_files%set_uv_input_mode(asset_path(path), int(mode)), c_bool)
    end function api_set_model_uv_input_mode

    ! Regel vor dem Laden für die Abhängigkeitskarte (sample 0) der Teile mit Material material (leer: alle). image
    ! leer heißt ausdrücklich keine Karte; inherit nimmt die eigene Regel zurück. Ein geladenes Modell lehnt ab.
    function api_set_model_dependent_map(path, material, inherit, image, color_space, wrap_u, wrap_v, nearest, mips) &
        result(ok)
        character(len=*), intent(in) :: path, material, image
        logical(c_bool), intent(in) :: inherit, nearest, mips
        integer(c_int), intent(in) :: color_space, wrap_u, wrap_v
        logical(c_bool) :: ok
        ! Die ursprüngliche native Schnittstelle bleibt mit identischer Bedeutung erhalten.
        ok = api_set_model_dependent_map_sampler(path, material, inherit, image, color_space, wrap_u, wrap_v, &
                                                nearest, mips, 0_c_int)
    end function api_set_model_dependent_map

    function api_set_model_dependent_map_sampler(path, material, inherit, image, color_space, wrap_u, wrap_v, &
                                                nearest, mips, anisotropy) result(ok)
        character(len=*), intent(in) :: path, material, image
        logical(c_bool), intent(in) :: inherit, nearest, mips
        integer(c_int), intent(in) :: color_space, wrap_u, wrap_v
        integer(c_int), intent(in) :: anisotropy
        logical(c_bool) :: ok
        ! Der Mipfilter folgt dem Filter (eigene Angabe in ..._mip).
        ok = api_set_model_dependent_map_mip(path, material, inherit, image, color_space, wrap_u, wrap_v, nearest, &
                                            mips, anisotropy, int(UV_MIP_FOLLOW, c_int))
    end function api_set_model_dependent_map_sampler

    ! Wie api_set_model_dependent_map_sampler, dazu mip_filter 0 wie der Filter, 1 nächste Mipstufe, 2 linear
    ! zwischen Stufen; ``:mips false`` bleibt Stufe 0 und macht ihn wirkungslos.
    function api_set_model_dependent_map_mip(path, material, inherit, image, color_space, wrap_u, wrap_v, &
                                             nearest, mips, anisotropy, mip_filter) result(ok)
        character(len=*), intent(in) :: path, material, image
        logical(c_bool), intent(in) :: inherit, nearest, mips
        integer(c_int), intent(in) :: color_space, wrap_u, wrap_v
        integer(c_int), intent(in) :: anisotropy, mip_filter
        logical(c_bool) :: ok
        type(uv_dependent_map) :: map
        character(len=:), allocatable :: error, resolved
        ok = .false.
        resolved = asset_path(path)
        if (model_files%has(resolved)) then
            if (.not. model_files%rules_live(resolved)) then
                print '(3a)', 'Abhängigkeitskarte: Angabe für ', path, ' muss vor dem Laden gesetzt werden; alter Stand bleibt.'
                return
            end if
        end if
        map%image = ''
        if (len(image) > 0) map%image = asset_path(image)
        map%color_space = int(color_space); map%wrap = [int(wrap_u), int(wrap_v)]
        map%nearest = logical(nearest); map%mips = logical(mips)
        map%anisotropy = int(anisotropy)
        map%mip_filter = int(mip_filter)
        ok = logical(model_files%uv_programs%set_dependent(resolved, material, logical(inherit), map, error), c_bool)
        if (.not. ok) print '(2a)', error, ' Alter Stand bleibt.'
    end function api_set_model_dependent_map_mip

    function api_uv_program_map_texels() result(address)
        type(c_ptr) :: address
        address = c_loc(map_buffer)
    end function

    ! Karte des Orakels aus map_buffer (width · height Texel), Farbraum 0 Zahlen / 1 Farbe, Rand je Achse 1..3,
    ! nearest; width 0 nimmt sie zurück. false bei ungültigen Angaben (dann keine Karte).
    function api_uv_program_map(width, height, color_space, wrap_u, wrap_v, nearest) result(ok)
        integer(c_int), intent(in) :: width, height, color_space, wrap_u, wrap_v
        logical(c_bool), intent(in) :: nearest
        logical(c_bool) :: ok
        character(len=:), allocatable :: error
        ok = .true.
        oracle_map = uv_sample_map()
        if (width == 0) return
        ok = .false.
        if (width < 1 .or. height < 1 .or. width > MAX_UV_MAP_SIDE .or. height > MAX_UV_MAP_SIDE) then
            print '(a)', 'Abhängigkeitskarte des Orakels: je Achse 1..256 Texel.'
            return
        end if
        call make_uv_sample_map(reshape(real(map_buffer(:, :width * height), real64), [4, int(width), int(height)]), &
                                int(color_space), [int(wrap_u), int(wrap_v)], logical(nearest), oracle_map, error)
        ok = len(error) == 0
        if (.not. ok) print '(2a)', error, ' (Orakel ohne Karte)'
    end function api_uv_program_map

    ! Die Werte der 16 Uhren für das Bild, einmal je Bild gerundet (Double auf der CPU, Float32 zur GPU, ohne Kürzen).
    function material_clock_values() result(values)
        real(c_float) :: values(UV_CLOCKS)
        values = real(clocks%value, c_float)
    end function

    ! Der Vorrat als Vierer für den Speicher-Buffer des Fragment-Shaders; neu gepackt nur nach einer Änderung.
    subroutine shared_uv_programs(words, version)
        integer(c_int32_t), pointer, intent(out) :: words(:,:)
        integer, intent(out) :: version
        version = model_files%uv_programs%programs%version()
        if (version /= packed_version .or. .not. allocated(packed_words)) then
            call model_files%uv_programs%programs%gpu_words(packed_words)
            packed_version = version
        end if
        words => packed_words
    end subroutine

    ! Die Teile aller geladenen Modelle mit Programm als Aufträge ohne Exemplare (nur die Angaben, die die Pipeline
    ! bestimmen), je verschiedener Kombination einer: Der Renderer legt ihre spezialisierten Pipelines gleich nach dem
    ! Laden an, auch für Modelle außerhalb des Bildes. Neu zusammengesucht nur, wenn ein Modell mit Programm gebaut wurde.
    subroutine shared_uv_parts(parts, version)
        type(draw_batch), pointer, intent(out) :: parts(:)
        integer, intent(out) :: version
        type(model), pointer :: shown
        type(draw_batch) :: candidate
        type(draw_batch), allocatable :: grown(:)
        integer :: index, part, k
        logical :: known

        version = model_files%uv_programs%built
        if (version /= prepared_built) then
            prepared_built = version
            prepared_count = 0
            if (.not. allocated(prepared_parts)) allocate (prepared_parts(16))
            do index = 1, model_files%count()
                shown => model_files%loaded_model(index)
                if (.not. allocated(shown%parts)) cycle
                do part = 1, size(shown%parts)
                    associate (source => shown%parts(part))
                        if (all(source%uv_program(1:3) == 0) .and. source%uv_program(UV_PART_COLOR) == 0) cycle
                        candidate = draw_batch()
                        candidate%mesh = shown%mesh
                        candidate%uv_program = source%uv_program
                        candidate%transparent = source%transparent
                        candidate%additive = source%additive
                        candidate%destination_blend = source%destination_blend
                        candidate%skinned = source%skinned
                        candidate%surface = source%surface
                        candidate%specular_mapped = source%specular_mapped
                        candidate%specular_color_mapped = source%specular_color_mapped
                        candidate%emissive_mapped = source%emissive_mapped
                    end associate
                    known = .false.
                    do k = 1, prepared_count
                        known = same_pipeline(prepared_parts(k), candidate)
                        if (known) exit
                    end do
                    if (known) cycle
                    if (prepared_count == size(prepared_parts)) then
                        allocate (grown(2 * prepared_count))
                        grown(:prepared_count) = prepared_parts(:prepared_count)
                        call move_alloc(grown, prepared_parts)
                    end if
                    prepared_count = prepared_count + 1
                    prepared_parts(prepared_count) = candidate
                end do
            end do
        end if
        parts => null()
        if (allocated(prepared_parts)) parts => prepared_parts(:prepared_count)
    end subroutine

    ! Gleiche Pipeline: dieselben Programme und Uhren, dieselbe Mischart, Haut, Tangenten, Glanz- und Emissionskarten.
    ! Die Materialparameter reisen im Auftrag, nicht in der Pipeline.
    pure logical function same_pipeline(a, b) result(same)
        type(draw_batch), intent(in) :: a, b
        same = all(a%uv_program(:UV_PART_PIPELINE) == b%uv_program(:UV_PART_PIPELINE)) .and. (a%transparent .eqv. b%transparent) .and. &
               a%destination_blend == b%destination_blend .and. &
               (a%additive .eqv. b%additive) .and. (a%skinned .eqv. b%skinned) .and. &
               ((a%surface(4) == -2.0_c_float) .eqv. (b%surface(4) == -2.0_c_float)) .and. &
               (a%mesh%tangented .eqv. b%mesh%tangented) .and. &
               (a%mesh%weighted_skin_normals .eqv. b%mesh%weighted_skin_normals) .and. &
               (a%mesh%tangent_interpolated .eqv. b%mesh%tangent_interpolated) .and. &
               ((a%specular_mapped .or. a%specular_color_mapped) .eqv. (b%specular_mapped .or. b%specular_color_mapped)) &
               .and. (a%emissive_mapped .eqv. b%emissive_mapped)
    end function

    ! Aus engine_advance_animations mit der Zeit des Bildes, nur außerhalb der Pause (wie scroll_clock).
    subroutine advance_material_clocks(dt)
        real(c_float), intent(in) :: dt
        call clocks%advance(real(dt, real64))
    end subroutine

    ! Weltleeren setzt Wert und Rate aller Uhren auf null; F5 lässt sie stehen.
    subroutine reset_material_clocks()
        call clocks%reset()
        if (allocated(entity_routes)) deallocate (entity_routes)
        entity_clock_routes_used = .false.
        routed_entities = 0
    end subroutine

    ! --- Parameter eines Materialprogramms je Entity und Materialteil ----

    ! Teil ab 1 der geladenen Entity; index 0..3 (vierter Vierer), Werte endlich und im Bereich von Float32. Alles
    ! wird vor der ersten Änderung geprüft: Bei einem Fehler bleibt der bisherige Stand.
    function api_set_entity_material_params(entity, part, index, red, green, blue, alpha) result(ok)
        integer(c_int), intent(in) :: entity, part, index
        real(c_double), intent(in) :: red, green, blue, alpha
        logical(c_bool) :: ok
        real(c_float) :: values(4)
        integer :: slot, entry, k
        ok = .false.
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. scene_entities%is_alive(slot)) return
        if (.not. valid_part(slot, int(part))) return
        if (index < 0 .or. index >= UV_PARAMS) return
        values(1) = real(red, c_float)
        values(2) = real(green, c_float)
        values(3) = real(blue, c_float)
        values(4) = real(alpha, c_float)
        if (.not. all(ieee_is_finite(values))) return
        call param_entry_of(slot, int(part), entry)
        if (entry < 0) call new_param_entry(slot, int(part), entry)
        do k = 1, 4
            param_entries(entry)%words(4 * int(index) + k) = transfer(values(k), 0_c_int32_t)
        end do
        param_entries(entry)%mask = ibset(param_entries(entry)%mask, int(index))
        ok = .true.
    end function api_set_entity_material_params

    ! Nimmt die Parameter des Teils zurück (part 0: alle Teile dieser Entity); ohne Eintrag bleibt alles, wie es ist.
    ! Die zusätzlichen Materialvierer desselben Teils bleiben dabei stehen (clear_entity_material_extra).
    function api_clear_entity_material_params(entity, part) result(ok)
        integer(c_int), intent(in) :: entity, part
        logical(c_bool) :: ok
        integer :: slot, entry
        ok = .false.
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. scene_entities%is_alive(slot)) return
        if (part == 0) then
            call clear_entity_override_mask(slot, .true.)
        else
            if (.not. valid_part(slot, int(part))) return
            call param_entry_of(slot, int(part), entry)
            if (entry >= 0) then
                param_entries(entry)%mask = 0
                if (param_entries(entry)%extra_mask == 0) call drop_param_entry(slot, int(part))
            end if
        end if
        ok = .true.
    end function api_clear_entity_material_params

    ! Maske der ausdrücklich gesetzten Vierer (Bit k: Vierer k), 0 ohne Eintrag, -1 bei ungültigem Ziel.
    function api_entity_material_param_mask(entity, part) result(mask)
        integer(c_int), intent(in) :: entity, part
        integer(c_int) :: mask
        integer :: slot, entry
        mask = -1
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. valid_part(slot, int(part))) return
        mask = 0
        call param_entry_of(slot, int(part), entry)
        if (entry >= 0) mask = int(param_entries(entry)%mask, c_int)
    end function api_entity_material_param_mask

    ! Komponente component (0..3) des Vierers index der Entity-Parameter; PARAM_ABSENT, wenn er nicht gesetzt ist.
    function api_entity_material_param(entity, part, index, component) result(value)
        integer(c_int), intent(in) :: entity, part, index, component
        real(c_double) :: value
        integer :: slot, entry
        value = PARAM_ABSENT
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. valid_part(slot, int(part))) return
        if (index < 0 .or. index >= UV_PARAMS .or. component < 0 .or. component >= 4) return
        call param_entry_of(slot, int(part), entry)
        if (entry < 0) return
        if (.not. btest(param_entries(entry)%mask, int(index))) return
        value = real(transfer(param_entries(entry)%words(4 * int(index) + component + 1), 0.0_c_float), c_double)
    end function api_entity_material_param

    ! --- Zusätzliche Materialvierer je Entity und Materialteil (Projektorspalten) ----

    ! Teil ab 1 der geladenen Entity; index 0..2 (drei zusätzliche Vierer, dyn k), Werte endlich und im Bereich von
    ! Float32. Geprüft wird alles vor der ersten Änderung: Bei einem Fehler bleibt der bisherige Stand.
    function api_set_entity_material_extra(entity, part, index, red, green, blue, alpha) result(ok)
        integer(c_int), intent(in) :: entity, part, index
        real(c_double), intent(in) :: red, green, blue, alpha
        logical(c_bool) :: ok
        real(c_float) :: values(4)
        integer :: slot, entry, k
        ok = .false.
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. scene_entities%is_alive(slot)) return
        if (.not. valid_part(slot, int(part))) return
        if (index < 0 .or. index >= UV_DYNAMICS) return
        values(1) = real(red, c_float)
        values(2) = real(green, c_float)
        values(3) = real(blue, c_float)
        values(4) = real(alpha, c_float)
        if (.not. all(ieee_is_finite(values))) return
        call param_entry_of(slot, int(part), entry)
        if (entry < 0) call new_param_entry(slot, int(part), entry)
        do k = 1, 4
            param_entries(entry)%extra_words(4 * int(index) + k) = transfer(values(k), 0_c_int32_t)
        end do
        param_entries(entry)%extra_mask = ibset(param_entries(entry)%extra_mask, int(index))
        ok = .true.
    end function api_set_entity_material_extra

    ! Nimmt die zusätzlichen Materialvierer des Teils zurück (part 0: alle Teile); die vier Parameter der Regel
    ! bleiben dabei stehen.
    function api_clear_entity_material_extra(entity, part) result(ok)
        integer(c_int), intent(in) :: entity, part
        logical(c_bool) :: ok
        integer :: slot, entry
        ok = .false.
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. scene_entities%is_alive(slot)) return
        if (part == 0) then
            call clear_entity_override_mask(slot, .false.)
        else
            if (.not. valid_part(slot, int(part))) return
            call param_entry_of(slot, int(part), entry)
            if (entry >= 0) then
                param_entries(entry)%extra_mask = 0
                if (param_entries(entry)%mask == 0) call drop_param_entry(slot, int(part))
            end if
        end if
        ok = .true.
    end function api_clear_entity_material_extra

    ! Maske der ausdrücklich gesetzten zusätzlichen Vierer (Bit k: dyn k), 0 ohne Eintrag, -1 bei ungültigem Ziel.
    function api_entity_material_extra_mask(entity, part) result(mask)
        integer(c_int), intent(in) :: entity, part
        integer(c_int) :: mask
        integer :: slot, entry
        mask = -1
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. valid_part(slot, int(part))) return
        mask = 0
        call param_entry_of(slot, int(part), entry)
        if (entry >= 0) mask = int(param_entries(entry)%extra_mask, c_int)
    end function api_entity_material_extra_mask

    ! Komponente component (0..3) des zusätzlichen Vierers index; PARAM_ABSENT, wenn er nicht gesetzt ist.
    function api_entity_material_extra(entity, part, index, component) result(value)
        integer(c_int), intent(in) :: entity, part, index, component
        real(c_double) :: value
        integer :: slot, entry
        value = PARAM_ABSENT
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (.not. valid_part(slot, int(part))) return
        if (index < 0 .or. index >= UV_DYNAMICS .or. component < 0 .or. component >= 4) return
        call param_entry_of(slot, int(part), entry)
        if (entry < 0) return
        if (.not. btest(param_entries(entry)%extra_mask, int(index))) return
        value = real(transfer(param_entries(entry)%extra_words(4 * int(index) + component + 1), 0.0_c_float), c_double)
    end function api_entity_material_extra

    ! Ob es die Entity gibt und das Modell einen Teil part hat (Teilnummern wie überall ab 1).
    logical function valid_part(slot, part) result(valid)
        integer, intent(in) :: slot, part
        integer :: model_index
        type(model), pointer :: shown
        valid = .false.
        if (part < 1) return
        model_index = scene_entities%model_of(slot + 1)
        if (model_index < 1 .or. model_index > min(model_files%count(), MAX_MODELS)) return
        shown => model_files%loaded_model(model_index)
        if (.not. allocated(shown%parts)) return
        valid = part <= size(shown%parts)
    end function valid_part

    ! Eintrag der Entity slot für Teil part (-1: keiner). Nur die Kette des Platzes, nie ein Scan über alle Entities.
    subroutine param_entry_of(slot, part, entry)
        integer, intent(in) :: slot, part
        integer, intent(out) :: entry
        entry = -1
        if (.not. allocated(param_first)) return
        if (slot < 0 .or. slot >= size(param_first)) return
        entry = param_first(slot)
        do while (entry >= 0)
            if (param_entries(entry)%owner /= scene_entities%handle_of(slot)) then
                entry = -1
                return
            end if
            if (param_entries(entry)%part == part) return
            entry = param_entries(entry)%next
        end do
    end subroutine param_entry_of

    ! Legt den Eintrag an (nur nach vollständiger Prüfung aufgerufen) und hängt ihn vorn an die Kette des Platzes.
    subroutine new_param_entry(slot, part, entry)
        integer, intent(in) :: slot, part
        integer, intent(out) :: entry
        type(entity_param_entry), allocatable :: grown(:)
        if (.not. allocated(param_first)) then
            allocate (param_first(0:ENTITY_CAPACITY - 1))
            param_first = -1
        end if
        if (param_free >= 0) then
            entry = param_free
            param_free = param_entries(entry)%next
        else
            if (.not. allocated(param_entries)) then
                allocate (param_entries(32))
            else if (param_entry_count == size(param_entries)) then
                allocate (grown(2 * param_entry_count))
                grown(:param_entry_count) = param_entries
                call move_alloc(grown, param_entries)
            end if
            param_entry_count = param_entry_count + 1
            entry = param_entry_count
        end if
        param_entries(entry) = entity_param_entry()
        param_entries(entry)%part = part
        param_entries(entry)%owner = scene_entities%handle_of(slot)
        param_entries(entry)%next = param_first(slot)
        param_first(slot) = entry
        param_live = param_live + 1
    end subroutine new_param_entry

    ! Leert für alle Teile dieser Entity die Parameter (parameters) oder die zusätzlichen Materialvierer; ein Eintrag
    ! ohne beide Masken geht an die Freiliste. Die andere Art bleibt in ihrem Eintrag stehen (getrennte Rücknahme).
    subroutine clear_entity_override_mask(slot, parameters)
        integer, intent(in) :: slot
        logical, intent(in) :: parameters
        integer :: entry, previous, following
        if (.not. allocated(param_first)) return
        if (slot < 0 .or. slot >= size(param_first)) return
        previous = -1
        entry = param_first(slot)
        do while (entry >= 0)
            if (param_entries(entry)%owner /= scene_entities%handle_of(slot)) return
            following = param_entries(entry)%next
            if (parameters) then
                param_entries(entry)%mask = 0
            else
                param_entries(entry)%extra_mask = 0
            end if
            if (param_entries(entry)%mask == 0 .and. param_entries(entry)%extra_mask == 0) then
                if (previous < 0) then
                    param_first(slot) = following
                else
                    param_entries(previous)%next = following
                end if
                param_entries(entry) = entity_param_entry()
                param_entries(entry)%next = param_free
                param_free = entry
                param_live = param_live - 1
            else
                previous = entry
            end if
            entry = following
        end do
    end subroutine clear_entity_override_mask

    ! Entfernt den Eintrag der Entity slot für Teil part, falls es ihn gibt; der Platz geht an die Freiliste.
    subroutine drop_param_entry(slot, part)
        integer, intent(in) :: slot, part
        integer :: entry, previous
        if (.not. allocated(param_first)) return
        if (slot < 0 .or. slot >= size(param_first)) return
        previous = -1
        entry = param_first(slot)
        do while (entry >= 0)
            if (param_entries(entry)%owner /= scene_entities%handle_of(slot)) return
            if (param_entries(entry)%part == part) then
                if (previous < 0) then
                    param_first(slot) = param_entries(entry)%next
                else
                    param_entries(previous)%next = param_entries(entry)%next
                end if
                param_entries(entry) = entity_param_entry()
                param_entries(entry)%next = param_free
                param_free = entry
                param_live = param_live - 1
                return
            end if
            previous = entry
            entry = param_entries(entry)%next
        end do
    end subroutine drop_param_entry

    ! Anlegen, Entfernen, Modellwechsel und Weltleeren vergessen die Parameter (Teilnummern gehören zum Modell).
    subroutine forget_entity_material_params(slot)
        integer, intent(in) :: slot
        integer :: entry, following
        if (.not. allocated(param_first)) return
        if (slot < 0 .or. slot >= size(param_first)) return
        entry = param_first(slot)
        do while (entry >= 0)
            following = param_entries(entry)%next
            param_entries(entry) = entity_param_entry()
            param_entries(entry)%next = param_free
            param_free = entry
            param_live = param_live - 1
            entry = following
        end do
        param_first(slot) = -1
    end subroutine forget_entity_material_params

    subroutine reset_entity_material_params()
        if (allocated(param_entries)) deallocate (param_entries)
        if (allocated(param_first)) deallocate (param_first)
        param_entry_count = 0
        param_live = 0
        param_free = -1
    end subroutine reset_entity_material_params

    ! Ohne gesetzte Angabe (Parameter der Regel oder zusätzliche Materialvierer) bleibt der Zeichenweg der bisherige
    ! (keine Suche, keine zusätzlichen Aufträge).
    logical function material_params_active() result(active)
        active = param_live > 0
    end function material_params_active

    ! Ob eine der Entities in order(first+1 … first+count) Parameter dieses Modells setzt (für das Ordnen von
    ! Durchsichtigem: mehrere Aufträge je Teil brauchen den gemeinsamen Tiefensortierweg).
    logical function any_entity_material_params(order, first, count) result(any)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first, count
        integer :: i
        any = .false.
        if (param_live == 0) return
        do i = first + 1, first + count
            if (entity_param_set(int(order(i)))) then
                any = .true.
                return
            end if
        end do
    end function any_entity_material_params

    ! Ob der Platz slot eine Kette mit Einträgen hat (ohne die Teile zu durchsuchen).
    logical function entity_param_set(slot) result(set)
        integer, intent(in) :: slot
        set = .false.
        if (.not. allocated(param_first)) return
        if (slot < 0 .or. slot >= size(param_first)) return
        set = param_first(slot) >= 0
    end function entity_param_set

    ! Teilt einen bestehenden Lauf wie material_clock_run: Ein Exemplar mit eigener Parametergabe steht allein, sonst
    ! endet der Lauf vor dem ersten solchen. Die Parameter selbst holt danach entity_param_words je Teil.
    subroutine material_param_run(order, first, count)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first
        integer, intent(inout) :: count
        integer :: i
        if (param_live == 0 .or. count <= 1) return
        if (entity_param_set(int(order(first + 1)))) then
            count = 1
            return
        end if
        do i = 2, count
            if (entity_param_set(int(order(first + i)))) then
                count = i - 1
                return
            end if
        end do
    end subroutine material_param_run

    ! Die Wörter 13..28 (Float32-Bits) des Teils part: words kommt mit denen der Materialregel herein, gesetzte Vierer
    ! dieser Entity ersetzen ihre Vierer. used sagt, ob etwas ersetzt wurde.
    logical function entity_param_words(slot, part, words) result(used)
        integer, intent(in) :: slot, part
        integer(c_int32_t), intent(inout) :: words(:)
        integer :: entry, k
        used = .false.
        if (param_live == 0) return
        if (size(words) < 16) return
        call param_entry_of(slot, part, entry)
        if (entry < 0) return
        do k = 1, 16
            if (.not. btest(param_entries(entry)%mask, (k - 1) / 4)) cycle
            words(k) = param_entries(entry)%words(k)
            used = .true.
        end do
    end function entity_param_words

    ! Die Wörter 29..40 (Float32-Bits, dyn 0..2) des Teils part: gesetzte zusätzliche Vierer dieser Entity
    ! ersetzen ihre Vierer (Vorgabe null); used sagt, ob etwas ersetzt wurde.
    logical function entity_extra_words(slot, part, words) result(used)
        integer, intent(in) :: slot, part
        integer(c_int32_t), intent(inout) :: words(:)
        integer :: entry, k
        used = .false.
        if (param_live == 0) return
        if (size(words) < 12) return
        call param_entry_of(slot, part, entry)
        if (entry < 0) return
        do k = 1, 12
            if (.not. btest(param_entries(entry)%extra_mask, (k - 1) / 4)) cycle
            words(k) = param_entries(entry)%extra_words(k)
            used = .true.
        end do
    end function entity_extra_words

    ! --- Würfel-Programmkarten (Plätze 3 und 4) je Entity und Materialteil ----

    ! Setzt oder ersetzt den Würfel eines Platzes (3 oder 4, nicht :cube-artig) dieser Entity und dieses Materialteils.
    ! color_space: 0 Zahlen, 1 Farbe, -1 wie die Angabe des Platzes am Modell (sonst die des anderen Platzes, sonst
    ! Farbe). Geprüft wird alles vor der ersten Änderung: Bei einem Fehler bleibt der bisherige Stand. Rückgabe 0
    ! abgewiesen, 1 dieselbe Karte war schon gebunden, 2 sie wird beim nächsten Bild gebunden (bis dahin gilt die
    ! bisherige Bindung). Der Samplerzustand kommt aus der Angabe des Modells, nicht je Entity.
    function api_set_entity_program_map(entity, part, slot, path, color_space) result(status)
        integer(c_int), intent(in) :: entity, part, slot, color_space
        character(len=*), intent(in) :: path
        integer(c_int) :: status
        type(entity_map_entry) :: candidate
        type(model), pointer :: shape
        type(c_ptr) :: texture
        integer :: entity_slot, model_index, which, entry
        logical :: ok, ready, prior_used, prior_bound, prior_stale, prior_numeric
        character(len=:), allocatable :: prior_path, why

        status = 0
        entity_slot = scene_entities%resolve(int(entity))
        if (entity_slot < 0) return
        if (.not. scene_entities%is_alive(entity_slot)) return
        if (slot < 3 .or. slot > 4) then
            print '(a)', 'Würfel-Programmkarte je Entity: Platz 3 (:cube) oder 4 (:cube2); alter Stand bleibt.'
            return
        end if
        if (len(path) == 0) then
            print '(a)', 'Würfel-Programmkarte je Entity: ein Bildpfad; zum Zurücknehmen clear-entity-program-map.'
            return
        end if
        if (color_space < -1 .or. color_space > 1) return
        if (.not. map_part(entity_slot, int(part), model_index)) then
            print '(a)', 'Würfel-Programmkarte je Entity: unbekannte Entity oder Teil; alter Stand bleibt.'
            return
        end if
        which = int(slot) - 2
        shape => model_files%loaded_model(model_index)
        associate (source => shape%parts(int(part)))
            call map_entry_of(entity_slot, int(part), entry)
            candidate = entity_map_entry()
            ! Fortran wertet .and. nicht verkürzt aus: prior_path muss auch ohne Eintrag belegt sein.
            prior_used = .false.; prior_bound = .false.; prior_stale = .true.; prior_numeric = .false.
            prior_path = ''
            if (entry >= 0) then
                candidate = map_entries(entry)
                prior_used = map_entries(entry)%map(which)%used
                prior_bound = map_entries(entry)%bound
                prior_stale = map_entries(entry)%stale
                if (prior_used) then
                    prior_path = map_entries(entry)%map(which)%resolved%text
                    prior_numeric = map_entries(entry)%map(which)%numeric
                end if
            end if
            candidate%part = int(part)
            candidate%owner = scene_entities%handle_of(entity_slot)
            candidate%map(which)%used = .true.
            candidate%map(which)%numeric = map_color_space(source, which, int(color_space)) == UV_COLOR_NUMERIC
            candidate%map(which)%given%text = path
            candidate%map(which)%resolved%text = asset_path(path)
            call build_entity_map(candidate, source, texture, ok, why)
            if (.not. ok) then
                print '(3a)', 'Würfel-Programmkarte je Entity: ', why, '; alter Stand bleibt.'
                return
            end if
            ! Jeder Vergleich in Klammern: Fortran bindet .eqv. schwächer als .and., sonst hinge das Ergebnis an
            ! prior_numeric allein.
            ready = prior_used .and. prior_bound .and. (.not. prior_stale) .and. &
                    (prior_path == candidate%map(which)%resolved%text) .and. &
                    (prior_numeric .eqv. candidate%map(which)%numeric)
            candidate%texture = texture
            candidate%stale = .false.
            candidate%bound = ready
            if (entry < 0) call new_map_entry(entity_slot, int(part), entry)
            map_entries(entry) = candidate
            status = merge(ENTITY_MAP_READY, ENTITY_MAP_PENDING, ready)
        end associate
    end function api_set_entity_program_map

    ! Nimmt die Karten eines Teils zurück (part 0: alle Teile dieser Entity) und wahlweise nur einen Platz (slot 0:
    ! beide, sonst 3 oder 4). Danach gilt wieder, was das Modell sagt. Liefert true bei gültigem Ziel, auch wenn
    ! nichts gesetzt war.
    function api_clear_entity_program_map(entity, part, slot) result(ok)
        integer(c_int), intent(in) :: entity, part, slot
        logical(c_bool) :: ok
        integer :: entity_slot, entry, following, which, model_index

        ok = .false.
        entity_slot = scene_entities%resolve(int(entity))
        if (entity_slot < 0) return
        if (.not. scene_entities%is_alive(entity_slot)) return
        if (part < 0 .or. slot < 0 .or. slot > 4 .or. slot == 1 .or. slot == 2) return
        which = 0
        if (slot > 0) which = int(slot) - 2
        if (part > 0) then
            if (.not. map_part(entity_slot, int(part), model_index)) return
            call map_entry_of(entity_slot, int(part), entry)
            if (entry >= 0) then
                call clear_map_slots(entity_slot, entry, which)
            end if
            ok = .true.
            return
        end if
        if (.not. allocated(map_first)) then
            ok = .true.
            return
        end if
        entry = map_first(entity_slot)
        do while (entry >= 0)
            ! Der nächste Eintrag bleibt gültig, auch wenn clear_map_slots diesen entfernt (nur sein Platz geht an
            ! die Freiliste).
            following = map_entries(entry)%next
            if (map_entries(entry)%owner /= scene_entities%handle_of(entity_slot)) exit
            call clear_map_slots(entity_slot, entry, which)
            entry = following
        end do
        ok = .true.
    end function api_clear_entity_program_map

    ! Der Pfad, den das Skript für diesen Platz gesetzt hat (wie es ihn schrieb), sonst leer. Gilt bis zum nächsten
    ! Aufruf, der Text liefert.
    function api_entity_program_map(entity, part, slot) result(text)
        integer(c_int), intent(in) :: entity, part, slot
        type(c_ptr) :: text
        integer :: entity_slot, entry, which

        text = shared_text('')
        entity_slot = scene_entities%resolve(int(entity))
        if (entity_slot < 0) return
        if (slot < 3 .or. slot > 4) return
        if (.not. map_part(entity_slot, int(part), which)) return
        call map_entry_of(entity_slot, int(part), entry)
        if (entry < 0) return
        which = int(slot) - 2
        if (.not. map_entries(entry)%map(which)%used) return
        if (.not. allocated(map_entries(entry)%map(which)%given%text)) return
        text = shared_text(map_entries(entry)%map(which)%given%text)
    end function api_entity_program_map

    ! Ob es die Entity gibt und ihr Modell den Teil part hat; model_index nennt das geladene Modell.
    logical function map_part(entity_slot, part, model_index) result(valid)
        integer, intent(in) :: entity_slot, part
        integer, intent(out) :: model_index
        type(model), pointer :: shape

        valid = .false.
        model_index = 0
        if (entity_slot < 0) return
        if (part < 1) return
        model_index = scene_entities%model_of(entity_slot + 1)
        if (model_index < 1 .or. model_index > min(model_files%count(), MAX_MODELS)) then
            model_index = 0
            return
        end if
        shape => model_files%loaded_model(model_index)
        if (.not. allocated(shape%parts)) then
            model_index = 0
            return
        end if
        valid = part <= size(shape%parts)
    end function map_part

    ! Farbraum einer gesetzten Karte: ausdrücklich, sonst wie der Platz am Modell, sonst wie der andere Platz, sonst
    ! Farbe. Der Samplerzustand (Filter, Mips, Mipfilter, Anisotropie) kommt ohnehin aus der Angabe des Modells.
    integer function map_color_space(source, which, wanted) result(space)
        type(model_part), intent(in) :: source
        integer, intent(in) :: which, wanted
        space = int(wanted)
        if (space >= 0) return
        if (allocated(source%cube_map(which)%image)) then
            space = merge(UV_COLOR_NUMERIC, UV_COLOR_SRGB, source%cube_map(which)%numeric)
        else if (allocated(source%cube_map(3 - which)%image)) then
            space = merge(UV_COLOR_NUMERIC, UV_COLOR_SRGB, source%cube_map(3 - which)%numeric)
        else
            space = UV_COLOR_SRGB
        end if
    end function map_color_space

    ! Die wirksamen Würfelpfade beider Plätze: die Karte dieser Entity, sonst die des Modells. text ist leer, wenn
    ! der Platz keine hat.
    subroutine map_texture_paths(entry, source, path_a, path_b, numeric_a, numeric_b)
        type(entity_map_entry), intent(in) :: entry
        type(model_part), intent(in) :: source
        character(len=:), allocatable, intent(out) :: path_a, path_b
        logical, intent(out) :: numeric_a, numeric_b

        if (entry%map(1)%used) then
            path_a = entry%map(1)%resolved%text
            numeric_a = entry%map(1)%numeric
        else if (allocated(source%cube_map(1)%image)) then
            path_a = source%cube_map(1)%image
            numeric_a = source%cube_map(1)%numeric
        else
            path_a = ''
            numeric_a = .false.
        end if
        if (entry%map(2)%used) then
            path_b = entry%map(2)%resolved%text
            numeric_b = entry%map(2)%numeric
        else if (allocated(source%cube_map(2)%image)) then
            path_b = source%cube_map(2)%image
            numeric_b = source%cube_map(2)%numeric
        else
            path_b = ''
            numeric_b = .false.
        end if
    end subroutine map_texture_paths

    ! Baut das gemeinsame Cube-Array beider Plätze für einen Eintrag. ok ist false, wenn eine Datei fehlt, keine
    ! Würfelform hat oder die beiden Plätze nicht zusammenpassen (dann zeigt der Vorrat sein Ersatzbild, das hier
    ! nicht als Bindung gilt). Die vom Modell eingegangenen Pfade merkt der Eintrag für ein Neuladen.
    subroutine build_entity_map(entry, source, texture, ok, why)
        type(entity_map_entry), intent(inout) :: entry
        type(model_part), intent(in) :: source
        type(c_ptr), intent(out) :: texture
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: why
        character(len=:), allocatable :: path_a, path_b
        logical :: numeric_a, numeric_b, fits

        ok = .false.
        why = ''
        texture = c_null_ptr
        call map_texture_paths(entry, source, path_a, path_b, numeric_a, numeric_b)
        entry%partner(1)%text = ''
        entry%partner(2)%text = ''
        entry%partner_numeric = .false.
        if (allocated(source%cube_map(1)%image)) then
            entry%partner(1)%text = source%cube_map(1)%image
            entry%partner_numeric(1) = source%cube_map(1)%numeric
        end if
        if (allocated(source%cube_map(2)%image)) then
            entry%partner(2)%text = source%cube_map(2)%image
            entry%partner_numeric(2) = source%cube_map(2)%numeric
        end if
        if (len(path_b) > 0) then
            ! Beide Plätze teilen ein Cube-Array; ohne Platz 3 füllt derselbe Würfel auch die Schichten, die kein
            ! Programm liest.
            if (len(path_a) > 0) then
                texture = texture_files%get_cube_pair(path_a, path_b, linear_a=numeric_a, linear_b=numeric_b, usable=fits)
            else
                texture = texture_files%get_cube_pair('', path_b, linear_b=numeric_b, usable=fits)
            end if
        else if (len(path_a) > 0) then
            texture = texture_files%get_cube(path_a, linear=numeric_a, usable=fits)
        else
            why = 'kein Würfel an diesem Platz'
            return
        end if
        if (.not. fits) then
            why = 'Karte nicht ladbar (Datei fehlt, falsche Form oder die beiden Plätze passen nicht zusammen)'
            return
        end if
        ok = .true.
    end subroutine build_entity_map

    ! Ob die Modellpfade, mit denen der Eintrag gebaut wurde, noch die des Modells sind (etwa nach F6). Dann baut
    ! der nächste Bildaufbau ihn neu.
    logical function map_partner_changed(entry, source) result(changed)
        type(entity_map_entry), intent(in) :: entry
        type(model_part), intent(in) :: source
        character(len=:), allocatable :: path_a, path_b

        path_a = ''
        path_b = ''
        if (allocated(source%cube_map(1)%image)) path_a = source%cube_map(1)%image
        if (allocated(source%cube_map(2)%image)) path_b = source%cube_map(2)%image
        changed = path_a /= entry%partner(1)%text .or. path_b /= entry%partner(2)%text
        if (allocated(source%cube_map(1)%image)) changed = changed .or. (source%cube_map(1)%numeric .neqv. entry%partner_numeric(1))
        if (allocated(source%cube_map(2)%image)) changed = changed .or. (source%cube_map(2)%numeric .neqv. entry%partner_numeric(2))
    end function map_partner_changed

    ! Nimmt den Würfel dieser Entity und dieses Teils im Auftrag: texture wird das gemeinsame Cube-Array. Ohne
    ! Eintrag geschieht nichts; ein nicht mehr passender Eintrag wird verworfen (die Bindung des Modells bleibt
    ! dann, nie ein Ersatzwürfel als Erfolg).
    subroutine entity_program_map_texture(entity_slot, part, source, texture)
        integer, intent(in) :: entity_slot, part
        type(model_part), intent(in) :: source
        type(c_ptr), intent(inout) :: texture
        integer :: entry
        logical :: ok
        type(c_ptr) :: built
        character(len=:), allocatable :: why

        if (map_live == 0) return
        call map_entry_of(entity_slot, part, entry)
        if (entry < 0) return
        if (map_entries(entry)%stale .or. map_partner_changed(map_entries(entry), source)) then
            call build_entity_map(map_entries(entry), source, built, ok, why)
            if (.not. ok) then
                print '(3a)', 'Würfel-Programmkarte je Entity: ', why, '; die Bindung des Modells bleibt.'
                call drop_map_entry(entity_slot, part)
                return
            end if
            map_entries(entry)%texture = built
            map_entries(entry)%stale = .false.
        end if
        ! Ohne Gerät (--headless) liefert der Vorrat für jede brauchbare Karte c_null_ptr; der Eintrag bleibt dann
        ! (sonst vergäße ein Lauf ohne Grafik die Karte nach dem ersten Bild, samt Spielstand), nur der Zeiger nicht.
        if (c_associated(map_entries(entry)%texture)) texture = map_entries(entry)%texture
        map_entries(entry)%bound = .true.
    end subroutine entity_program_map_texture

    ! Nimmt die Plätze which (1, 2 oder 0 für beide) des Eintrags zurück; ohne verbleibenden Platz geht der Eintrag
    ! an die Freiliste, sonst baut der nächste Bildaufbau die Bindung neu.
    subroutine clear_map_slots(entity_slot, entry, which)
        integer, intent(in) :: entity_slot, entry, which
        integer :: k
        logical :: remaining

        do k = 1, 2
            if (which /= 0 .and. which /= k) cycle
            map_entries(entry)%map(k)%used = .false.
            if (allocated(map_entries(entry)%map(k)%given%text)) deallocate (map_entries(entry)%map(k)%given%text)
            if (allocated(map_entries(entry)%map(k)%resolved%text)) deallocate (map_entries(entry)%map(k)%resolved%text)
        end do
        remaining = map_entries(entry)%map(1)%used .or. map_entries(entry)%map(2)%used
        if (remaining) then
            map_entries(entry)%stale = .true.
            map_entries(entry)%bound = .false.
        else
            call drop_map_entry(entity_slot, map_entries(entry)%part)
        end if
    end subroutine clear_map_slots

    subroutine map_entry_of(slot, part, entry)
        integer, intent(in) :: slot, part
        integer, intent(out) :: entry
        entry = -1
        if (.not. allocated(map_first)) return
        if (slot < 0 .or. slot >= size(map_first)) return
        entry = map_first(slot)
        do while (entry >= 0)
            if (map_entries(entry)%owner /= scene_entities%handle_of(slot)) then
                entry = -1
                return
            end if
            if (map_entries(entry)%part == part) return
            entry = map_entries(entry)%next
        end do
    end subroutine map_entry_of

    subroutine new_map_entry(slot, part, entry)
        integer, intent(in) :: slot, part
        integer, intent(out) :: entry
        type(entity_map_entry), allocatable :: grown(:)
        if (.not. allocated(map_first)) then
            allocate (map_first(0:ENTITY_CAPACITY - 1))
            map_first = -1
        end if
        if (map_free >= 0) then
            entry = map_free
            map_free = map_entries(entry)%next
        else
            if (.not. allocated(map_entries)) then
                allocate (map_entries(32))
            else if (map_entry_count == size(map_entries)) then
                allocate (grown(2 * map_entry_count))
                grown(:map_entry_count) = map_entries
                call move_alloc(grown, map_entries)
            end if
            map_entry_count = map_entry_count + 1
            entry = map_entry_count
        end if
        map_entries(entry) = entity_map_entry()
        map_entries(entry)%part = part
        map_entries(entry)%owner = scene_entities%handle_of(slot)
        map_entries(entry)%next = map_first(slot)
        map_first(slot) = entry
        map_live = map_live + 1
    end subroutine new_map_entry

    ! Entfernt den Eintrag der Entity slot für Teil part, falls es ihn gibt; der Platz geht an die Freiliste.
    subroutine drop_map_entry(slot, part)
        integer, intent(in) :: slot, part
        integer :: entry, previous
        if (.not. allocated(map_first)) return
        if (slot < 0 .or. slot >= size(map_first)) return
        previous = -1
        entry = map_first(slot)
        do while (entry >= 0)
            if (map_entries(entry)%owner /= scene_entities%handle_of(slot)) return
            if (map_entries(entry)%part == part) then
                if (previous < 0) then
                    map_first(slot) = map_entries(entry)%next
                else
                    map_entries(previous)%next = map_entries(entry)%next
                end if
                map_entries(entry) = entity_map_entry()
                map_entries(entry)%next = map_free
                map_free = entry
                map_live = map_live - 1
                return
            end if
            previous = entry
            entry = map_entries(entry)%next
        end do
    end subroutine drop_map_entry

    ! Anlegen, Entfernen, Modellwechsel und Weltleeren vergessen die Karten (Teilnummern und Pfade gehören zum Modell).
    subroutine forget_entity_program_maps(slot)
        integer, intent(in) :: slot
        integer :: entry, following
        if (.not. allocated(map_first)) return
        if (slot < 0 .or. slot >= size(map_first)) return
        entry = map_first(slot)
        do while (entry >= 0)
            following = map_entries(entry)%next
            map_entries(entry) = entity_map_entry()
            map_entries(entry)%next = map_free
            map_free = entry
            map_live = map_live - 1
            entry = following
        end do
        map_first(slot) = -1
    end subroutine forget_entity_program_maps

    subroutine reset_entity_program_maps()
        if (allocated(map_entries)) deallocate (map_entries)
        if (allocated(map_first)) deallocate (map_first)
        map_entry_count = 0
        map_live = 0
        map_free = -1
    end subroutine reset_entity_program_maps

    ! Ohne gesetzte Karte bleibt der Zeichenweg der bisherige (keine Suche, keine zusätzlichen Aufträge).
    logical function entity_program_maps_active() result(active)
        active = map_live > 0
    end function entity_program_maps_active

    ! Ob der Platz eine Kette mit Einträgen hat (ohne die Teile zu durchsuchen).
    logical function entity_map_set(slot) result(set)
        integer, intent(in) :: slot
        set = .false.
        if (.not. allocated(map_first)) return
        if (slot < 0 .or. slot >= size(map_first)) return
        if (map_first(slot) < 0) return
        set = map_entries(map_first(slot))%owner == scene_entities%handle_of(slot)
    end function entity_map_set

    ! Teilt einen bestehenden Lauf wie material_param_run: Ein Exemplar mit eigener Karte steht allein, sonst endet
    ! der Lauf vor dem ersten solchen.
    subroutine entity_program_map_run(order, first, count)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first
        integer, intent(inout) :: count
        integer :: i
        if (map_live == 0 .or. count <= 1) return
        if (entity_map_set(int(order(first + 1)))) then
            count = 1
            return
        end if
        do i = 2, count
            if (entity_map_set(int(order(first + i)))) then
                count = i - 1
                return
            end if
        end do
    end subroutine entity_program_map_run

    ! Ob eine der Entities in order(first+1 … first+count) eine eigene Würfelkarte setzt (first: Versatz des Modells in
    ! order, model_first; für das Ordnen von Durchsichtigem: mehrere Aufträge je Teil brauchen den gemeinsamen Tiefensortierweg).
    logical function any_entity_program_maps(order, first, count) result(any)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first, count
        integer :: i
        any = .false.
        if (map_live == 0) return
        do i = first + 1, first + count
            if (entity_map_set(int(order(i)))) then
                any = .true.
                return
            end if
        end do
    end function any_entity_program_maps
end module api_uv_programs
