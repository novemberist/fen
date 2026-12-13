! Netz aus dem Skript: Skripte lesen und schreiben Lage, Normale, UV (und Tangenten) eines Modells in festen
! float-Feldern der Engine und melden mit mesh_update, was sich geändert hat; hochgeladen wird einmal je Bild am
! Anfang von collect_viewports (flush_mesh_edits), samt Hülle und Kollisionspunkten. Netze entstehen aus dem Skript
! (mesh_create, Modellpfad wie gewählt, die Schicht nimmt engine/mesh/<name>) oder werden aus einem geladenen Modell
! bearbeitbar (mesh_edit: CPU-Kopie über denselben Ladeweg). Rückseitenkopien doppelseitiger Teile sieht das Skript
! nicht; die Engine schreibt sie mit umgekehrter Normale. Ohne Eintrag kehrt flush_mesh_edits sofort zurück: Jedes
! Bild bleibt, wie es war.
module api_meshes
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_int32_t, c_loc, &
        c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: meshes, only: mesh_data, weld_points, welded_normals, indices_valid, mesh_hull, create_vertex_transfer, &
        upload_vertices
    use :: model_source, only: source_model, ALPHA_OPAQUE
    use :: models, only: offer_model
    use :: animated_bounds, only: animated_bound
    use :: project, only: asset_path
    use :: api_models, only: model_number, renew_model_details
    use :: engine_world, only: shared_text, model_files, texture_files, gpu_device, model_bounds, model_centers, &
        model_low, model_high, MAX_MODELS
    use :: sdl3_gpu, only: sdl_release_gpu_transfer_buffer
    implicit none
    private
    public :: api_mesh_create, api_mesh_edit, api_mesh_array, api_mesh_info, api_mesh_part, api_mesh_set_triangles
    public :: api_mesh_update, api_mesh_error, api_mesh_release, flush_mesh_edits, meshes_clear, mesh_edit_bytes

    ! So viele Netze sind zugleich bearbeitbar (Verzeichnis wie in api_brush.f90, nicht in engine_world).
    integer, parameter, public :: MAX_MESH_EDITS = 64
    ! Größtes Netz aus dem Skript (Eckpunkte) und größte Indexzahl eines Teils.
    integer, parameter, public :: MAX_MESH_VERTICES = 4194304
    integer, parameter, public :: MAX_MESH_INDICES = 50331648
    ! Bits von mesh_update.
    integer, parameter, public :: MESH_POSITIONS = 1, MESH_NORMALS = 2, MESH_UVS = 4, MESH_TANGENTS = 8, &
        MESH_RECOMPUTE_NORMALS = 16
    ! Gehäutete Modelle: so viele Bilder ohne neue Lagen, dann wird die Hülle einmal genau nachgerechnet.
    integer, parameter :: QUIET_FRAMES = 60

    type :: mesh_edit
        character(len=:), allocatable :: path        ! Name im Modellcache (asset_path)
        character(len=:), allocatable :: materials   ! nur Netze aus dem Skript: die Liste von mesh_create
        logical :: active = .false., created = .false., stale = .false., skinned = .false.
        integer :: model = 0, count = 0, render_count = 0, serial = 0, model_serial = 0, dirty = 0
        ! Felder für das Skript: feste Adressen bis zur nächsten Fassung.
        real(c_float), pointer, contiguous :: positions(:, :) => null(), normals(:, :) => null(), uvs(:, :) => null()
        real(c_float), pointer, contiguous :: tangents(:, :) => null()
        ! Je Eckpunkt des Netzes der Eckpunkt der Felder (ab 1), negativ für eine Rückseitenkopie.
        integer, allocatable :: origin(:)
        ! Je Eckpunkt der Felder: sein Eckpunkt im Netz und der seiner Rückseitenkopie (0: keine).
        integer, allocatable :: front_of(:), back_of(:)
        ! Schweißliste (weld_points) und Arbeitsfeld der Normalen.
        integer, allocatable :: weld(:)
        real(c_float), allocatable :: sum(:, :)
        ! Vorderseiten im Raum der Felder (ab 0), Teile hintereinander; je Teil Anfang, Zahl, Seiten.
        integer(c_int32_t), allocatable :: triangles(:)
        integer, allocatable :: part_first(:), part_count(:), part_sides(:)
        ! Je Teil die benutzten Eckpunkte der Felder (aufsteigend, jeder einmal), für die Teilmitten: Anfang je Teil in
        ! part_vertices (part_vertex_first(part + 1) ist das Ende).
        integer, allocatable :: part_vertices(:), part_vertex_first(:)
        ! Starre Modelle: Kollisionspunkte im Raum des Netzes (Arbeitsfeld).
        real(c_float), allocatable :: points(:, :)
        ! Gehäutete Modelle: das gelesene Modell für die genaue Hülle (Indizes und Teile wie im Netz), die Hülle beim
        ! letzten genauen Rechnen und die Lagen dazu; quiet zählt Bilder seit den letzten neuen Lagen (-1: nichts offen).
        type(source_model), allocatable :: rig_source
        real(c_float) :: base_bound = 0.0_c_float
        real(c_float), allocatable :: base_positions(:, :)
        integer :: quiet = -1
        ! Modelle mit Tangenten: das gelesene Netz für den Zusatzpuffer; einmal gesagt, dass Tangenten fehlen.
        type(mesh_data), allocatable :: extras_source
        logical :: tangents_said = .false.
        type(c_ptr) :: transfer = c_null_ptr
    end type mesh_edit

    type(mesh_edit), target, save :: edits(MAX_MESH_EDITS)
    integer, save :: active_count = 0
    integer, save :: next_serial = 0
    character(len=:), allocatable, save :: last_error

contains

    ! ---------------------------------------------------------------- Anlegen

    ! Netz aus dem Skript: vertex_count Eckpunkte (Lage 0, Normale +y, UV 0), je Material (Namen mit | getrennt) ein
    ! Teil mit einem leeren Dreieck, bis set_triangles ihm welche gibt. Gleicher Name, gleiche Zahl und Materialien:
    ! derselbe Eintrag (F5). Sonst entsteht das Modell neu, bei schon geladenem Namen an Ort und Stelle (Entities
    ! bleiben). Liefert die Eckpunktzahl oder -1 (Grund in mesh_error).
    function api_mesh_create(path, vertex_count, materials) result(count)
        character(len=*), intent(in) :: path, materials
        integer(c_int), intent(in) :: vertex_count
        integer(c_int) :: count

        character(len=:), allocatable :: full, names(:)
        type(source_model) :: made
        integer :: slot, index, part, parts
        logical :: ok, rebuilt

        count = -1
        last_error = ""
        if (len_trim(path) < 1 .or. len_trim(path) > 240) then
            last_error = "ungültiger Modellname"
            return
        end if
        if (vertex_count < 1 .or. vertex_count > MAX_MESH_VERTICES) then
            last_error = "Eckpunktzahl außerhalb von 1 bis 4194304"
            return
        end if
        call split_names(materials, names)
        parts = size(names)
        if (parts < 1 .or. parts > 256) then
            last_error = "1 bis 256 Materialnamen erwartet (mit | getrennt, keiner leer)"
            return
        end if
        full = asset_path(path)
        slot = find(full)
        if (slot > 0) then
            ! Nur ein gültiger Eintrag aus mesh_create mit denselben Angaben bleibt. Verschachtelt, weil materials nur
            ! bei Netzen aus dem Skript angelegt ist (.and. wertet nicht verkürzt aus).
            if (edits(slot)%created .and. valid(slot)) then
                if (edits(slot)%count == vertex_count) then
                    if (edits(slot)%materials == materials) then
                        count = vertex_count
                        return
                    end if
                end if
            end if
            if (.not. edits(slot)%created .and. valid(slot)) then
                last_error = "der Name gehört einem bearbeiteten geladenen Modell"
                return
            end if
            call forget(slot)
        end if
        if (model_files%has(full)) then
            index = model_files%index_of(full, texture_files)
            if (.not. model_files%valid(full) .or. len(model_files%edit_refusal(index)) > 0) then
                last_error = "der Name gehört einem anderen Modell"
                return
            end if
        end if
        allocate (made%mesh%vertices(8, vertex_count), made%mesh%indices(3 * parts), made%parts(parts))
        made%mesh%vertices = 0.0_c_float
        made%mesh%vertices(5, :) = 1.0_c_float
        made%mesh%indices = 0_c_int32_t
        do part = 1, parts
            made%parts(part)%material = trim(names(part))
            made%parts(part)%texture_path = ""
            made%parts(part)%alpha_mode = ALPHA_OPAQUE
            made%parts(part)%roughness = 0.8_c_float
            made%parts(part)%first_index = 3 * (part - 1)
            made%parts(part)%index_count = 3
        end do
        call offer_model(full, made)
        if (model_files%has(full)) then
            rebuilt = model_files%rebuild(full, texture_files, ok)
            if (.not. (rebuilt .and. ok)) then
                last_error = "Neuaufbau des Modells fehlgeschlagen"
                return
            end if
            call renew_model_details()
            index = model_files%index_of(full, texture_files)
        else
            index = model_number(path)
        end if
        if (index <= 0 .or. index > MAX_MODELS) then
            last_error = "Modellvorrat oder Upload fehlgeschlagen"
            return
        end if
        if (model_files%path_of(index) /= full .or. len(model_files%edit_refusal(index)) > 0 &
            .or. model_files%triangles_of(index) /= parts) then
            last_error = "Modellupload hat kein vollständiges Netz geliefert"
            return
        end if
        slot = free_slot()
        if (slot == 0) then
            last_error = "zu viele bearbeitbare Netze (höchstens 64)"
            return
        end if
        associate (e => edits(slot))
            e%path = full
            e%materials = materials
            e%created = .true.
            e%model = index
            e%count = vertex_count
            e%render_count = vertex_count
            allocate (e%positions(3, vertex_count), e%normals(3, vertex_count), e%uvs(2, vertex_count))
            e%positions = 0.0_c_float
            e%normals = made%mesh%vertices(4:6, :)
            e%uvs = 0.0_c_float
            e%origin = identity(vertex_count)
            e%front_of = e%origin
            allocate (e%back_of(vertex_count), e%sum(3, vertex_count))
            e%back_of = 0
            e%triangles = made%mesh%indices
            e%part_first = made%parts%first_index
            e%part_count = made%parts%index_count
            allocate (e%part_sides(parts))
            e%part_sides = 1
            allocate (e%points(3, vertex_count))
            call activate(slot)
        end associate
        call list_part_vertices(slot)
        call refresh_hull(slot)
        count = vertex_count
    end function api_mesh_create

    ! Macht ein geladenes Modell bearbeitbar: CPU-Kopie über denselben Ladeweg (load_edit_geometry), Rückseitenkopien
    ! herausgerechnet, Schweißliste nach der Ladelage. Ein gültiger Eintrag bleibt (F5). Eckpunktzahl oder -1.
    function api_mesh_edit(path) result(count)
        character(len=*), intent(in) :: path
        integer(c_int) :: count

        character(len=:), allocatable :: full, error
        type(source_model), allocatable :: parsed
        integer :: slot, index

        count = -1
        last_error = ""
        if (len_trim(path) < 1) then
            last_error = "ungültiger Modellname"
            return
        end if
        full = asset_path(path)
        slot = find(full)
        if (slot > 0) then
            if (valid(slot)) then
                count = edits(slot)%count
                return
            end if
            call forget(slot)
        end if
        index = model_number(path)
        if (index <= 0) then
            last_error = "Modellvorrat voll"
            return
        end if
        allocate (parsed)
        if (.not. model_files%load_edit_geometry(index, parsed, error)) then
            last_error = error
            return
        end if
        slot = free_slot()
        if (slot == 0) then
            last_error = "zu viele bearbeitbare Netze (höchstens 64)"
            return
        end if
        call take_loaded(slot, full, index, parsed, error)
        if (len(error) > 0) then
            call forget(slot)
            last_error = error
            return
        end if
        call activate(slot)
        count = edits(slot)%count
    end function api_mesh_edit

    ! Füllt den Eintrag slot aus dem gelesenen Modell. Doppelseitige Teile (sides 2) tragen in der ersten Hälfte ihrer
    ! Indizes die Rückseiten (Folge a c b zu a b c der Vorderseite, gltf_loader); daraus und aus den Werten (Lage und
    ! UV gleich, Normale umgekehrt, Bit für Bit) folgt je Rückseiteneckpunkt sein Vorderseiteneckpunkt.
    subroutine take_loaded(slot, full, index, parsed, error)
        integer, intent(in) :: slot, index
        character(len=*), intent(in) :: full
        type(source_model), allocatable, intent(inout) :: parsed
        character(len=:), allocatable, intent(out) :: error

        integer, allocatable :: mirror(:), script(:), groups(:)
        integer :: n, part, half, first, k, b, f, r, s, count, at
        integer :: pair(3)

        error = ""
        n = size(parsed%mesh%vertices, 2)
        allocate (mirror(n), script(n))
        mirror = 0
        pair = [1, 3, 2]
        do part = 1, size(parsed%parts)
            if (parsed%parts(part)%sides /= 2) cycle
            half = parsed%parts(part)%index_count / 2
            first = parsed%parts(part)%first_index
            if (modulo(half, 3) /= 0) then
                error = "Rückseitenkopien nicht eindeutig (ungerade Indexzahl)"
                return
            end if
            do k = 0, half - 1
                b = parsed%mesh%indices(first + k + 1) + 1
                f = parsed%mesh%indices(first + half + 3 * (k / 3) + pair(modulo(k, 3) + 1)) + 1
                if (mirror(b) /= 0 .and. mirror(b) /= f) then
                    error = "Rückseitenkopien nicht eindeutig"
                    return
                end if
                mirror(b) = f
            end do
        end do
        do r = 1, n
            if (mirror(r) == 0) cycle
            f = mirror(r)
            if (mirror(f) /= 0 .or. f == r) then
                error = "Rückseitenkopien nicht eindeutig"
                return
            end if
            if (any(parsed%mesh%vertices(1:3, r) /= parsed%mesh%vertices(1:3, f)) .or. &
                any(parsed%mesh%vertices(7:8, r) /= parsed%mesh%vertices(7:8, f)) .or. &
                any(transfer(parsed%mesh%vertices(4:6, r), 0_c_int32_t, 3) /= &
                    transfer(-parsed%mesh%vertices(4:6, f), 0_c_int32_t, 3))) then
                error = "Rückseitenkopie weicht von ihrer Vorderseite ab"
                return
            end if
        end do
        ! Vorderseiten werden die Eckpunkte des Skripts, in der Folge des Netzes.
        count = 0
        script = 0
        do r = 1, n
            if (mirror(r) /= 0) cycle
            count = count + 1
            script(r) = count
        end do
        associate (e => edits(slot))
            e%path = full
            e%created = .false.
            e%model = index
            e%count = count
            e%render_count = n
            allocate (e%origin(n), e%front_of(count), e%back_of(count))
            e%back_of = 0
            do r = 1, n
                if (mirror(r) == 0) then
                    e%origin(r) = script(r)
                    e%front_of(script(r)) = r
                else
                    s = script(mirror(r))
                    e%origin(r) = -s
                    e%back_of(s) = r
                end if
            end do
            allocate (e%positions(3, count), e%normals(3, count), e%uvs(2, count), e%sum(3, count))
            do concurrent (s = 1:count)
                e%positions(:, s) = parsed%mesh%vertices(1:3, e%front_of(s))
                e%normals(:, s) = parsed%mesh%vertices(4:6, e%front_of(s))
                e%uvs(:, s) = parsed%mesh%vertices(7:8, e%front_of(s))
            end do
            ! Vorderseiten der Teile im Raum der Felder.
            allocate (e%part_first(size(parsed%parts)), e%part_count(size(parsed%parts)), &
                      e%part_sides(size(parsed%parts)))
            allocate (e%triangles(size(parsed%mesh%indices)))
            at = 0
            do part = 1, size(parsed%parts)
                e%part_sides(part) = max(1, min(2, parsed%parts(part)%sides))
                first = parsed%parts(part)%first_index
                half = parsed%parts(part)%index_count
                if (e%part_sides(part) == 2) then
                    half = half / 2
                    first = first + half
                end if
                e%part_first(part) = at
                e%part_count(part) = half
                do k = 1, half
                    r = parsed%mesh%indices(first + k) + 1
                    if (e%origin(r) <= 0) then
                        error = "Vorderseite zeigt auf eine Rückseitenkopie"
                        return
                    end if
                    e%triangles(at + k) = int(e%origin(r) - 1, c_int32_t)
                end do
                at = at + half
            end do
            e%triangles = e%triangles(:at)
            call list_part_vertices(slot)
            ! Geschweißt wird nur, was im selben Raum liegt: Teile mit Haut im Raum ihrer Haut, starre Teile mit
            ! Knoten im Raum ihres Knotens.
            allocate (groups(count))
            groups = 0
            do part = size(parsed%parts), 1, -1
                if (parsed%parts(part)%skin > 0) then
                    groups(e%part_vertices(e%part_vertex_first(part):e%part_vertex_first(part + 1) - 1)) = &
                        -parsed%parts(part)%skin
                else
                    groups(e%part_vertices(e%part_vertex_first(part):e%part_vertex_first(part + 1) - 1)) = &
                        max(0, parsed%parts(part)%node)
                end if
            end do
            allocate (e%weld(count))
            call weld_points(e%positions, e%weld, groups)
            if (rigid_points(index)) allocate (e%points(3, n))
            if (allocated(parsed%mesh%tangents)) then
                if (tangented(index) .and. size(parsed%mesh%tangents, 2) == n) then
                    allocate (e%tangents(4, count))
                    do concurrent (s = 1:count)
                        e%tangents(:, s) = parsed%mesh%tangents(:, e%front_of(s))
                    end do
                    allocate (e%extras_source)
                    e%extras_source = parsed%mesh
                end if
            end if
            if (allocated(parsed%skeleton)) then
                e%skinned = .true.
                e%base_bound = loaded_bound(index)
                e%base_positions = e%positions
                call move_alloc(parsed, e%rig_source)
            end if
        end associate
    end subroutine take_loaded

    ! ---------------------------------------------------------------- Abfragen

    ! Adresse eines Felds: 0 Lage (3 je Eckpunkt), 1 Normale (3), 2 UV (2), 3 Tangente (4; NULL ohne). Fest bis zur
    ! nächsten Fassung (mesh_info 2).
    function api_mesh_array(path, which) result(address)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: which
        type(c_ptr) :: address

        integer :: slot

        address = c_null_ptr
        slot = usable(path)
        if (slot == 0) return
        select case (which)
        case (0)
            address = c_loc(edits(slot)%positions)
        case (1)
            address = c_loc(edits(slot)%normals)
        case (2)
            address = c_loc(edits(slot)%uvs)
        case (3)
            if (associated(edits(slot)%tangents)) address = c_loc(edits(slot)%tangents)
        end select
    end function api_mesh_array

    ! 0 Eckpunkte, 1 Teile, 2 Fassung, 3 Dreiecke (Vorderseiten), 4 Eckpunkte des Netzes samt Rückseitenkopien;
    ! -1 ohne gültigen Eintrag.
    function api_mesh_info(path, which) result(value)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: which
        integer(c_int) :: value

        integer :: slot

        value = -1
        slot = usable(path)
        if (slot == 0) return
        associate (e => edits(slot))
            select case (which)
            case (0)
                value = e%count
            case (1)
                value = size(e%part_first)
            case (2)
                value = e%serial
            case (3)
                value = size(e%triangles) / 3
            case (4)
                value = e%render_count
            end select
        end associate
    end function api_mesh_info

    ! Teil part (ab 1): 0 erster Eckpunkt (ab 0), 1 Eckpunktzahl (vom kleinsten bis zum größten benutzten), 2 erster
    ! Index in der Liste der Vorderseiten, 3 Indexzahl. -1 ohne Eintrag oder Teil.
    function api_mesh_part(path, part, which) result(value)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: part, which
        integer(c_int) :: value

        integer :: slot

        value = -1
        slot = usable(path)
        if (slot == 0) return
        associate (e => edits(slot))
            if (part < 1 .or. part > size(e%part_first)) return
            select case (which)
            case (0, 1)
                value = 0
                if (e%part_count(part) == 0) return
                associate (used => e%triangles(e%part_first(part) + 1:e%part_first(part) + e%part_count(part)))
                    if (which == 0) then
                        value = minval(used)
                    else
                        value = maxval(used) - minval(used) + 1
                    end if
                end associate
            case (2)
                value = e%part_first(part)
            case (3)
                value = e%part_count(part)
            end select
        end associate
    end function api_mesh_part

    function api_mesh_error() result(address)
        type(c_ptr) :: address

        if (.not. allocated(last_error)) last_error = ""
        address = shared_text(last_error)
    end function api_mesh_error

    ! ---------------------------------------------------------------- Ändern

    ! Neue Dreiecke für Teil part (ab 1): count Indizes (int32 ab 0, Raum der Eckpunkte des Skripts). Doppelseitige
    ! Teile bekommen ihre Rückseiten von der Engine (nur aus Eckpunkten, die eine Rückseitenkopie haben). Lädt den
    ! Indexbuffer neu; Ungültiges lässt den Vorgänger stehen.
    function api_mesh_set_triangles(path, part, indices_address, count) result(ok)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: part, count
        type(c_ptr), intent(in) :: indices_address
        logical(c_bool) :: ok

        integer(c_int32_t), pointer :: given(:)
        integer(c_int32_t), allocatable :: triangles(:), render(:)
        integer, allocatable :: first(:), counted(:), render_first(:), render_count(:)
        integer :: slot, p, k, at, before, after

        ok = .false.
        last_error = ""
        slot = usable(path)
        if (slot == 0) then
            last_error = "kein bearbeitbares Netz unter diesem Namen"
            return
        end if
        associate (e => edits(slot))
            if (part < 1 .or. part > size(e%part_first)) then
                last_error = "kein solcher Teil"
                return
            end if
            if (count < 0 .or. count > MAX_MESH_INDICES .or. modulo(count, 3) /= 0) then
                last_error = "Indexzahl ist keine Zahl von Dreiecken"
                return
            end if
            if (count > 0 .and. .not. c_associated(indices_address)) then
                last_error = "keine Indizes"
                return
            end if
            if (count > 0) then
                call c_f_pointer(indices_address, given, [count])
            else
                allocate (given(0))
            end if
            if (.not. indices_valid(given, e%count)) then
                last_error = "Index außerhalb der Eckpunkte"
                if (count == 0) deallocate (given)
                return
            end if
            if (e%part_sides(part) == 2 .and. count > 0) then
                if (any(e%back_of(given + 1) == 0)) then
                    last_error = "doppelseitiger Teil: Eckpunkt ohne Rückseitenkopie"
                    return
                end if
            end if
            before = e%part_first(part)
            after = before + e%part_count(part)
            if (size(e%triangles) - e%part_count(part) + count == 0) then
                last_error = "das Netz braucht mindestens ein Dreieck"
                if (count == 0) deallocate (given)
                return
            end if
            triangles = [e%triangles(:before), given, e%triangles(after + 1:)]
            if (count == 0) deallocate (given)
            first = e%part_first
            counted = e%part_count
            counted(part) = count
            at = 0
            do p = 1, size(first)
                first(p) = at
                at = at + counted(p)
            end do
            ! Indexbuffer im Raum des Netzes: je doppelseitigem Teil erst die Rückseiten (a c b), dann die Vorderseiten.
            allocate (render(sum(counted * e%part_sides)), render_first(size(first)), render_count(size(first)))
            at = 0
            do p = 1, size(first)
                render_first(p) = at
                if (e%part_sides(p) == 2) then
                    do k = first(p) + 1, first(p) + counted(p), 3
                        render(at + 1) = int(e%back_of(triangles(k) + 1) - 1, c_int32_t)
                        render(at + 2) = int(e%back_of(triangles(k + 2) + 1) - 1, c_int32_t)
                        render(at + 3) = int(e%back_of(triangles(k + 1) + 1) - 1, c_int32_t)
                        at = at + 3
                    end do
                end if
                do k = first(p) + 1, first(p) + counted(p)
                    render(at + 1) = int(e%front_of(triangles(k) + 1) - 1, c_int32_t)
                    at = at + 1
                end do
                render_count(p) = at - render_first(p)
            end do
            if (.not. valid(slot)) then
                last_error = "das Modell gehört nicht mehr zu diesem Eintrag"
                return
            end if
            if (.not. model_files%set_edit_triangles(e%model, render, render_first, render_count)) then
                last_error = "Indexbuffer nicht hochgeladen"
                return
            end if
            ! Das gelesene Modell der genauen Hülle bekommt dieselben Dreiecke.
            if (allocated(e%rig_source)) then
                e%rig_source%mesh%indices = render
                do p = 1, size(render_first)
                    e%rig_source%parts(p)%first_index = render_first(p)
                    e%rig_source%parts(p)%index_count = render_count(p)
                end do
            end if
            call move_alloc(triangles, e%triangles)
            call move_alloc(first, e%part_first)
            call move_alloc(counted, e%part_count)
        end associate
        call list_part_vertices(slot)
        ! Neue Dreiecke können Eckpunkte benutzen, die die Hülle nie sah; gehäutete Modelle rechnen sie deshalb gleich
        ! genau (selten, wie das Neuhochladen der Indizes).
        if (edits(slot)%skinned) then
            call exact_hull(slot)
        else
            call refresh_hull(slot)
        end if
        ok = .true.
    end function api_mesh_set_triangles

    ! Merkt, was sich geändert hat (Bits MESH_*); wirkt vor dem nächsten Bild. Falsch ohne gültigen Eintrag.
    function api_mesh_update(path, what) result(ok)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: what
        logical(c_bool) :: ok

        integer :: slot

        ok = .false.
        if (what < 0 .or. what > 31) then
            last_error = "unbekannte Bits"
            return
        end if
        slot = usable(path)
        if (slot == 0) then
            last_error = "kein bearbeitbares Netz unter diesem Namen"
            return
        end if
        edits(slot)%dirty = ior(edits(slot)%dirty, int(what))
        ok = .true.
    end function api_mesh_update

    ! Gibt die CPU-Kopie frei; das Modell bleibt, wie es zuletzt hochgeladen wurde.
    subroutine api_mesh_release(path)
        character(len=*), intent(in) :: path

        integer :: slot

        slot = find(asset_path(path))
        if (slot > 0) call forget(slot)
    end subroutine api_mesh_release

    ! Weltleeren: alle Einträge fort. Die Modelle bleiben im Vorrat (Freigabe wie jedes Modell).
    subroutine meshes_clear()
        integer :: slot

        do slot = 1, MAX_MESH_EDITS
            if (edits(slot)%active) call forget(slot)
        end do
    end subroutine meshes_clear

    ! ---------------------------------------------------------------- Je Bild

    ! Am Anfang von collect_viewports: Normalen neu, Upload, Hülle, Kollisionspunkte für jeden Eintrag mit Bits.
    subroutine flush_mesh_edits()
        integer :: slot
        logical :: uploaded

        if (active_count == 0) return
        do slot = 1, MAX_MESH_EDITS
            if (.not. edits(slot)%active) cycle
            if (.not. valid(slot)) then
                edits(slot)%stale = .true.
                edits(slot)%dirty = 0
                cycle
            end if
            associate (e => edits(slot))
                if (e%dirty == 0) then
                    if (e%quiet >= 0) then
                        e%quiet = e%quiet + 1
                        if (e%quiet >= QUIET_FRAMES) call exact_hull(slot)
                    end if
                    cycle
                end if
                if (iand(e%dirty, MESH_RECOMPUTE_NORMALS) /= 0) then
                    if (.not. allocated(e%weld)) then
                        allocate (e%weld(e%count))
                        call weld_points(e%positions, e%weld)
                    end if
                    call welded_normals(e%positions, e%triangles, e%weld, e%normals, e%sum)
                    e%dirty = ior(e%dirty, MESH_NORMALS)
                end if
                if (iand(e%dirty, MESH_POSITIONS + MESH_NORMALS + MESH_UVS) /= 0 .and. c_associated(gpu_device)) then
                    associate (item => model_files%loaded_model(e%model))
                        uploaded = upload_vertices(gpu_device, item%mesh, e%transfer, e%positions, e%normals, e%uvs, &
                                                   e%origin)
                    end associate
                end if
                if (iand(e%dirty, MESH_TANGENTS) /= 0 .and. associated(e%tangents)) call refresh_tangents(slot)
                if (iand(e%dirty, MESH_POSITIONS) /= 0) then
                    if (associated(e%tangents) .and. iand(e%dirty, MESH_TANGENTS) == 0 .and. .not. e%tangents_said) then
                        print '(3a)', "Netz aus dem Skript: ", e%path, &
                            " hat Tangenten; geänderte Lagen ohne neue Tangenten (Bit 8) verfälschen die Normalenkarte."
                        e%tangents_said = .true.
                    end if
                    call refresh_hull(slot)
                end if
                e%dirty = 0
            end associate
        end do
    end subroutine flush_mesh_edits

    ! Hülle nach den Lagen: starre Modelle wie beim Laden (Quader, Mitte, Kugel, Teilmitten, Kollisionspunkte);
    ! gehäutete um den Zuwachs des Radius der Ruhelage erweitert, genau erst nach QUIET_FRAMES Bildern Ruhe.
    subroutine refresh_hull(slot)
        integer, intent(in) :: slot

        real(c_float) :: center(3), bound, low(3), high(3), moved
        real(c_float), allocatable :: centers(:, :)
        integer :: r, s

        associate (e => edits(slot))
            call part_centers(slot, centers)
            if (e%skinned) then
                associate (item => model_files%loaded_model(e%model))
                    center = item%center
                end associate
                ! Kein Eckpunkt kommt im Bild weiter von der genauen Hülle fort, als er sich in der Ruhelage bewegt hat,
                ! solange die Gelenkmatrizen nicht vergrößern (der Radius der Ruhelage allein begrenzt eine
                ! Verschiebung bei gleichem Radius nicht).
                moved = 0.0_c_float
                do s = 1, e%count
                    moved = max(moved, (e%positions(1, s) - e%base_positions(1, s))**2 &
                                + (e%positions(2, s) - e%base_positions(2, s))**2 &
                                + (e%positions(3, s) - e%base_positions(3, s))**2)
                end do
                bound = e%base_bound + sqrt(moved)
                low = -bound
                high = bound
                e%quiet = 0
            else
                call mesh_hull(e%positions, center, bound, low, high)
                if (allocated(e%points)) then
                    do concurrent (r = 1:e%render_count)
                        e%points(:, r) = e%positions(:, abs(e%origin(r)))
                    end do
                    call model_files%set_edit_points(e%model, e%points)
                end if
            end if
            call publish_hull(e%model, center, bound, low, high, centers)
        end associate
    end subroutine refresh_hull

    ! Genaue Hülle eines gehäuteten Modells wie beim Laden (animated_bound) über die aktuellen Lagen.
    subroutine exact_hull(slot)
        integer, intent(in) :: slot

        real(c_float) :: bound, center(3)
        real(c_float), allocatable :: centers(:, :)
        integer :: r

        associate (e => edits(slot))
            e%quiet = -1
            if (.not. allocated(e%rig_source)) return
            do concurrent (r = 1:e%render_count)
                e%rig_source%mesh%vertices(1:3, r) = e%positions(:, abs(e%origin(r)))
            end do
            bound = animated_bound(e%rig_source)
            e%base_bound = bound
            e%base_positions = e%positions
            associate (item => model_files%loaded_model(e%model))
                center = item%center
            end associate
            call part_centers(slot, centers)
            call publish_hull(e%model, center, bound, [-bound, -bound, -bound], [bound, bound, bound], centers)
        end associate
    end subroutine exact_hull

    subroutine publish_hull(index, center, bound, low, high, centers)
        integer, intent(in) :: index
        real(c_float), intent(in) :: center(3), bound, low(3), high(3), centers(:, :)

        call model_files%set_edit_hull(index, center, bound, low, high, centers)
        if (index < 1 .or. index > MAX_MODELS) return
        model_bounds(index) = bound
        model_centers(:, index) = center
        model_low(:, index) = low
        model_high(:, index) = high
    end subroutine publish_hull

    ! Mitte des Quaders um die Eckpunkte jedes Teils (wie part_center beim Laden; Rückseitenkopien liegen gleich).
    ! Über die Liste der benutzten Eckpunkte statt über alle Indizes: Minimum und Maximum hängen nicht an der Folge.
    subroutine part_centers(slot, centers)
        integer, intent(in) :: slot
        real(c_float), allocatable, intent(out) :: centers(:, :)

        real(c_float) :: low(3), high(3)
        integer :: part, k, s

        associate (e => edits(slot))
            allocate (centers(3, size(e%part_first)))
            centers = 0.0_c_float
            do part = 1, size(e%part_first)
                if (e%part_vertex_first(part + 1) <= e%part_vertex_first(part)) cycle
                low = huge(1.0_c_float)
                high = -huge(1.0_c_float)
                do k = e%part_vertex_first(part), e%part_vertex_first(part + 1) - 1
                    s = e%part_vertices(k)
                    low = min(low, e%positions(:, s))
                    high = max(high, e%positions(:, s))
                end do
                centers(:, part) = 0.5_c_float * (low + high)
            end do
        end associate
    end subroutine part_centers

    ! Baut die Listen der benutzten Eckpunkte je Teil neu (nach neuen Dreiecken).
    subroutine list_part_vertices(slot)
        integer, intent(in) :: slot

        logical, allocatable :: used(:)
        integer :: part, k, s, at

        associate (e => edits(slot))
            allocate (used(e%count))
            if (allocated(e%part_vertices)) deallocate (e%part_vertices)
            if (allocated(e%part_vertex_first)) deallocate (e%part_vertex_first)
            allocate (e%part_vertices(size(e%triangles)), e%part_vertex_first(size(e%part_first) + 1))
            at = 1
            do part = 1, size(e%part_first)
                e%part_vertex_first(part) = at
                used = .false.
                do k = e%part_first(part) + 1, e%part_first(part) + e%part_count(part)
                    used(e%triangles(k) + 1) = .true.
                end do
                do s = 1, e%count
                    if (.not. used(s)) cycle
                    e%part_vertices(at) = s
                    at = at + 1
                end do
            end do
            e%part_vertex_first(size(e%part_first) + 1) = at
        end associate
    end subroutine list_part_vertices

    ! Tangenten in den Zusatzpuffer: Rückseitenkopien mit umgekehrtem w (wie der glTF-Lader).
    subroutine refresh_tangents(slot)
        integer, intent(in) :: slot

        integer :: r
        logical :: ok

        associate (e => edits(slot))
            if (.not. allocated(e%extras_source)) return
            do concurrent (r = 1:e%render_count)
                e%extras_source%tangents(:, r) = e%tangents(:, abs(e%origin(r)))
                if (e%origin(r) < 0) e%extras_source%tangents(4, r) = -e%tangents(4, abs(e%origin(r)))
            end do
            if (c_associated(gpu_device)) ok = model_files%set_edit_extras(e%model, e%extras_source)
        end associate
    end subroutine refresh_tangents

    ! ---------------------------------------------------------------- Verzeichnis

    logical function rigid_points(index)
        integer, intent(in) :: index

        associate (item => model_files%loaded_model(index))
            rigid_points = allocated(item%collision_points)
        end associate
    end function rigid_points

    logical function tangented(index)
        integer, intent(in) :: index

        associate (item => model_files%loaded_model(index))
            tangented = item%mesh%tangented
        end associate
    end function tangented

    real(c_float) function loaded_bound(index)
        integer, intent(in) :: index

        associate (item => model_files%loaded_model(index))
            loaded_bound = item%bound
        end associate
    end function loaded_bound

    pure function identity(n) result(numbers)
        integer, intent(in) :: n
        integer, allocatable :: numbers(:)

        integer :: i

        numbers = [(i, i = 1, n)]
    end function identity

    ! Materialnamen aus „a|b|c“; ein leerer Name macht die Liste leer (ungültig).
    subroutine split_names(text, names)
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: names(:)

        integer :: count, start, bar, i, longest

        count = 1
        do i = 1, len(text)
            if (text(i:i) == '|') count = count + 1
        end do
        longest = max(1, len(text))
        allocate (character(len=longest) :: names(count))
        start = 1
        do i = 1, count
            bar = index(text(start:), '|')
            if (bar == 0) then
                names(i) = text(start:)
            else
                names(i) = text(start:start + bar - 2)
            end if
            if (len_trim(names(i)) == 0) then
                deallocate (names)
                allocate (character(len=1) :: names(0))
                return
            end if
            if (bar > 0) start = start + bar
        end do
    end subroutine split_names

    ! Platz des Eintrags zum Cachenamen full (auch eines ungültigen); 0 ohne.
    integer function find(full) result(slot)
        character(len=*), intent(in) :: full

        integer :: i

        slot = 0
        if (active_count == 0) return
        do i = 1, MAX_MESH_EDITS
            if (.not. edits(i)%active) cycle
            if (edits(i)%path == full) then
                slot = i
                return
            end if
        end do
    end function find

    ! Gültiger Eintrag zum Namen, wie das Skript ihn schreibt; 0 sonst.
    integer function usable(path) result(slot)
        character(len=*), intent(in) :: path

        slot = find(asset_path(path))
        if (slot == 0) return
        if (.not. valid(slot)) then
            edits(slot)%stale = .true.
            slot = 0
        end if
    end function usable

    ! Ob das Modell des Eintrags noch dasselbe Netz ist: gleicher Name auf dem Platz und gleiche Fassung der
    ! Bearbeitung (Freigabe, Neuladen, Neuaufbau setzen sie zurück).
    logical function valid(slot)
        integer, intent(in) :: slot

        valid = .false.
        if (.not. edits(slot)%active .or. edits(slot)%stale) return
        if (model_files%path_of(edits(slot)%model) /= edits(slot)%path) return
        if (model_files%edit_serial_of(edits(slot)%model) /= edits(slot)%model_serial) return
        ! Eine später eingeschaltete Variante zeichnet andere Buffer und ändert die Fassung nicht.
        valid = model_files%edit_allowed(edits(slot)%model)
    end function valid

    integer function free_slot() result(slot)
        integer :: i

        slot = 0
        do i = 1, MAX_MESH_EDITS
            if (.not. edits(i)%active) then
                slot = i
                return
            end if
        end do
    end function free_slot

    ! Macht den gefüllten Eintrag gültig: neue Fassung, Bearbeitungsfassung am Modell, Transferpuffer.
    subroutine activate(slot)
        integer, intent(in) :: slot

        associate (e => edits(slot))
            e%active = .true.
            e%stale = .false.
            e%dirty = 0
            if (next_serial == huge(next_serial)) next_serial = 0
            next_serial = next_serial + 1
            e%serial = next_serial
            e%model_serial = model_files%mark_edited(e%model)
            e%transfer = create_vertex_transfer(gpu_device, e%render_count)
        end associate
        active_count = active_count + 1
    end subroutine activate

    subroutine forget(slot)
        integer, intent(in) :: slot

        associate (e => edits(slot))
            if (c_associated(e%transfer) .and. c_associated(gpu_device)) &
                call sdl_release_gpu_transfer_buffer(gpu_device, e%transfer)
            if (associated(e%positions)) deallocate (e%positions)
            if (associated(e%normals)) deallocate (e%normals)
            if (associated(e%uvs)) deallocate (e%uvs)
            if (associated(e%tangents)) deallocate (e%tangents)
            if (e%active) active_count = active_count - 1
        end associate
        edits(slot) = mesh_edit()
    end subroutine forget

    ! Bytes, die die Schicht je bearbeitbarem Netz hält: Felder des Skripts, Schweißliste, Dreiecke, Teillisten,
    ! Arbeitsfelder. Eine Leckprobe fragt sie statt des Hauptspeichers des Prozesses, weil der Address-Sanitizer
    ! Freigegebenes in seiner Quarantäne behält und der Prozess damit wächst, ohne dass die Schicht etwas behält. Das gelesene Modell für die Hülle (rig_source) und das Zusatznetz für Tangenten (extras_source)
    ! zählen nicht mit: Sie entstehen einmal je Fassung.
    function mesh_edit_bytes() result(bytes)
        integer(int64) :: bytes
        integer :: slot
        integer(int64) :: float_bytes, int_bytes, int32_bytes

        float_bytes = int(storage_size(0.0_c_float) / 8, int64)
        int_bytes = int(storage_size(0) / 8, int64)
        int32_bytes = int(storage_size(0_c_int32_t) / 8, int64)
        bytes = 0_int64
        do slot = 1, MAX_MESH_EDITS
            if (.not. edits(slot)%active) cycle
            associate (e => edits(slot))
                if (associated(e%positions)) bytes = bytes + size(e%positions, kind=int64) * float_bytes
                if (associated(e%normals)) bytes = bytes + size(e%normals, kind=int64) * float_bytes
                if (associated(e%uvs)) bytes = bytes + size(e%uvs, kind=int64) * float_bytes
                if (associated(e%tangents)) bytes = bytes + size(e%tangents, kind=int64) * float_bytes
                if (allocated(e%origin)) bytes = bytes + size(e%origin, kind=int64) * int_bytes
                if (allocated(e%front_of)) bytes = bytes + size(e%front_of, kind=int64) * int_bytes
                if (allocated(e%back_of)) bytes = bytes + size(e%back_of, kind=int64) * int_bytes
                if (allocated(e%weld)) bytes = bytes + size(e%weld, kind=int64) * int_bytes
                if (allocated(e%sum)) bytes = bytes + size(e%sum, kind=int64) * float_bytes
                if (allocated(e%triangles)) bytes = bytes + size(e%triangles, kind=int64) * int32_bytes
                if (allocated(e%part_first)) bytes = bytes + size(e%part_first, kind=int64) * int_bytes
                if (allocated(e%part_count)) bytes = bytes + size(e%part_count, kind=int64) * int_bytes
                if (allocated(e%part_sides)) bytes = bytes + size(e%part_sides, kind=int64) * int_bytes
                if (allocated(e%part_vertices)) bytes = bytes + size(e%part_vertices, kind=int64) * int_bytes
                if (allocated(e%part_vertex_first)) bytes = bytes + size(e%part_vertex_first, kind=int64) * int_bytes
                if (allocated(e%points)) bytes = bytes + size(e%points, kind=int64) * float_bytes
                if (allocated(e%base_positions)) bytes = bytes + size(e%base_positions, kind=int64) * float_bytes
            end associate
        end do
    end function mesh_edit_bytes

end module api_meshes
