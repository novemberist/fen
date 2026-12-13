! Skript-API: Szenenbeschreibungen aus Dateien lesen. Texte gehen als C-Zeichenkette in einem gemeinsamen Puffer zurück.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_scenes
    use, intrinsic :: iso_fortran_env, only: int64
    use :: load_messages, only: note_file_load, load_stamp, LOAD_NOTE_SCENE
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_loc, c_null_ptr, c_ptr
    use :: math3d, only: compose, decompose
    use :: files, only: file_signature
    use :: convert_files, only: canonical
    use :: project, only: asset_path
    use :: scene_source, only: scene_description, load_scene
    use :: models, only: model
    use :: math3d, only: normalize
    use :: engine_world, only: light_color, light_range, node_values, scene_by_path, scene_count, scene_origin, &
        scene_origins, scenes, shared_text
    implicit none
    private

    public :: api_asset_file, api_asset_canonical
    public :: api_scene_load, api_scene_read, api_scene_node_count, api_scene_node_kind, api_scene_node_mesh_name, api_scene_node_model, api_scene_node_name, &
        api_scene_node_parent, api_scene_node_property_count, api_scene_node_property_key, &
        api_scene_node_property_value, api_scene_node_values, api_scene_version

contains

    ! Text als C-Zeichenkette im gemeinsamen Puffer; NULL, wenn es keinen gibt.
    function text_result(text) result(address)
        character(len=:), allocatable, intent(in) :: text
        type(c_ptr) :: address

        address = c_null_ptr
        if (allocated(text)) address = shared_text(text)
    end function text_result

    ! Ob es die Szene und in ihr den Knoten mit diesen Nummern (ab 0) gibt.
    pure function node_exists(scene, node) result(exists)
        integer(c_int), intent(in) :: scene, node
        logical :: exists

        exists = .false.
        if (scene < 0 .or. scene >= scene_count) return
        exists = node >= 0 .and. node < size(scenes(scene + 1)%nodes)
    end function node_exists

    ! Der Pfad einer Datei so, wie die Engine sie öffnet (asset_path), für Skripte, die selbst lesen oder schreiben.
    function api_asset_file(path) result(text)
        character(len=*), intent(in) :: path
        type(c_ptr) :: text

        character(len=:), allocatable :: resolved

        resolved = asset_path(path)
        text = text_result(resolved)
    end function api_asset_file

    ! Eine unveränderliche Generation einmal auflösen, bevor später Modelle daraus nachgeladen werden.
    function api_asset_canonical(path) result(text)
        character(len=*), intent(in) :: path
        type(c_ptr) :: text
        character(len=:), allocatable :: resolved
        resolved=canonical(asset_path(path))
        text=text_result(resolved)
    end function api_asset_canonical

    function api_scene_load(given_path) result(scene)
        character(len=*), intent(in) :: given_path
        integer(c_int) :: scene

        scene = scene_entry(given_path, .false.)
    end function api_scene_load

    ! Wie api_scene_load, aber ohne die Zeile „Szene geladen“: für internes Lesen (Rahmen einer ganzen Modelldatei in
    ! model_bounds.fnl), dessen Datei die Ausgabe schon als Modell nennt. Fehler meldet es weiter.
    function api_scene_read(given_path) result(scene)
        character(len=*), intent(in) :: given_path
        integer(c_int) :: scene

        scene = scene_entry(given_path, .true.)
    end function api_scene_read

    function scene_entry(given_path, quiet) result(scene)
        character(len=*), intent(in) :: given_path
        logical, intent(in) :: quiet
        integer(c_int) :: scene

        type(scene_description), allocatable :: larger(:)
        type(scene_origin), allocatable :: larger_origins(:)
        type(scene_description) :: loaded
        character(len=:), allocatable :: error
        character(len=:), allocatable :: path
        integer :: index

        character(len=:), allocatable :: load_line
        integer(int64) :: load_started

        load_started = load_stamp()
        path = asset_path(given_path)
        if (scene_by_path%find(path, index)) then
            scene = int(index - 1, c_int)
            return
        end if
        index = 0
        if (load_scene(path, loaded, error)) then
            if (.not. allocated(scenes)) allocate (scenes(8), scene_origins(8))
            if (scene_count == size(scenes)) then
                allocate (larger(2 * scene_count), larger_origins(2 * scene_count))
                larger(:scene_count) = scenes(:scene_count)
                larger_origins(:scene_count) = scene_origins(:scene_count)
                call move_alloc(larger, scenes)
                call move_alloc(larger_origins, scene_origins)
            end if
            scene_count = scene_count + 1
            scenes(scene_count) = loaded
            scene_origins(scene_count)%path = path
            scene_origins(scene_count)%signature = file_signature(path)
            index = scene_count
            if (.not. quiet) then
                allocate (character(len=len(path) + 256) :: load_line)
                write (load_line, '(3a, i0, a)') "Szene geladen: ", path, " (", size(loaded%nodes), " Knoten)"
                call note_file_load(LOAD_NOTE_SCENE, load_line, path, load_started)
            end if
        else
            print '(4a)', "Szene nicht ladbar (", path, "): ", error
        end if
        call scene_by_path%set(path, index)
        scene = int(index - 1, c_int)
    end function scene_entry

    function api_scene_version(scene) result(version)
        integer(c_int), intent(in) :: scene
        integer(c_int) :: version

        version = -1
        if (scene >= 0 .and. scene < scene_count) version = int(scene_origins(scene + 1)%version, c_int)
    end function api_scene_version

    function api_scene_node_count(scene) result(count)
        integer(c_int), intent(in) :: scene
        integer(c_int) :: count

        count = 0
        if (scene >= 0 .and. scene < scene_count) count = int(size(scenes(scene + 1)%nodes), c_int)
    end function api_scene_node_count

    function api_scene_node_name(scene, node) result(text)
        integer(c_int), intent(in) :: scene, node
        type(c_ptr) :: text

        text = c_null_ptr
        if (node_exists(scene, node)) text = text_result(scenes(scene + 1)%nodes(node + 1)%name)
    end function api_scene_node_name

    function api_scene_node_parent(scene, node) result(parent)
        integer(c_int), intent(in) :: scene, node
        integer(c_int) :: parent

        parent = -1
        if (node_exists(scene, node)) parent = int(scenes(scene + 1)%nodes(node + 1)%parent - 1, c_int)
    end function api_scene_node_parent

    function api_scene_node_kind(scene, node) result(kind)
        integer(c_int), intent(in) :: scene, node
        integer(c_int) :: kind

        kind = 0
        if (node_exists(scene, node)) kind = int(scenes(scene + 1)%nodes(node + 1)%kind, c_int)
    end function api_scene_node_kind

    function api_scene_node_mesh_name(scene, node) result(text)
        integer(c_int), intent(in) :: scene, node
        type(c_ptr) :: text

        text = c_null_ptr
        if (.not. node_exists(scene, node)) return
        text = text_result(scenes(scene + 1)%nodes(node + 1)%mesh_name)
    end function api_scene_node_mesh_name

    function api_scene_node_model(scene, node) result(text)
        integer(c_int), intent(in) :: scene, node
        type(c_ptr) :: text

        text = c_null_ptr
        if (node_exists(scene, node)) text = text_result(scenes(scene + 1)%nodes(node + 1)%model)
    end function api_scene_node_model

    function api_scene_node_property_count(scene, node) result(count)
        integer(c_int), intent(in) :: scene, node
        integer(c_int) :: count

        count = 0
        if (node_exists(scene, node)) count = int(size(scenes(scene + 1)%nodes(node + 1)%properties), c_int)
    end function api_scene_node_property_count

    function api_scene_node_property_key(scene, node, index) result(text)
        integer(c_int), intent(in) :: scene, node, index
        type(c_ptr) :: text

        text = c_null_ptr
        if (index < 0 .or. index >= api_scene_node_property_count(scene, node)) return
        text = text_result(scenes(scene + 1)%nodes(node + 1)%properties(index + 1)%key)
    end function api_scene_node_property_key

    function api_scene_node_property_value(scene, node, index) result(text)
        integer(c_int), intent(in) :: scene, node, index
        type(c_ptr) :: text

        text = c_null_ptr
        if (index < 0 .or. index >= api_scene_node_property_count(scene, node)) return
        text = text_result(scenes(scene + 1)%nodes(node + 1)%properties(index + 1)%value)
    end function api_scene_node_property_value

    ! Zahlen eines Knotens, nachdem die ganze Szene an die übergebene Stelle gesetzt wurde (Ort, Drehwinkel, Größe
    ! je Achse; für die Szene, wie sie in der Datei steht: 0 0 0, 0 0 0, 1 1 1).
    function api_scene_node_values(scene, node, x, y, z, rotation_x, rotation_y, rotation_z, scale_x, scale_y, scale_z) &
        result(address)
        integer(c_int), intent(in) :: scene, node
        real(c_float), intent(in) :: x, y, z, rotation_x, rotation_y, rotation_z, scale_x, scale_y, scale_z
        type(c_ptr) :: address

        real(c_float) :: placement(4, 4), world(4, 4), forward(4)

        address = c_loc(node_values)
        node_values = 0.0_c_float
        if (.not. node_exists(scene, node)) return
        associate (this => scenes(scene + 1)%nodes(node + 1))
            placement = compose([x, y, z], [rotation_x, rotation_y, rotation_z], [scale_x, scale_y, scale_z])
            world = matmul(placement, compose(this%position, this%rotation, this%scale))
            call decompose(world, node_values(1:3), node_values(4:6), node_values(7:9))
            forward = matmul(placement, [this%forward, 0.0_c_float])
            node_values(10:12) = normalize(forward(1:3))
            node_values(13:15) = this%bounds_center
            node_values(16:18) = this%bounds_half
            node_values(19:21) = this%light_color
            node_values(22) = this%light_intensity
            node_values(23) = this%light_range
            node_values(24) = real(this%light_kind, c_float)
            node_values(25) = this%camera_fov
            node_values(26) = this%camera_near
            node_values(27) = this%camera_far
            ! Mitte des Modells in der Welt: Nicht jedes Werkzeug legt den Ursprung eines Objekts dorthin, wo es steht.
            forward = matmul(world, [this%bounds_center, 1.0_c_float])
            node_values(28:30) = forward(1:3)
            node_values(31:32) = this%light_cone
        end associate
    end function api_scene_node_values

end module api_scenes
