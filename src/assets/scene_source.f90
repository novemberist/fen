! Szenen als reine Beschreibung: eine flache Liste von Knoten mit Lage in der Welt der Szene, einem Namen, frei
! benannten Eigenschaften und dem, was am Knoten hängt (ein Modell, ein Licht, eine Kamera oder nichts).
! Aus der Beschreibung macht ein Skript Entities; die Beschreibung selbst legt nichts an. Gelesen wird sie aus
! glTF-Dateien (Knotenbaum, "extras" als Eigenschaften, KHR_lights_punctual, Kameras). Eine andere Quelle kann
! dieselbe Beschreibung liefern.
module scene_source
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: animation, only: quaternion_matrix
    use :: model_reader, only: MESH_MARKER, read_scene_document
    use :: json, only: JSON_ARRAY, JSON_FALSE, JSON_NUMBER, JSON_OBJECT, JSON_STRING, JSON_TRUE, json_document
    use :: math3d, only: decompose, identity
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_GLTF
    implicit none
    private

    public :: scene_description, scene_node, scene_property, load_scene, parse_gltf_scene

    integer, parameter, public :: NODE_EMPTY = 0, NODE_MESH = 1, NODE_LIGHT = 2, NODE_CAMERA = 3
    integer, parameter, public :: LIGHT_POINT = 1, LIGHT_SUN = 2, LIGHT_SPOT = 3
    integer, parameter :: MAX_DEPTH = 64

    type :: scene_property
        character(len=:), allocatable :: key, value
    end type scene_property

    type :: scene_node
        character(len=:), allocatable :: name
        character(len=:), allocatable :: mesh_name     ! Name des Mesh in der Datei; leer ohne Mesh
        integer :: parent = 0                          ! Nummer des Elternknotens in der Liste (ab 1) oder 0
        integer :: kind = NODE_EMPTY
        ! Lage in der Welt der Szene, zerlegt wie bei Entities: Ort, Drehwinkel um x, y, z, Größe je Achse.
        real(c_float) :: position(3) = 0.0_c_float
        real(c_float) :: rotation(3) = 0.0_c_float
        real(c_float) :: scale(3) = 1.0_c_float
        ! Blickrichtung des Knotens (seine Achse -z) in der Welt; für Lichter und Kameras.
        real(c_float) :: forward(3) = [0.0_c_float, 0.0_c_float, -1.0_c_float]
        type(scene_property), allocatable :: properties(:)
        ! NODE_MESH: Name des Modells für den Modell-Cache und sein Quader um den Ursprung des Modells.
        character(len=:), allocatable :: model
        real(c_float) :: bounds_center(3) = 0.0_c_float
        real(c_float) :: bounds_half(3) = 0.0_c_float
        ! NODE_LIGHT: Farbe, Stärke in den Einheiten der Datei, Reichweite (0: keine Angabe).
        integer :: light_kind = LIGHT_POINT
        real(c_float) :: light_color(3) = 1.0_c_float
        real(c_float) :: light_intensity = 1.0_c_float
        real(c_float) :: light_range = 0.0_c_float
        ! Strahler: innerer und äußerer Kegelwinkel im Bogenmaß.
        real(c_float) :: light_cone(2) = [0.0_c_float, 0.7853982_c_float]
        ! NODE_CAMERA: senkrechter Öffnungswinkel im Bogenmaß und Sichtweite.
        real(c_float) :: camera_fov = 0.9_c_float
        real(c_float) :: camera_near = 0.1_c_float
        real(c_float) :: camera_far = 100.0_c_float
    end type scene_node

    type :: scene_description
        type(scene_node), allocatable :: nodes(:)      ! Eltern stehen vor ihren Kindern
    end type scene_description

contains

    ! Liest die Szene aus der Datei path (.glb oder .gltf). Bei Fehlern steht die Ursache in error.
    function load_scene(path, scene, error) result(ok)
        character(len=*), intent(in) :: path
        type(scene_description), intent(out) :: scene
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        ! Die Deutung geschieht vollständig unter reader_lock; Modelle und Vorladen dürfen danach
        ! denselben Baum benutzen oder die Datei wechseln. Die Beschreibung enthält nur eigene Werte.
        call read_scene_document(path, scene, consume_scene, error)
        ok = len(error) == 0

    end function load_scene

    ! Modulprozedur statt eingefangener lokaler Prozedur: Der Callback benötigt keinen ausführbaren
    ! Stack. Der Modellleser kennt die Szenentypen nicht und hält nur während dieses Aufrufs die Sperre.
    subroutine consume_scene(document, path, description, error)
        type(json_document), intent(in) :: document
        character(len=*), intent(in) :: path
        class(*), intent(inout) :: description
        character(len=:), allocatable, intent(out) :: error

        select type (description)
        type is (scene_description)
            call interpret_gltf_scene(document, path, description, error)
        class default
            error = "glTF: falscher Typ der Szenenbeschreibung"
        end select
    end subroutine consume_scene

    ! Macht aus der JSON-Beschreibung einer glTF-Datei die Liste der Knoten ihrer Szene. path ist der Name der
    ! Datei, aus dem die Namen der Modelle entstehen. Bewegungsabläufe und Häute der Datei bleiben unbeachtet.
    subroutine parse_gltf_scene(json_text, path, scene, error)
        character(len=*), intent(in) :: json_text, path
        type(scene_description), intent(out) :: scene
        character(len=:), allocatable, intent(out) :: error

        type(json_document) :: document

        call document%parse(json_text, error)
        if (len(error) > 0) then
            error = "JSON: " // error
            return
        end if
        call interpret_gltf_scene(document, path, scene, error)
    end subroutine parse_gltf_scene

    subroutine interpret_gltf_scene(document, path, scene, error)
        type(json_document), intent(in) :: document
        character(len=*), intent(in) :: path
        type(scene_description), intent(out) :: scene
        character(len=:), allocatable, intent(out) :: error

        type(scene_node), allocatable :: nodes(:)
        logical, allocatable :: is_child(:)
        ! Die Einträge der Listen nodes, meshes und accessors nach ihrer Nummer (ab 0).
        integer, allocatable :: node_ids(:), mesh_ids(:), accessor_ids(:)
        integer :: root, count, total, entry, child, i

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_GLTF)
        error = ""
        root = document%root()
        ! document%element zählt sich bei jedem Zugriff vom Anfang der Liste durch. Für jeden Knoten einer Welt mit
        ! zehntausenden Knoten und Accessoren gefragt, brauchte das Lesen der Beschreibung über eine halbe Minute;
        ! deshalb stehen die drei großen Listen hier einmal als Verzeichnis.
        call list_entries(document%member(root, "nodes"), node_ids)
        call list_entries(document%member(root, "meshes"), mesh_ids)
        call list_entries(document%member(root, "accessors"), accessor_ids)
        total = document%count(document%member(root, "nodes"))
        allocate (nodes(total))
        count = 0

        entry = document%element(document%member(root, "scenes"), document%integer_value(document%member(root, "scene"), 0))
        if (entry /= 0) then
            child = document%first(document%member(entry, "nodes"))
            do while (child /= 0 .and. len(error) == 0)
                call visit(document%integer_value(child, -1), identity(), 0, 0)
                child = document%next(child)
            end do
        else
            ! Ohne Szene gelten alle Knoten, die kein anderer Knoten als Kind nennt.
            allocate (is_child(0:max(0, total - 1)))
            is_child = .false.
            entry = document%first(document%member(root, "nodes"))
            do while (entry /= 0)
                child = document%first(document%member(entry, "children"))
                do while (child /= 0)
                    i = document%integer_value(child, -1)
                    if (i >= 0 .and. i < total) is_child(i) = .true.
                    child = document%next(child)
                end do
                entry = document%next(entry)
            end do
            do i = 0, total - 1
                if (len(error) > 0) exit
                if (.not. is_child(i)) call visit(i, identity(), 0, 0)
            end do
        end if
        if (len(error) > 0) return
        scene%nodes = nodes(:count)

    contains

        ! Die Einträge einer Liste der Reihe nach, ab 0; leer, wenn array keine Liste ist.
        subroutine list_entries(array, ids)
            integer, intent(in) :: array
            integer, allocatable, intent(out) :: ids(:)

            integer :: item, position

            if (document%kind(array) /= JSON_ARRAY) then
                allocate (ids(0:-1))
                return
            end if
            allocate (ids(0:document%count(array) - 1))
            item = document%first(array)
            position = 0
            do while (item /= 0 .and. position < size(ids))
                ids(position) = item
                position = position + 1
                item = document%next(item)
            end do
        end subroutine list_entries

        ! Der Eintrag mit der Nummer index (ab 0) aus einem solchen Verzeichnis; 0, wenn es ihn nicht gibt.
        pure function entry_of(ids, index) result(id)
            integer, intent(in) :: ids(0:), index
            integer :: id

            id = 0
            if (index >= 0 .and. index < size(ids)) id = ids(index)
        end function entry_of

        recursive subroutine visit(node_index, parent_matrix, parent_number, depth)
            integer, intent(in) :: node_index, parent_number, depth
            real(c_float), intent(in) :: parent_matrix(4, 4)

            real(c_float) :: world(4, 4)
            integer :: this, number, item
            character(len=16) :: text

            this = entry_of(node_ids, node_index)
            if (this == 0) then
                error = "glTF: Verweis auf einen Knoten, den es nicht gibt"
                return
            end if
            if (depth > MAX_DEPTH .or. count >= size(nodes)) then
                error = "glTF: Knoten hängen im Kreis oder mehrfach in der Szene"
                return
            end if
            world = matmul(parent_matrix, local_matrix(this))

            count = count + 1
            number = count
            associate (node => nodes(number))
                node%name = document%string(document%member(this, "name"))
                node%parent = parent_number
                call decompose(world, node%position, node%rotation, node%scale)
                node%forward = -world(1:3, 3) / max(norm2(world(1:3, 3)), tiny(1.0_c_float))
                call read_properties(document%member(this, "extras"), node%properties)

                if (document%member(this, "mesh") /= 0) then
                    node%kind = NODE_MESH
                    node%mesh_name = document%string(document%member( &
                        entry_of(mesh_ids, document%integer_value(document%member(this, "mesh"), -1)), "name"))
                    write (text, '(i0)') document%integer_value(document%member(this, "mesh"), -1)
                    node%model = path // MESH_MARKER // trim(text)
                    call mesh_bounds(entry_of(mesh_ids, document%integer_value(document%member(this, "mesh"), -1)), &
                                     node%bounds_center, node%bounds_half)
                else if (document%member(this, "camera") /= 0) then
                    node%kind = NODE_CAMERA
                    item = document%member(document%element(document%member(root, "cameras"), &
                                                            document%integer_value(document%member(this, "camera"), -1)), &
                                           "perspective")
                    node%camera_fov = real(document%number(document%member(item, "yfov"), 0.9_real64), c_float)
                    node%camera_near = real(document%number(document%member(item, "znear"), 0.1_real64), c_float)
                    node%camera_far = real(document%number(document%member(item, "zfar"), 100.0_real64), c_float)
                else
                    item = document%member(document%member(document%member(this, "extensions"), "KHR_lights_punctual"), "light")
                    if (item /= 0) call read_light(document%integer_value(item, -1), node)
                end if
            end associate

            item = document%first(document%member(this, "children"))
            do while (item /= 0 .and. len(error) == 0)
                call visit(document%integer_value(item, -1), world, number, depth + 1)
                item = document%next(item)
            end do
        end subroutine visit

        ! Matrix eines Knotens relativ zu seinen Eltern: als Matrix angegeben oder aus Verschiebung, Drehung
        ! (Quaternion) und Skalierung.
        function local_matrix(this) result(m)
            integer, intent(in) :: this
            real(c_float) :: m(4, 4)

            real(c_float) :: values(16), t(3), q(4), s(3)

            if (document%count(document%member(this, "matrix")) == 16) then
                call read_numbers(document%member(this, "matrix"), values)
                m = reshape(values, [4, 4])
                return
            end if
            t = 0.0_c_float
            q = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            s = 1.0_c_float
            if (document%count(document%member(this, "translation")) == 3) call read_numbers(document%member(this, "translation"), t)
            if (document%count(document%member(this, "rotation")) == 4) call read_numbers(document%member(this, "rotation"), q)
            if (document%count(document%member(this, "scale")) == 3) call read_numbers(document%member(this, "scale"), s)
            m = quaternion_matrix(q)
            m(1:3, 1) = m(1:3, 1) * s(1)
            m(1:3, 2) = m(1:3, 2) * s(2)
            m(1:3, 3) = m(1:3, 3) * s(3)
            m(1:3, 4) = t
        end function local_matrix

        subroutine read_numbers(array, values)
            integer, intent(in) :: array
            real(c_float), intent(inout) :: values(:)

            integer :: item, position

            item = document%first(array)
            position = 0
            do while (item /= 0 .and. position < size(values))
                position = position + 1
                values(position) = real(document%number(item, 0.0_real64), c_float)
                item = document%next(item)
            end do
        end subroutine read_numbers

        ! Die Einträge von "extras" als Paare aus Schlüssel und Text: Zeichenketten unverändert, Zahlen ausgeschrieben,
        ! Wahrheitswerte als true und false. Verschachteltes entfällt.
        subroutine read_properties(extras, properties)
            integer, intent(in) :: extras
            type(scene_property), allocatable, intent(out) :: properties(:)

            character(len=32) :: text
            integer :: item, used

            allocate (properties(document%count(extras)))
            used = 0
            if (document%kind(extras) /= JSON_OBJECT) return
            item = document%first(extras)
            do while (item /= 0)
                select case (document%kind(item))
                case (JSON_STRING)
                    used = used + 1
                    properties(used)%value = document%string(item)
                case (JSON_NUMBER)
                    used = used + 1
                    write (text, '(g0.7)') document%number(item, 0.0_real64)
                    properties(used)%value = trim(adjustl(text))
                case (JSON_TRUE, JSON_FALSE)
                    used = used + 1
                    properties(used)%value = merge("true ", "false", document%kind(item) == JSON_TRUE)
                    properties(used)%value = trim(properties(used)%value)
                case default
                    item = document%next(item)
                    cycle
                end select
                properties(used)%key = document%key(item)
                item = document%next(item)
            end do
            properties = properties(:used)
        end subroutine read_properties

        ! Quader um alle Eckpunkte eines Mesh, aus den Angaben "min" und "max" seiner Positionen (die glTF vorschreibt).
        subroutine mesh_bounds(mesh, center, half)
            integer, intent(in) :: mesh
            real(c_float), intent(out) :: center(3), half(3)

            real(c_float) :: lowest(3), highest(3), low(3), high(3)
            integer :: primitive, accessor
            logical :: any_found

            lowest = huge(1.0_c_float)
            highest = -huge(1.0_c_float)
            any_found = .false.
            primitive = document%first(document%member(mesh, "primitives"))
            do while (primitive /= 0)
                accessor = entry_of(accessor_ids, &
                    document%integer_value(document%member(document%member(primitive, "attributes"), "POSITION"), -1))
                if (document%count(document%member(accessor, "min")) == 3 .and. &
                    document%count(document%member(accessor, "max")) == 3) then
                    call read_numbers(document%member(accessor, "min"), low)
                    call read_numbers(document%member(accessor, "max"), high)
                    lowest = min(lowest, low)
                    highest = max(highest, high)
                    any_found = .true.
                end if
                primitive = document%next(primitive)
            end do
            center = 0.0_c_float
            half = 0.0_c_float
            if (.not. any_found) return
            center = 0.5_c_float * (lowest + highest)
            half = 0.5_c_float * (highest - lowest)
        end subroutine mesh_bounds

        subroutine read_light(light_index, node)
            integer, intent(in) :: light_index
            type(scene_node), intent(inout) :: node

            integer :: light
            character(len=:), allocatable :: kind

            light = document%element(document%member(document%member(document%member(root, "extensions"), &
                                                                     "KHR_lights_punctual"), "lights"), light_index)
            if (light == 0) return
            node%kind = NODE_LIGHT
            kind = document%string(document%member(light, "type"))
            node%light_kind = LIGHT_POINT
            if (kind == "directional") node%light_kind = LIGHT_SUN
            if (kind == "spot") node%light_kind = LIGHT_SPOT
            if (document%count(document%member(light, "color")) == 3) call read_numbers(document%member(light, "color"), node%light_color)
            node%light_intensity = real(document%number(document%member(light, "intensity"), 1.0_real64), c_float)
            node%light_range = real(document%number(document%member(light, "range"), 0.0_real64), c_float)
            node%light_cone(1) = real(document%number(document%member(document%member(light, "spot"), "innerConeAngle"), &
                                                      0.0_real64), c_float)
            node%light_cone(2) = real(document%number(document%member(document%member(light, "spot"), "outerConeAngle"), &
                                                      0.7853982_real64), c_float)
        end subroutine read_light

    end subroutine interpret_gltf_scene

end module scene_source
