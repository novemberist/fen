! Liest eine Modelldatei in ihre Beschreibung (Eckpunkte, Teile, Materialien), ohne etwas hochzuladen. Das darf auch
! ein Thread neben dem Hauptprogramm tun (prefetch.f90); eine Sperre sorgt dafür, dass immer nur einer liest.
module model_reader
    use, intrinsic :: iso_fortran_env, only: int64
    use :: gltf_loader, only: forget_gltf_file, held_gltf_text, held_gltf_document, load_gltf
    use :: json, only: json_document
    use :: model_source, only: source_model
    use :: model_map_rules, only: apply_map_rules, clear_map_rules, set_map_rule, set_side_rule, set_blend_rule, &
        share_map_rules, rule_generation
    use :: obj_loader, only: load_obj
    use :: project, only: share_dependency_paths
    use :: threads, only: mutex
    implicit none
    private

    public :: load_model_file, forget_model_files, share_model_reader, plain_model_path, model_path_level
    public :: read_scene_text, read_scene_document, hold_model_reader, release_model_reader
    public :: set_model_maps_rule, set_model_sides_rule, set_model_blend_rule, clear_model_file_rules

    character(len=*), parameter, public :: MESH_MARKER = "#mesh"
    ! Eine automatisch erzeugte Detailstufe heißt wie ihr feines Modell mit diesem Zusatz und ihrer Nummer
    ! ("datei.glb#mesh3@lod1"). Sie steht in keiner Datei: Es gibt sie nur über das Laden des feinen Modells.
    character(len=*), parameter, public :: LOD_MARKER = "@lod"

    ! So lange nach dem letzten Lesen bleibt die zuletzt gelesene Datei im Speicher der Lader (forget_model_files
    ! mit unused_for): Eine Welt, die aus einer großen Datei nachlädt, läse sie sonst bei jedem Kachelwechsel ganz
    ! neu (1,5 GB: eine halbe Sekunde im Hintergrund, und muss das Hauptprogramm in dieser Zeit selbst ein Modell
    ! lesen, wartet das Bild so lange). Der Preis ist der Hauptspeicher für die Datei während dieser Zeit.
    real, parameter, public :: KEEP_SECONDS = 20.0

    abstract interface
        subroutine scene_consumer(document, path, description, error)
            import :: json_document
            type(json_document), intent(in) :: document
            character(len=*), intent(in) :: path
            class(*), intent(inout) :: description
            character(len=:), allocatable, intent(out) :: error
        end subroutine scene_consumer
    end interface

    type(mutex), save :: reader_lock
    ! Wann zuletzt gelesen wurde (system_clock) und ob seit dem letzten Freigeben überhaupt.
    integer(int64), save :: last_read = 0
    logical, save :: holding = .false.

contains

    ! Ab jetzt lesen mehrere Threads: legt die Sperre an. Vorher kostet sie nichts.
    subroutine share_model_reader()
        call reader_lock%create()
        call share_map_rules()
        call share_dependency_paths()
    end subroutine share_model_reader

    ! Für Wege, die glTF ohne load_model_file deuten (gltf_images, Pflanzenvorlagen): Sie durchlaufen dieselben
    ! Aufrufstellen wie der Vorladethread unter reader_lock, deren Ergebnislängen gfortran statisch hält.
    ! Die Sperre ist rekursiv (SDL); vor share_model_reader tun beide nichts.
    subroutine hold_model_reader()
        call reader_lock%lock()
    end subroutine hold_model_reader

    subroutine release_model_reader()
        call reader_lock%unlock()
    end subroutine release_model_reader

    ! Gibt frei, was die Lader von der zuletzt gelesenen Datei im Speicher halten. Mit unused_for nur, wenn seit so
    ! vielen Sekunden nichts mehr gelesen wurde (für Aufrufe je Bild); ohne sofort (vor dem Neuladen geänderter
    ! Dateien: Dort muss wirklich neu gelesen werden).
    subroutine forget_model_files(unused_for)
        real, intent(in), optional :: unused_for

        integer(int64) :: now, rate

        call reader_lock%lock()
        if (present(unused_for)) then
            call system_clock(now, rate)
            if (.not. holding .or. real(now - last_read) < unused_for * real(rate)) then
                call reader_lock%unlock()
                return
            end if
        end if
        call forget_gltf_file()
        holding = .false.
        call reader_lock%unlock()
    end subroutine forget_model_files

    ! Die JSON-Beschreibung der glTF-Datei path für das Lesen einer Szene, über den Speicher der Lader: Die Modelle
    ! der Szene kommen danach aus derselben gelesenen Datei.
    subroutine read_scene_text(path, json_text, error)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: json_text, error

        call reader_lock%lock()
        call held_gltf_text(path, json_text, error)
        call system_clock(last_read)
        holding = .true.
        call reader_lock%unlock()
    end subroutine read_scene_text

    ! Liest und deutet die Szenenbeschreibung unter derselben Sperre wie die Modelle. consume erhält
    ! nur einen unveränderlichen Baum; nach der Rückkehr darf der Vorladethread die gehaltene Datei wechseln.
    ! consume darf nicht selbst einen Modellleser rufen (reader_lock ist nicht rekursiv).
    subroutine read_scene_document(path, description, consume, error)
        character(len=*), intent(in) :: path
        class(*), intent(inout) :: description
        procedure(scene_consumer) :: consume
        character(len=:), allocatable, intent(out) :: error

        type(json_document), pointer :: document

        call reader_lock%lock()
        call held_gltf_document(path, document, error)
        if (len(error) == 0) then
            call consume(document, path, description, error)
        else if (index(error, "JSON") == 1) then
            ! Derselbe Wortlaut wie bei parse_gltf_scene nach read_scene_text.
            error = "JSON: " // error
        end if
        call system_clock(last_read)
        holding = .true.
        call reader_lock%unlock()
    end subroutine read_scene_document

    ! Karten und Zweiseitigkeit je Material als Regel vor dem Laden (model_map_rules). Der Vorrat hat seine eigene
    ! kleine Sperre, nicht reader_lock (die hält der Vorladethread für ganze Dateien). Eine Änderung während eines
    ! Lesens erkennt der Bau am Stand rule_generation, der vor dem Lesen genommen wird.
    subroutine set_model_maps_rule(path, material, inherit, color, normal, surface, emission, packed)
        character(len=*), intent(in) :: path, material, color, normal, surface, emission
        logical, intent(in) :: inherit, packed

        call set_map_rule(path, material, inherit, color, normal, surface, emission, packed)
    end subroutine set_model_maps_rule

    subroutine set_model_sides_rule(path, material, inherit, both)
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit, both

        call set_side_rule(path, material, inherit, both)
    end subroutine set_model_sides_rule

    ! Mischart je Material als Regel vor dem Laden (Nummer 1..7 wie entity_blend_mode).
    subroutine set_model_blend_rule(path, material, inherit, mode)
        character(len=*), intent(in) :: path, material
        logical, intent(in) :: inherit
        integer, intent(in) :: mode

        call set_blend_rule(path, material, inherit, mode)
    end subroutine set_model_blend_rule

    subroutine clear_model_file_rules()
        call clear_map_rules()
    end subroutine clear_model_file_rules

    ! Die Stufe, die ein Modellname meint: 0 für das feine Modell, sonst die Zahl hinter dem Zusatz für Detailstufen.
    ! Der Zusatz gilt nur am Ende des Namens und nur mit einer Ziffer von 1 bis 9 dahinter.
    pure function model_path_level(path) result(level)
        character(len=*), intent(in) :: path
        integer :: level

        integer :: marker

        level = 0
        marker = index(path, LOD_MARKER, back=.true.)
        if (marker == 0) return
        if (marker + len(LOD_MARKER) /= len(path)) return
        level = index("123456789", path(len(path):len(path)))
    end function model_path_level

    ! Der Name des feinen Modells: path ohne den Zusatz für eine Detailstufe.
    pure function plain_model_path(path) result(plain)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: plain

        plain = path
        if (model_path_level(path) > 0) plain = path(:len(path) - len(LOD_MARKER) - 1)
    end function plain_model_path

    ! Wählt den Importer nach der Endung des Dateinamens: .obj, .glb oder .gltf. Der Name einer Detailstufe liest
    ! das feine Modell (der Zusatz wird vor der Nummer des Mesh abgetrennt).
    function load_model_file(full_path, parsed, error, full_materials, material_uvs, uv_programs, uv_attributes, &
                             raw_weights, program_attributes, keep_nodes, source_normals, clips_only) result(ok)
        character(len=*), intent(in) :: full_path
        logical, intent(in), optional :: full_materials, material_uvs, uv_programs, uv_attributes, raw_weights
        ! rohe Eckpunktattribute _MP_0.._MP_3 der Materialprogramme (nur glTF, nur mit uv_programs).
        logical, intent(in), optional :: program_attributes, keep_nodes, source_normals
        ! nur Gerüst, Abläufe und Ereignisse lesen (Ablaufquelle), kein Netz, keine Textur.
        logical, intent(in), optional :: clips_only
        type(source_model), intent(out) :: parsed
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        character(len=:), allocatable :: extension, file, path
        integer :: i, code, marker, mesh_index, status, generation

        ! Die Lader merken sich die zuletzt gelesene Datei; deshalb liest immer nur ein Thread.
        call reader_lock%lock()
        path = plain_model_path(full_path)
        generation = rule_generation(path)
        ! "datei.glb#mesh3" meint nur das Mesh 3 der Datei; so nennen Szenen ihre Modelle.
        file = path
        mesh_index = -1
        marker = index(path, MESH_MARKER, back=.true.)
        if (marker > 0) then
            read (path(marker + len(MESH_MARKER):), *, iostat=status) mesh_index
            if (status /= 0) mesh_index = -1
            file = path(:marker - 1)
        end if
        extension = file(index(file, ".", back=.true.) + 1:)
        do i = 1, len(extension)
            code = iachar(extension(i:i))
            if (code >= iachar("A") .and. code <= iachar("Z")) extension(i:i) = achar(code + 32)
        end do

        select case (extension)
        case ("obj")
            ok = load_obj(file, parsed, error)
        case ("glb", "gltf")
            if (mesh_index >= 0) then
                ok = load_gltf(file, parsed, error, only_mesh=mesh_index, full_materials=full_materials, &
                               material_uvs=material_uvs, uv_programs=uv_programs, uv_attributes=uv_attributes, &
                               raw_weights=raw_weights, program_attributes=program_attributes, &
                               keep_nodes=keep_nodes, source_normals=source_normals, clips_only=clips_only, &
                               rules_path=path)
            else
                ok = load_gltf(file, parsed, error, full_materials=full_materials, material_uvs=material_uvs, &
                               uv_programs=uv_programs, uv_attributes=uv_attributes, raw_weights=raw_weights, &
                               program_attributes=program_attributes, keep_nodes=keep_nodes, source_normals=source_normals, &
                               clips_only=clips_only, rules_path=path)
            end if
        case default
            ok = .false.
            error = "unbekanntes Format (unterstützt: .obj, .glb, .gltf)"
        end select
        ! Kartenregeln des Pfads (Material vor Modell), bevor jemand die Teile sieht; auch im Vorladethread. Der
        ! Stand ist der vor dem Deuten: Ändert sich eine Regel währenddessen, liest der Bau neu.
        if (ok) parsed%rule_generation = generation
        if (ok) then
            if (present(clips_only)) then
                if (.not. clips_only) call apply_map_rules(path, parsed)
            else
                call apply_map_rules(path, parsed)
            end if
        end if
        call system_clock(last_read)
        holding = .true.
        call reader_lock%unlock()
    end function load_model_file

end module model_reader
