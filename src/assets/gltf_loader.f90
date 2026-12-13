! Liest Modelle im Format glTF 2.0: binär (.glb) oder als JSON mit ausgelagerten Puffern und Bildern (.gltf).
! Unterstützt: Szenen mit verschachtelten Knoten (Matrix oder Verschiebung/Drehung/Skalierung), Dreiecksnetze mit
! Positionen, Normalen und einem Satz Texturkoordinaten (als Gleitkommazahl oder normierte Ganzzahl), Indizes mit
! 8, 16 oder 32 Bit oder ohne Indizes, Materialien mit Grundfarbe, Farbtextur, Normalenkarte und Karte für Rauheit
! und Metall (als Datei, im Binärabschnitt oder als data:-URI) und Alpha-Modus. Puffer auch als data:-URI.
! Hat die Datei keine Bewegungsabläufe, werden die Transformationen der Knoten beim Laden in die Eckpunkte
! eingerechnet; das Modell ist danach starr. Hat sie welche, bleiben die Knoten als Gerüst erhalten, und die
! Abläufe für Verschiebung, Drehung und Skalierung der Knoten werden mitgelesen; ebenso Häute (skins) mit bis zu
! vier Gelenken je Eckpunkt.
! Nicht unterstützt: Morph-Targets, Kameras, Lichter, andere Primitive als Dreieckslisten (sie werden mit Hinweis
! übersprungen), dünn besetzte Accessoren (Fehler), Erweiterungen außer den Materialien unten, weitere Texturarten.
! Eine Datei ohne Dreiecke (nur Gerüst und Abläufe, nur Knoten oder ganz leer) ergibt ein Modell ohne Teile.
! Kaputte Dateien ergeben einen Fehler mit Ursache, nie ein Modell mit Indizes oder Teilen außerhalb seiner
! Eckpunkte; Verweise auf Materialien und Bilder, die es nicht gibt, ergeben das Grundmaterial und keine Textur.
! glTF hat dieselben Konventionen wie die Engine: rechtshändig, y oben, Dreiecke gegen den Uhrzeigersinn,
! Texturkoordinaten mit Ursprung links oben.
module gltf_loader
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: gltf_file, only: decode_data_uri, gltf_content, list_entries, read_gltf_file
    use :: project, only: asset_dependency_path, asset_source_directory
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: json
    use :: height_import, only: read_height_extras
    use :: animation, only: NODE_NAME_LENGTH, PROPERTY_LENGTH, PATH_ROTATION, PATH_SCALE, PATH_TRANSLATION, PATH_WEIGHTS, add_event, channel, &
        clip, quaternion_matrix, rig, skin
    use :: math3d, only: identity, normalize, scaling, translation
    use :: meshes, only: FLOATS_PER_VERTEX, MAX_MORPHS, compute_normals, mesh_data
    use :: model_source, only: ALPHA_BLEND, ALPHA_MASK, ALPHA_OPAQUE, ENVIRONMENT_ADD, ENVIRONMENT_DOUBLE, source_model, &
        source_part, UV_INPUT_UV0, UV_INPUT_UV1, UV_INPUT_UV2, UV_INPUT_COLOR, UV_INPUT_NORMAL
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_ANIMATION, LOAD_TIME_BUFFERS
    use :: files, only: file_time
    use :: model_map_rules, only: side_wish
    implicit none
    private

    public :: load_gltf, parse_gltf, read_gltf_file, forget_gltf_file, held_gltf_text, held_gltf_document, gltf_specular_notes

    integer, parameter :: MODE_TRIANGLES = 4
    ! Materialkarten mit eigener UV-Wahl, in dieser Folge paarweise in mesh_data%map_uvs.
    integer, parameter :: MAP_BASE = 1, MAP_NORMAL = 2, MAP_SURFACE = 3, MAP_SPECULAR = 4, MAP_SPECULAR_COLOR = 5, &
                          MAP_EMISSIVE = 6, MAP_KINDS = 6
    character(len=*), parameter :: MAP_NAMES(MAP_KINDS) = [character(len=18) :: "Farbkarte", "Normalenkarte", &
        "Oberflächenkarte", "Glanzstärkekarte", "Glanzfarbkarte", "Emissionskarte"]
    integer, parameter :: MAX_NODE_DEPTH = 64

    ! Die zuletzt zerlegte JSON-Beschreibung und ihr Text (siehe parse_gltf).
    type(json_document), save, target :: kept_document
    character(len=:), allocatable, save :: kept_text
    ! Die zuletzt gelesene Datei: Pfad, Größe, JSON-Beschreibung und Binärabschnitt (siehe load_gltf).
    character(len=:), allocatable, save :: kept_path, kept_json
    integer(c_int8_t), allocatable, save, target :: kept_binary(:)
    integer(int64), save :: kept_size = -1, kept_time = -1
    ! Dateiweg: Dokument und Puffer gelten bis zum Pfad-/Größenwechsel oder expliziten Vergessen.
    ! Direkte parse_gltf-Aufrufe halten ihre Binärdaten nur für die Dauer des Aufrufs.
    logical, save :: file_document_ready = .false.
    type(gltf_content), save, target :: kept_content
    ! Zähler der Warnungen zu Glanzkarten; unterstützte Glanzkarten lösen keine Warnung aus.
    integer, save :: specular_notes = 0
    ! Verzeichnisse der Accessoren und bufferViews der zuletzt zerlegten Beschreibung (gltf_file: list_entries).
    integer, allocatable, save, target :: kept_accessor_ids(:), kept_view_ids(:)

contains

    ! Lädt die Datei path (.glb oder .gltf). Bei Fehlern steht die Ursache in error. Mit only_mesh entsteht das
    ! Modell nur aus dem Mesh mit dieser Nummer (ab 0), ohne die Transformation eines Knotens: So werden die Meshes
    ! einer Szenendatei zu einzelnen Modellen, die sich mehrere Knoten teilen.
    function load_gltf(path, model, error, only_mesh, full_materials, material_uvs, uv_programs, uv_attributes, &
                       raw_weights, program_attributes, keep_nodes, source_normals, clips_only, rules_path) result(ok)
        character(len=*), intent(in) :: path
        type(source_model), intent(out) :: model
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: only_mesh
        logical, intent(in), optional :: full_materials, material_uvs, uv_programs, uv_attributes, raw_weights
        logical, intent(in), optional :: program_attributes, keep_nodes, source_normals
        ! Nur Gerüst, Abläufe und Ereignisse lesen (Ablaufquelle einer Animationsbibliothek), kein Netz, keine
        ! Textur. Das Modell hat dann keine Teile; der Aufrufer nimmt das Gerüst.
        logical, intent(in), optional :: clips_only
        ! Modellpfad, unter dem Regeln set-model-two-sided stehen (model_map_rules); ohne ihn entscheidet die Datei.
        character(len=*), intent(in), optional :: rules_path
        logical :: ok

        character(len=:), allocatable :: directory

        logical :: engine_assets_only

        directory = asset_source_directory(path, engine_assets_only)
        call keep_file(path, error)
        if (len(error) == 0) call keep_document(error)
        if (len(error) == 0) then
            if (kept_document%kind(kept_document%root()) /= JSON_OBJECT) error = "glTF: Dokument ist kein JSON-Objekt"
        end if
        if (len(error) == 0) then
            if (.not. allocated(kept_content%buffers)) then
                call kept_content%load_buffers(kept_binary, directory, error, engine_assets_only)
                ! Ein fehlgeschlagener Pufferaufbau darf beim nächsten Versuch nicht als fertig gelten.
                if (len(error) > 0) deallocate (kept_content%buffers)
            end if
        end if
        if (len(error) == 0) call interpret_gltf(kept_content, directory, path, model, error, .true., only_mesh, &
                                                 full_materials, material_uvs, uv_programs, uv_attributes, raw_weights, &
                                                 program_attributes, keep_nodes, source_normals, clips_only, engine_assets_only, &
                                                 rules_path)
        ok = len(error) == 0
    end function load_gltf

    ! Sorgt dafür, dass die Datei path im Speicher liegt (kept_json, kept_binary). Szenen nennen jedes ihrer Meshes
    ! als eigenes Modell: Dieselbe Datei wird dann hundert- oder tausendfach verlangt. Die zuletzt gelesene bleibt
    ! deshalb im Speicher und gilt weiter, solange Pfad, Größe und Zeitstempel gleich sind; forget_gltf_file gibt sie frei (wenn
    ! eine Weile nichts mehr daraus gelesen wurde und bevor geänderte Dateien neu gelesen werden).
    subroutine keep_file(path, error)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error

        integer(int64) :: file_size, time
        integer :: status

        time = file_time(path)
        inquire (file=path, size=file_size, iostat=status)
        if (status /= 0) file_size = -1
        error = ""
        if (.not. allocated(kept_path)) kept_path = ""
        ! Der Vorrat gilt nur, wenn wirklich eine Datei gelesen wurde. Beim ersten Aufruf mit leerem Pfad steht
        ! kept_path schon auf "", kept_json ist aber nicht angelegt; ohne diese Prüfung ginge der leere Pfad als
        ! Treffer durch und keep_document reichte ein nicht angelegtes Feld weiter (Laufzeitabbruch).
        if (.not. allocated(kept_json) .or. kept_path /= path .or. len(kept_path) /= len(path) .or. &
            file_size < 0 .or. kept_size /= file_size .or. &
            kept_time /= time) then
            call forget_gltf_file()
            call read_gltf_file(path, kept_json, kept_binary, error)
            if (len(error) == 0) then
                kept_path = path
                kept_size = file_size
                kept_time = time
            end if
        end if
    end subroutine keep_file

    ! Die JSON-Beschreibung der Datei path, aus dem Speicher der Lader: Wer danach Modelle aus derselben Datei lädt
    ! (eine Szene ihre Meshes), liest sie nicht ein zweites Mal. Bei Fehlern steht die Ursache in error.
    subroutine held_gltf_text(path, json_text, error)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: json_text, error

        call keep_file(path, error)
        if (len(error) == 0) then
            json_text = kept_json
        else
            json_text = ""
        end if
    end subroutine held_gltf_text

    ! Nur unter reader_lock benutzen: Der Szenenleser deutet das unveränderliche Dokument vollständig,
    ! bevor die Sperre fällt. Es verlässt weder ein Zeiger noch ein Dokumentabzug den gesperrten Aufruf.
    subroutine held_gltf_document(path, document, error)
        character(len=*), intent(in) :: path
        type(json_document), pointer, intent(out) :: document
        character(len=:), allocatable, intent(out) :: error

        nullify (document)
        call keep_file(path, error)
        if (len(error) == 0) call keep_document(error)
        if (len(error) == 0) document => kept_document
    end subroutine held_gltf_document

    subroutine keep_document(error)
        character(len=:), allocatable, intent(out) :: error

        error = ""
        if (file_document_ready) return
        call prepare_document(kept_json, error)
        if (len(error) /= 0) return
        kept_content%document => kept_document
        kept_content%root = kept_document%root()
        kept_content%accessor_ids => kept_accessor_ids
        kept_content%view_ids => kept_view_ids
        file_document_ready = .true.
    end subroutine keep_document

    ! Gemeinsamer Baum für Dateiweg und direkte Parserprüfungen; Puffer gehören immer zur Datei,
    ! nie allein zum JSON-Text (derselbe Text kann andere Binärdaten oder ein anderes Verzeichnis haben).
    subroutine prepare_document(json_text, error)
        character(len=*), intent(in) :: json_text
        character(len=:), allocatable, intent(out) :: error

        error = ""
        if (allocated(kept_text)) then
            if (len(kept_text) == len(json_text)) then
                if (kept_text == json_text) return
            end if
        end if
        file_document_ready = .false.
        if (allocated(kept_content%buffers)) deallocate (kept_content%buffers)
        if (allocated(kept_text)) deallocate (kept_text)
        if (allocated(kept_accessor_ids)) deallocate (kept_accessor_ids)
        if (allocated(kept_view_ids)) deallocate (kept_view_ids)
        call kept_document%parse(json_text, error)
        if (len(error) > 0) return
        kept_text = json_text
        call list_entries(kept_document, kept_document%member(kept_document%root(), "accessors"), kept_accessor_ids)
        call list_entries(kept_document, kept_document%member(kept_document%root(), "bufferViews"), kept_view_ids)
    end subroutine prepare_document

    ! Gibt die im Speicher gehaltene Datei frei (siehe load_gltf).
    subroutine forget_gltf_file()
        file_document_ready = .false.
        if (allocated(kept_content%buffers)) deallocate (kept_content%buffers)
        kept_content = gltf_content()
        kept_document = json_document()
        if (allocated(kept_text)) deallocate (kept_text)
        if (allocated(kept_accessor_ids)) deallocate (kept_accessor_ids)
        if (allocated(kept_view_ids)) deallocate (kept_view_ids)
        if (allocated(kept_path)) kept_path = ""
        if (allocated(kept_json)) deallocate (kept_json)
        if (allocated(kept_binary)) deallocate (kept_binary)
        kept_size = -1
        kept_time = -1
    end subroutine forget_gltf_file

    ! Warnungszahl für ignorierte Glanzkarten; null, weil Glanzkarten unterstützt werden.
    function gltf_specular_notes() result(count)
        integer :: count

        count = specular_notes
    end function gltf_specular_notes

    ! Wandelt die JSON-Beschreibung eines glTF-Modells in ein Dreiecksnetz mit Teilen.
    ! binary: Inhalt des Binärabschnitts einer GLB-Datei (Länge 0, wenn es keinen gibt).
    ! directory: Verzeichnis für ausgelagerte Puffer und Bilder, mit Schrägstrich am Ende oder leer.
    ! source_name: eindeutiger Name des Modells, aus dem die Namen eingebetteter Bilder gebildet werden.
    subroutine parse_gltf(json_text, binary, directory, source_name, model, error, only_mesh, full_materials, &
                          material_uvs, uv_programs, uv_attributes, raw_weights, program_attributes, keep_nodes, source_normals, &
                          clips_only)
        character(len=*), intent(in) :: json_text, directory, source_name
        integer(c_int8_t), intent(in), target :: binary(:)
        type(source_model), intent(out) :: model
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: only_mesh
        logical, intent(in), optional :: full_materials, material_uvs, uv_programs, uv_attributes, raw_weights
        logical, intent(in), optional :: program_attributes, keep_nodes, source_normals, clips_only

        type(gltf_content), target :: content

        ! Der direkte Parser darf die Binärdaten nicht über diesen Aufruf hinaus festhalten.
        call prepare_document(json_text, error)
        if (len(error) > 0) return
        content%document => kept_document
        content%root = kept_document%root()
        if (kept_document%kind(content%root) /= JSON_OBJECT) then
            error = "glTF: Dokument ist kein JSON-Objekt"
            return
        end if
        content%accessor_ids => kept_accessor_ids
        content%view_ids => kept_view_ids
        call content%load_buffers(binary, directory, error)
        if (len(error) > 0) return
        call interpret_gltf(content, directory, source_name, model, error, .false., only_mesh, full_materials, material_uvs, &
                            uv_programs, uv_attributes, raw_weights, program_attributes, keep_nodes, source_normals, &
                            clips_only)
    end subroutine parse_gltf

    ! material_uvs (Vorgabe aus): Jede Materialkarte nimmt ihre UV-Lage aus textureInfo.texCoord und ihre feste
    ! Transformation aus KHR_texture_transform; siehe map_choices.
    ! uv_programs (Vorgabe aus): Eingaben der UV-Programme nach mesh_data%program_inputs: TEXCOORD_1 und
    ! TEXCOORD_2 roh, mit uv_attributes dazu _UV_COLOR (vier Werte) und _UV_NORMAL (drei Werte) unverändert; je Teil,
    ! was davon vorhanden ist (source_part%uv_present) und welche Karten nach material_uvs eine eigene Wahl treffen
    ! (map_custom).
    ! program_attributes (nur mit uv_programs): die rohen Attribute _MP_0.._MP_3 (je vier endliche Floats) unverändert
    ! nach mesh_data%program_attributes (Rückseiten gleich, nicht von Haut oder Morph bewegt; fehlende null), je Teil
    ! source_part%attribute_present (Bit k für _MP_k).
    ! raw_weights (Vorgabe aus): Hautgewichte aus dem eigenen Attribut _WEIGHTS_RAW_0 (Float-VEC4)
    ! unverändert, ohne Division durch ihre Summe; WEIGHTS_0 bleibt dann ungelesen. Fehlt das Attribut an einem
    ! Primitiv mit Haut und JOINTS_0 oder ist ein Gewicht negativ, nicht endlich oder die Summe nicht positiv, wird
    ! das Modell abgewiesen.
    ! keep_nodes: auch statische Knoten behalten; only_mesh bleibt absichtlich ohne Gerüst.
    ! source_normals: NORMAL tatsächlich gehäuteter Primitive endlich und bitgenau übernehmen.
    ! Fehlende Quellnormalen sind mit dieser Wahl ein Fehler; starre Primitive bleiben auf dem gewöhnlichen Weg.
    subroutine interpret_gltf(content, directory, source_name, model, error, verify_files, only_mesh, full_materials, material_uvs, &
                              uv_programs, uv_attributes, raw_weights, program_attributes, keep_nodes, source_normals, &
                              clips_only, engine_assets_only, rules_path)
        type(gltf_content), intent(in) :: content
        character(len=*), intent(in) :: directory, source_name
        type(source_model), intent(out) :: model
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: only_mesh
        logical, intent(in), optional :: full_materials, material_uvs, uv_programs, uv_attributes, raw_weights
        logical, intent(in), optional :: program_attributes, keep_nodes, source_normals, clips_only
        logical, intent(in), optional :: engine_assets_only
        character(len=*), intent(in), optional :: rules_path
        logical, intent(in) :: verify_files

        type(json_document), pointer :: document
        type(source_part), allocatable :: parts(:)
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        logical, allocatable :: is_child(:)
        integer :: root, vertex_count, index_count, part_count, scene, node, i
        ! Für bewegte Modelle: das Gerüst im Aufbau. node_number führt von der Knotennummer der Datei zur Nummer im
        ! Gerüst (0: nicht Teil der Szene); current_node ist der Knoten, dessen Teile gerade entstehen.
        logical :: rigged
        integer, allocatable :: rig_parent(:), node_number(:)
        ! Ohne Gerüst: welche Knoten der statische Weg schon besucht hat. Ein Knoten darf nur einmal in der Szene
        ! stehen; sonst vervielfachte sich sein Netz mit jedem Besuch (Kinder [i+1, i+1] verdoppeln es je Ebene).
        logical, allocatable :: node_visited(:)
        integer, allocatable :: node_ids(:)
        character(len=NODE_NAME_LENGTH), allocatable :: rig_names(:)
        integer, allocatable :: rig_billboard(:)
        logical, allocatable :: rig_hidden(:)
        character(len=PROPERTY_LENGTH), allocatable :: rig_properties(:)
        real(c_float), allocatable :: rig_translation(:, :), rig_rotation(:, :), rig_scale(:, :)
        integer :: rig_count, current_node, node_total
        ! Haut des Knotens, dessen Teile gerade entstehen (ab 1, 0: keine), die des gerade gelesenen Primitivs, und
        ! Gelenke und Gewichte aller Eckpunkte (nur angelegt, wenn die Datei Häute hat).
        integer :: current_skin, primitive_skin
        ! Eckpunktfarben und Verformungen (Morph-Targets) aller bisherigen Eckpunkte; erst angelegt, wenn ein
        ! Primitiv welche mitbringt. morph_count ist die größte Zahl von Verformungen eines Primitivs.
        real(c_float), allocatable :: color_values(:, :), morph_values(:, :, :), morph_rest(:)
        ! Zweite Texturkoordinaten (für Lichtkarten) aller bisherigen Eckpunkte; erst angelegt, wenn sie gebraucht werden.
        real(c_float), allocatable :: second_values(:, :)
        character(len=NODE_NAME_LENGTH), allocatable :: morph_names(:)
        integer :: morph_count
        logical :: morphing, use_full_materials, tangent_noted, use_material_uvs, use_uv_programs, use_uv_attributes
        logical :: use_raw_weights, use_program_attributes, use_keep_nodes, use_source_normals, use_clips_only
        ! Je Eckpunkt _MP_0.._MP_3 hintereinander (16 Zahlen); erst angelegt, wenn ein Primitiv eines mitbringt.
        real(c_float), allocatable :: attribute_values(:, :)
        ! Je Eckpunkt TEXCOORD_1, TEXCOORD_2 (roh), _UV_COLOR und _UV_NORMAL (w = 0); fehlende Werte sind null.
        real(c_float), allocatable :: program_values(:, :)
        ! Je Eckpunkt die transformierten Texturkoordinaten der Materialkarten; erst angelegt, wenn ein Teil eine
        ! andere Wahl als UV0 ohne Transformation trifft.
        real(c_float), allocatable :: map_values(:, :)
        real(c_float), allocatable :: tangent_values(:, :), tangent_deltas(:, :, :)
        real(c_float), allocatable :: skin_values(:, :)

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_BUFFERS)
        document => content%document
        root = content%root
        error = ""
        if (document%kind(root) /= JSON_OBJECT) then
            error = "glTF: Dokument ist kein JSON-Objekt"
            return
        end if

        node_total = document%count(document%member(root, "nodes"))
        use_clips_only = .false.
        if (present(clips_only)) use_clips_only = clips_only
        if (use_clips_only) then
            if (document%count(document%member(root, "animations")) == 0) then
                error = "glTF: Ablaufquelle ohne Abläufe"
                return
            end if
        end if
        ! Verformungen brauchen Gewichte je Exemplar und damit ein Gerüst, auch wenn sich sonst nichts bewegt.
        ! Für ein einzelnes Mesh einer Szene (only_mesh) gibt es kein Gerüst; die Fragen darunter gehen über alle
        ! Meshes und Knoten der Datei und bleiben dann aus (in einer großen Welt je Modell sonst Millisekunden).
        morphing = .false.
        if (node_total > 0 .and. .not. present(only_mesh) .and. .not. use_clips_only) morphing = has_morph_targets()
        use_full_materials = .false.
        if (present(full_materials)) use_full_materials = full_materials
        use_material_uvs = .false.
        if (present(material_uvs)) use_material_uvs = material_uvs
        use_uv_programs = .false.
        if (present(uv_programs)) use_uv_programs = uv_programs
        use_uv_attributes = .false.
        if (present(uv_attributes)) use_uv_attributes = uv_attributes .and. use_uv_programs
        use_raw_weights = .false.
        if (present(raw_weights)) use_raw_weights = raw_weights
        use_program_attributes = .false.
        if (present(program_attributes)) use_program_attributes = program_attributes .and. use_uv_programs
        use_keep_nodes = .false.
        if (present(keep_nodes)) use_keep_nodes = keep_nodes
        use_source_normals = .false.
        if (present(source_normals)) use_source_normals = source_normals
        tangent_noted = .false.
        morph_count = 0
        ! Auch ein Knoten, der sich der Kamera zudreht (Eigenschaft billboard), braucht das Gerüst: Nur dort haben
        ! die Teile eines Modells noch eigene Lagen. Ebenso einer, der sich ausblenden lassen soll (Eigenschaft
        ! hidden, gleich mit welchem Wert).
        rigged = .false.
        if (node_total > 0 .and. .not. present(only_mesh)) then
            rigged = document%count(document%member(root, "animations")) > 0 &
                     .or. document%count(document%member(root, "skins")) > 0 .or. morphing .or. has_billboard_nodes() &
                     .or. has_limb_nodes() .or. has_hidden_nodes() .or. has_grip_nodes() .or. use_keep_nodes
        end if
        if (.not. present(only_mesh)) then
            call list_entries(document, document%member(root, "nodes"), node_ids)
            if (node_total > 0) then
                allocate (node_visited(0:node_total - 1))
                node_visited = .false.
            end if
        end if
        if (rigged) then
            allocate (rig_parent(node_total), node_number(0:max(0, node_total - 1)), rig_names(node_total))
            allocate (rig_billboard(node_total), rig_properties(node_total), rig_hidden(node_total))
            rig_hidden = .false.
            rig_billboard = 0
            allocate (rig_translation(3, node_total), rig_rotation(4, node_total), rig_scale(3, node_total))
            node_number = 0
        end if
        rig_count = 0
        current_node = 0
        current_skin = 0
        primitive_skin = 0

        if (present(only_mesh)) then
            ! Einzelne Szenenmeshes beginnen ohne Netzvorrat: Das erste geprüfte Primitiv reserviert
            ! genau seine Accessor-Größen einschließlich der zweiten Seite.
            allocate (vertices(FLOATS_PER_VERTEX, 0), indices(0))
            node = document%element(document%member(root, "meshes"), only_mesh)
            allocate (parts(max(1, document%count(document%member(node, "primitives")))))
        else
            allocate (vertices(FLOATS_PER_VERTEX, 1024), indices(1024), parts(8))
        end if
        if (rigged .and. document%count(document%member(root, "skins")) > 0) then
            allocate (skin_values(8, 1024))
            skin_values = 0.0_c_float
        end if
        vertex_count = 0
        index_count = 0
        part_count = 0

        scene = document%element(document%member(root, "scenes"), document%integer_value(document%member(root, "scene"), 0))
        if (present(only_mesh)) then
            node = document%element(document%member(root, "meshes"), only_mesh)
            if (node == 0) then
                call fail("Mesh mit dieser Nummer gibt es nicht")
            else
                i = document%first(document%member(node, "primitives"))
                do while (i /= 0 .and. len(error) == 0)
                    call add_primitive(i, identity(), .false.)
                    i = document%next(i)
                end do
            end if
        else if (scene /= 0) then
            node = document%first(document%member(scene, "nodes"))
            do while (node /= 0 .and. len(error) == 0)
                call visit_node(document%integer_value(node, -1), identity(), 0, 0, .false.)
                node = document%next(node)
            end do
        else
            ! Ohne Szene gelten alle Knoten, die kein anderer Knoten als Kind nennt.
            allocate (is_child(0:max(0, document%count(document%member(root, "nodes")) - 1)))
            is_child = .false.
            node = document%first(document%member(root, "nodes"))
            do while (node /= 0)
                i = document%first(document%member(node, "children"))
                do while (i /= 0)
                    if (document%integer_value(i, -1) >= 0 .and. document%integer_value(i, -1) <= ubound(is_child, 1)) then
                        is_child(document%integer_value(i, -1)) = .true.
                    end if
                    i = document%next(i)
                end do
                node = document%next(node)
            end do
            do i = 0, document%count(document%member(root, "nodes")) - 1
                if (len(error) > 0) exit
                if (.not. is_child(i)) call visit_node(i, identity(), 0, 0, .false.)
            end do
        end if
        if (len(error) > 0) return

        ! Eine Datei ohne Dreiecke ist ein gültiges Modell ohne Teile (wie eine leere Szene in Godot): etwa eine
        ! Animationsbibliothek nur mit Gerüst und Abläufen. Übersprungene Primitive meldet add_primitive selbst.
        model%mesh%vertices = vertices(:, :vertex_count)
        model%mesh%indices = indices(:index_count)
        if (allocated(color_values)) model%mesh%colors = color_values(:, :vertex_count)
        if (allocated(second_values)) model%mesh%second_uv = second_values(:, :vertex_count)
        if (allocated(tangent_values)) model%mesh%tangents = tangent_values(:, :vertex_count)
        if (allocated(map_values)) model%mesh%map_uvs = map_values(:, :vertex_count)
        if (allocated(program_values)) model%mesh%program_inputs = program_values(:, :vertex_count)
        if (allocated(attribute_values)) model%mesh%program_attributes = attribute_values(:, :vertex_count)
        if (allocated(tangent_deltas)) model%mesh%tangent_morphs = tangent_deltas(:, :vertex_count, :morph_count)
        if (allocated(morph_values) .and. morph_count > 0) model%mesh%morphs = morph_values(:, :vertex_count, :morph_count)
        model%parts = parts(:part_count)
        ! Nennt die Szene keinen Knoten, gibt es kein Gerüst (ohne Dreiecke erst jetzt erreichbar); eine Ablaufquelle
        ! (clips_only) behält ihr leeres Gerüst.
        if (rig_count == 0 .and. .not. use_clips_only) rigged = .false.
        if (rigged) then
            allocate (model%skeleton)
            model%skeleton%parent = rig_parent(:rig_count)
            model%skeleton%names = rig_names(:rig_count)
            if (any(rig_billboard(:rig_count) /= 0)) model%skeleton%billboard = rig_billboard(:rig_count)
            if (any(rig_hidden(:rig_count))) model%skeleton%hidden = rig_hidden(:rig_count)
            if (any(len_trim(rig_properties(:rig_count)) > 0)) model%skeleton%properties = rig_properties(:rig_count)
            model%skeleton%translation = rig_translation(:, :rig_count)
            model%skeleton%rotation = rig_rotation(:, :rig_count)
            model%skeleton%scale = rig_scale(:, :rig_count)
            if (morph_count > 0) then
                allocate (model%skeleton%morph_rest(morph_count), model%skeleton%morph_names(morph_count))
                model%skeleton%morph_rest = 0.0_c_float
                model%skeleton%morph_names = ""
                if (allocated(morph_rest)) model%skeleton%morph_rest(:min(morph_count, size(morph_rest))) = &
                    morph_rest(:min(morph_count, size(morph_rest)))
                if (allocated(morph_names)) model%skeleton%morph_names(:min(morph_count, size(morph_names))) = &
                    morph_names(:min(morph_count, size(morph_names)))
            end if
            call read_animations(model%skeleton%clips)
            if (len(error) == 0) call read_skins(model%skeleton%skins)
            if (allocated(skin_values) .and. any(model%parts%skin > 0)) then
                model%mesh%skin = skin_values(:, :vertex_count)
                model%mesh%raw_skin = use_raw_weights
            end if
        end if

    contains

        ! Zeichnet den Knoten und seine Kinder; parent ist die Transformation des übergeordneten Knotens.
        ! parent_number ist die Nummer des Elternknotens im Gerüst (0: keiner); nur bei bewegten Modellen von Belang.
        ! mirrored: ob die Kette bis hierher eine ungerade Zahl spiegelnder Knoten hat (siehe add_primitive).
        recursive subroutine visit_node(node_index, parent, depth, parent_number, mirrored)
            integer, intent(in) :: node_index, depth, parent_number
            real(c_float), intent(in) :: parent(4, 4)
            logical, intent(in) :: mirrored

            real(c_float) :: world(4, 4), pose(4, 4)
            logical :: node_mirrored
            integer :: this, mesh, primitive, child, number

            if (node_index < 0 .or. node_index >= size(node_ids)) then
                call fail("Verweis auf einen Knoten, den es nicht gibt")
                return
            end if
            this = node_ids(node_index)
            if (depth > MAX_NODE_DEPTH) then
                call fail("Knoten zu tief verschachtelt oder im Kreis verbunden")
                return
            end if
            if (.not. rigged) then
                ! Auch ohne Gerüst nur einmal besuchen; sonst entstünde das Netz mehrfach.
                if (node_visited(node_index)) then
                    call fail("Knoten mehrfach in der Szene")
                    return
                end if
                node_visited(node_index) = .true.
            end if

            number = 0
            if (rigged) then
                ! Ein Knoten darf im Gerüst nur einmal vorkommen; eine Datei, die ihn zweimal einhängt, ist ungültig.
                if (node_index > ubound(node_number, 1) .or. rig_count >= size(rig_parent)) then
                    call fail("Knoten mehrfach in der Szene")
                    return
                end if
                if (node_number(node_index) /= 0) then
                    call fail("Knoten mehrfach in der Szene")
                    return
                end if
                rig_count = rig_count + 1
                number = rig_count
                node_number(node_index) = number
                rig_parent(number) = parent_number
                rig_names(number) = document%string(document%member(this, "name"))
                rig_billboard(number) = billboard_of(this)
                rig_hidden(number) = hidden_of(this)
                rig_properties(number) = properties_of(this)
                call node_pose(this, rig_translation(:, number), rig_rotation(:, number), rig_scale(:, number))
                ! Die Eckpunkte bleiben im Raum ihres Knotens; die Lage kommt zur Laufzeit aus dem Gerüst.
                world = identity()
            else
                world = matmul(parent, local_transform(this))
            end if
            ! Ein behaltener Knoten kommt erst zur Laufzeit auf die Eckpunkte; eine Spiegelung kehrt dann den
            ! Umlaufsinn um, und das Backface-Culling verwürfe die Vorderseite. Die Folge wird deshalb schon hier
            ! gedreht, mit der Gesamtspiegelung der Kette (Eltern vor Kindern). Ohne keep_nodes dreht der statische
            ! Weg oben in add_primitive nach seiner Weltmatrix.
            node_mirrored = mirrored
            if (rigged .and. use_keep_nodes) then
                pose = local_transform(this)
                node_mirrored = mirrored .neqv. (determinant(pose(1:3, 1:3)) < 0.0_c_float)
            end if
            current_node = number
            current_skin = 0
            if (rigged .and. allocated(skin_values)) then
                current_skin = document%integer_value(document%member(this, "skin"), -1) + 1
                if (current_skin > document%count(document%member(root, "skins"))) current_skin = 0
            end if

            if (document%member(this, "mesh") /= 0 .and. .not. use_clips_only) then
                mesh = document%element(document%member(root, "meshes"), document%integer_value(document%member(this, "mesh"), -1))
                if (mesh == 0) then
                    call fail("Verweis auf ein Mesh, das es nicht gibt")
                    return
                end if
                if (morphing) call note_morphs(mesh)
                primitive = document%first(document%member(mesh, "primitives"))
                do while (primitive /= 0 .and. len(error) == 0)
                    call add_primitive(primitive, world, node_mirrored)
                    primitive = document%next(primitive)
                end do
            end if

            child = document%first(document%member(this, "children"))
            do while (child /= 0 .and. len(error) == 0)
                call visit_node(document%integer_value(child, -1), world, depth + 1, number, node_mirrored)
                child = document%next(child)
            end do
        end subroutine visit_node

        ! Matrix des Knotens: entweder direkt angegeben oder aus Verschiebung, Drehung (Quaternion) und Skalierung.
        function local_transform(this) result(matrix)
            integer, intent(in) :: this
            real(c_float) :: matrix(4, 4)

            real(c_float) :: values(16), t(3), q(4), s(3), rotation(4, 4)

            if (document%count(document%member(this, "matrix")) == 16) then
                call read_numbers(document%member(this, "matrix"), values)
                ! glTF legt Matrizen spaltenweise ab, wie Fortran.
                matrix = reshape(values, [4, 4])
                return
            end if

            t = 0.0_c_float
            q = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            s = 1.0_c_float
            if (document%count(document%member(this, "translation")) == 3) call read_numbers(document%member(this, "translation"), t)
            if (document%count(document%member(this, "rotation")) == 4) call read_numbers(document%member(this, "rotation"), q)
            if (document%count(document%member(this, "scale")) == 3) call read_numbers(document%member(this, "scale"), s)
            ! glTF verlangt eine Einheitsquaternion; Umwandler schreiben sie nicht immer so.
            if (norm2(q) > 0.0_c_float) q = q / norm2(q)

            ! Quaternion (x, y, z, w) als Drehmatrix.
            rotation = identity()
            rotation(1, 1:3) = [1 - 2 * (q(2)**2 + q(3)**2), 2 * (q(1) * q(2) - q(3) * q(4)), 2 * (q(1) * q(3) + q(2) * q(4))]
            rotation(2, 1:3) = [2 * (q(1) * q(2) + q(3) * q(4)), 1 - 2 * (q(1)**2 + q(3)**2), 2 * (q(2) * q(3) - q(1) * q(4))]
            rotation(3, 1:3) = [2 * (q(1) * q(3) - q(2) * q(4)), 2 * (q(2) * q(3) + q(1) * q(4)), 1 - 2 * (q(1)**2 + q(2)**2)]
            matrix = matmul(translation(t), matmul(rotation, scaling(s)))
        end function local_transform

        ! Ruhelage eines Knotens als Verschiebung, Drehung (Quaternion) und Skalierung. Ist der Knoten als Matrix
        ! angegeben, wird sie zerlegt (ohne Scherung, die glTF für bewegte Knoten ohnehin nicht vorsieht).
        subroutine node_pose(this, t, q, s)
            integer, intent(in) :: this
            real(c_float), intent(out) :: t(3), q(4), s(3)

            real(c_float) :: values(16), m(4, 4), r(3, 3), trace, determinant

            t = 0.0_c_float
            q = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            s = 1.0_c_float
            if (document%count(document%member(this, "matrix")) == 16) then
                call read_numbers(document%member(this, "matrix"), values)
                m = reshape(values, [4, 4])
                t = m(1:3, 4)
                s = [norm2(m(1:3, 1)), norm2(m(1:3, 2)), norm2(m(1:3, 3))]
                r(:, 1) = m(1:3, 1) / max(s(1), tiny(1.0_c_float))
                r(:, 2) = m(1:3, 2) / max(s(2), tiny(1.0_c_float))
                r(:, 3) = m(1:3, 3) / max(s(3), tiny(1.0_c_float))
                ! Negative Determinante heißt Spiegelung. Die trägt eine Achse mit negativer Größe, sonst bliebe nur
                ! die Drehung übrig und die Spiegelung ginge beim Aufbau aus Verschiebung, Drehung und Größe verloren.
                determinant = r(1, 1) * (r(2, 2) * r(3, 3) - r(2, 3) * r(3, 2)) &
                              - r(1, 2) * (r(2, 1) * r(3, 3) - r(2, 3) * r(3, 1)) &
                              + r(1, 3) * (r(2, 1) * r(3, 2) - r(2, 2) * r(3, 1))
                if (determinant < 0.0_c_float) then
                    s(1) = -s(1)
                    r(:, 1) = -r(:, 1)
                end if
                ! Drehmatrix als Quaternion; je nach größtem Diagonalelement die Formel, die nicht durch fast null teilt.
                trace = r(1, 1) + r(2, 2) + r(3, 3)
                if (trace > 0.0_c_float) then
                    q(4) = 0.5_c_float * sqrt(1.0_c_float + trace)
                    q(1:3) = [r(3, 2) - r(2, 3), r(1, 3) - r(3, 1), r(2, 1) - r(1, 2)] / (4.0_c_float * q(4))
                else if (r(1, 1) >= r(2, 2) .and. r(1, 1) >= r(3, 3)) then
                    q(1) = 0.5_c_float * sqrt(1.0_c_float + r(1, 1) - r(2, 2) - r(3, 3))
                    q(2:4) = [r(1, 2) + r(2, 1), r(1, 3) + r(3, 1), r(3, 2) - r(2, 3)] / (4.0_c_float * q(1))
                else if (r(2, 2) >= r(3, 3)) then
                    q(2) = 0.5_c_float * sqrt(1.0_c_float + r(2, 2) - r(1, 1) - r(3, 3))
                    q([1, 3, 4]) = [r(1, 2) + r(2, 1), r(2, 3) + r(3, 2), r(1, 3) - r(3, 1)] / (4.0_c_float * q(2))
                else
                    q(3) = 0.5_c_float * sqrt(1.0_c_float + r(3, 3) - r(1, 1) - r(2, 2))
                    q([1, 2, 4]) = [r(1, 3) + r(3, 1), r(2, 3) + r(3, 2), r(2, 1) - r(1, 2)] / (4.0_c_float * q(3))
                end if
                return
            end if
            if (document%count(document%member(this, "translation")) == 3) call read_numbers(document%member(this, "translation"), t)
            if (document%count(document%member(this, "rotation")) == 4) call read_numbers(document%member(this, "rotation"), q)
            if (document%count(document%member(this, "scale")) == 3) call read_numbers(document%member(this, "scale"), s)
            if (norm2(q) > 0.0_c_float) q = q / norm2(q)
        end subroutine node_pose

        ! Liest die Häute: für jede die Knoten ihrer Gelenke und die Matrizen, die Eckpunkte in den Raum des Gelenks
        ! beim Binden bringen (ohne Angabe die Einheitsmatrix).
        subroutine read_skins(skins)
            type(skin), allocatable, intent(out) :: skins(:)

            real(c_float), allocatable :: matrices(:, :)
            integer :: entry, joint, skin_index, j, target

            type(load_scope) :: load_watch

            call load_enter(load_watch, LOAD_TIME_ANIMATION)
            allocate (skins(document%count(document%member(root, "skins"))))
            entry = document%first(document%member(root, "skins"))
            skin_index = 0
            do while (entry /= 0 .and. len(error) == 0)
                skin_index = skin_index + 1
                associate (this => skins(skin_index))
                    allocate (this%joints(document%count(document%member(entry, "joints"))))
                    allocate (this%inverse_bind(4, 4, size(this%joints)))
                    ! glTF verlangt mindestens ein Gelenk. Ohne eines fände die Hüllrechnung für einen Eckpunkt mit
                    ! JOINTS_0 keinen Matrixplatz (Feld der Länge 0).
                    if (size(this%joints) == 0) then
                        call fail("Haut ohne Gelenke")
                        return
                    end if
                    j = 0
                    joint = document%first(document%member(entry, "joints"))
                    do while (joint /= 0)
                        j = j + 1
                        target = document%integer_value(joint, -1)
                        this%joints(j) = 0
                        if (target >= 0 .and. target <= ubound(node_number, 1)) this%joints(j) = node_number(target)
                        if (this%joints(j) == 0) then
                            call fail("Gelenk einer Haut liegt außerhalb der Szene")
                            return
                        end if
                        this%inverse_bind(:, :, j) = identity()
                        joint = document%next(joint)
                    end do
                    if (document%member(entry, "inverseBindMatrices") /= 0) then
                        call content%read_floats(document%integer_value(document%member(entry, "inverseBindMatrices"), -1), 16, matrices, error)
                        if (len(error) > 0) return
                        if (size(matrices, 2) < size(this%joints)) then
                            call fail("Haut hat weniger Bindematrizen als Gelenke")
                            return
                        end if
                        this%inverse_bind = reshape(matrices(:, :size(this%joints)), [4, 4, size(this%joints)])
                    end if
                end associate
                entry = document%next(entry)
            end do
        end subroutine read_skins

        ! Liest die Bewegungsabläufe. Kanäle für Knoten außerhalb der Szene, für Morph-Gewichte oder mit
        ! unpassenden Längen entfallen.
        subroutine read_animations(clips)
            type(clip), allocatable, intent(out) :: clips(:)

            type(channel), allocatable :: tracks(:)
            real(c_float), allocatable :: times(:, :), values(:, :), kept(:, :)
            character(len=:), allocatable :: path, interpolation
            character(len=16) :: number
            integer :: list, entry, item, sampler, target, track_count, clip_index, components, per_key, sampler_index
            integer, allocatable :: sampler_ids(:)

            type(load_scope) :: load_watch

            call load_enter(load_watch, LOAD_TIME_ANIMATION)
            list = document%member(root, "animations")
            allocate (clips(document%count(list)))
            entry = document%first(list)
            clip_index = 0
            do while (entry /= 0 .and. len(error) == 0)
                clip_index = clip_index + 1
                clips(clip_index)%name = document%string(document%member(entry, "name"))
                if (len(clips(clip_index)%name) == 0) then
                    write (number, '(i0)') clip_index
                    clips(clip_index)%name = "Ablauf " // trim(number)
                end if

                call list_entries(document, document%member(entry, "samplers"), sampler_ids)
                allocate (tracks(document%count(document%member(entry, "channels"))))
                track_count = 0
                item = document%first(document%member(entry, "channels"))
                do while (item /= 0 .and. len(error) == 0)
                    target = document%integer_value(document%member(document%member(item, "target"), "node"), -1)
                    path = document%string(document%member(document%member(item, "target"), "path"))
                    sampler_index = document%integer_value(document%member(item, "sampler"), -1)
                    sampler = 0
                    if (sampler_index >= 0 .and. sampler_index < size(sampler_ids)) sampler = sampler_ids(sampler_index)
                    item = document%next(item)
                    if (sampler == 0 .or. target < 0 .or. target > ubound(node_number, 1)) cycle
                    if (node_number(target) == 0) cycle
                    if (path == "weights" .and. morph_count == 0) cycle
                    if (path /= "translation" .and. path /= "rotation" .and. path /= "scale" .and. path /= "weights") cycle

                    components = merge(4, 3, path == "rotation")
                    if (path == "weights") components = 1
                    call content%read_floats(document%integer_value(document%member(sampler, "input"), -1), 1, times, error)
                    if (len(error) == 0) call content%read_floats(document%integer_value(document%member(sampler, "output"), -1), &
                                                          components, values, error)
                    if (len(error) > 0) exit
                    interpolation = document%string(document%member(sampler, "interpolation"))
                    if (path == "weights") then
                        ! Je Zeitpunkt ein Gewicht je Verformung des Meshes, hintereinander weg.
                        if (size(times, 2) == 0) cycle
                        if (interpolation == "CUBICSPLINE") then
                            per_key = size(values, 2) / (3 * size(times, 2))
                            if (per_key < 1 .or. 3 * per_key * size(times, 2) /= size(values, 2)) cycle
                            ! Rang 2 nie auf sich selbst zuweisen: Hilfsfeld und move_alloc.
                            kept = reshape(values, [3 * per_key, size(times, 2)])
                            values = kept(per_key + 1:2 * per_key, :)
                        else
                            per_key = size(values, 2) / size(times, 2)
                            if (per_key < 1 .or. per_key * size(times, 2) /= size(values, 2)) cycle
                            kept = reshape(values, [per_key, size(times, 2)])
                            call move_alloc(kept, values)
                        end if
                        kept = values(:min(per_key, MAX_MORPHS), :)
                        call move_alloc(kept, values)
                    end if
                    ! Bei kubischen Kurven stehen pro Zeitpunkt drei Werte (Tangente, Wert, Tangente); gelesen wird
                    ! nur der Wert, der Übergang dazwischen ist dann geradlinig.
                    if (interpolation == "CUBICSPLINE" .and. size(values, 2) == 3 * size(times, 2)) then
                        kept = values(:, 2::3)
                        call move_alloc(kept, values)
                    end if
                    if (size(values, 2) /= size(times, 2)) cycle

                    track_count = track_count + 1
                    tracks(track_count)%node = node_number(target)
                    tracks(track_count)%path = merge(PATH_ROTATION, merge(PATH_SCALE, PATH_TRANSLATION, path == "scale"), &
                                                     path == "rotation")
                    if (path == "weights") then
                        tracks(track_count)%path = PATH_WEIGHTS
                        tracks(track_count)%node = 0
                    end if
                    tracks(track_count)%stepped = interpolation == "STEP"
                    if (all(abs(values - spread(values(:, 1), 2, size(values, 2))) <= 1.0e-6_c_float)) then
                        ! Exportprogramme schreiben oft auch unbewegte Kanäle Bild für Bild aus; ein Wert genügt.
                        tracks(track_count)%times = times(1, :1)
                        tracks(track_count)%values = values(:, :1)
                    else
                        tracks(track_count)%times = times(1, :)
                        tracks(track_count)%values = values
                    end if
                    clips(clip_index)%duration = max(clips(clip_index)%duration, maxval(times))
                end do
                clips(clip_index)%channels = tracks(:track_count)
                deallocate (tracks)
                ! Ereignisse aus den Eigenschaften des Ablaufs: "Name@Sekunden, Name@Sekunden"; Unlesbares entfällt.
                call read_events(clips(clip_index), document%string(document%member(document%member(entry, "extras"), &
                                                                                    "events")))
                entry = document%next(entry)
            end do
        end subroutine read_animations

        ! Liest Ereignisse der Form "Name@Sekunden" (durch Kommas getrennt) in den Ablauf.
        subroutine read_events(track, text)
            type(clip), intent(inout) :: track
            character(len=*), intent(in) :: text

            integer :: first, last, at, status
            real(c_float) :: seconds

            first = 1
            do while (first <= len(text))
                last = index(text(first:), ",")
                last = merge(len(text), first + last - 2, last == 0)
                at = index(text(first:last), "@")
                if (at > 1) then
                    at = first + at - 1
                    seconds = -1.0_c_float
                    if (at < last) then
                        read (text(at + 1:last), *, iostat=status) seconds
                        if (status /= 0) seconds = -1.0_c_float
                    end if
                    if (seconds >= 0.0_c_float .and. len_trim(adjustl(text(first:at - 1))) > 0) &
                        call add_event(track, seconds, trim(adjustl(text(first:at - 1))))
                end if
                first = last + 2
            end do
        end subroutine read_events

        ! Ob das Material eine Lichtkarte nennt.
        function has_lightmap(material_index) result(yes)
            integer, intent(in) :: material_index
            logical :: yes

            yes = .false.
            if (material_index < 0) return
            yes = document%member(document%member(document%element(document%member(root, "materials"), material_index), &
                                                  "extras"), "lightmap") /= 0
        end function has_lightmap

        ! Ob irgendein Primitiv der Datei Verformungen mitbringt.
        ! Wie sich der Knoten der Kamera zudreht: Eigenschaft billboard in seinen extras; "full" ganz zum Auge (2),
        ! "view" parallel zur Bildebene (3), alles andere (true, "upright") nur um die Hochachse (1); ohne die
        ! Eigenschaft oder mit false gar nicht (0).
        function billboard_of(node) result(mode)
            integer, intent(in) :: node
            integer :: mode

            integer :: entry

            mode = 0
            entry = document%member(document%member(node, "extras"), "billboard")
            if (entry == 0) return
            select case (document%kind(entry))
            case (JSON_TRUE)
                mode = 1
            case (JSON_STRING)
                select case (document%string(entry))
                case ("full")
                    mode = 2
                case ("view")
                    mode = 3
                case ("false", "none", "")
                    mode = 0
                case default
                    mode = 1
                end select
            end select
        end function billboard_of

        ! Die frei benannten Eigenschaften des Knotens (seine extras) als Zeilen Name=Wert (siehe rig%properties):
        ! Texte, Zahlen, Wahrheitswerte und Reihen von Zahlen; anderes (Objekte, gemischte Reihen) entfällt, ebenso
        ! was nicht mehr in die Länge passt.
        function properties_of(node) result(lines)
            integer, intent(in) :: node
            character(len=PROPERTY_LENGTH) :: lines

            character(len=:), allocatable :: line
            character(len=32) :: text
            integer :: extras, item, entry, used
            logical :: plain

            lines = ""
            used = 0
            extras = document%member(node, "extras")
            if (document%kind(extras) /= JSON_OBJECT) return
            item = document%first(extras)
            do while (item /= 0)
                plain = .true.
                select case (document%kind(item))
                case (JSON_STRING)
                    line = document%string(item)
                case (JSON_NUMBER)
                    write (text, '(g0.7)') document%number(item, 0.0_real64)
                    line = trim(adjustl(text))
                case (JSON_TRUE)
                    line = "true"
                case (JSON_FALSE)
                    line = "false"
                case (JSON_ARRAY)
                    line = ""
                    entry = document%first(item)
                    do while (entry /= 0)
                        if (document%kind(entry) /= JSON_NUMBER) plain = .false.
                        write (text, '(g0.7)') document%number(entry, 0.0_real64)
                        if (len(line) > 0) line = line // " "
                        line = line // trim(adjustl(text))
                        entry = document%next(entry)
                    end do
                case default
                    plain = .false.
                end select
                ! Zeilenumbruch und Gleichheitszeichen trennen; ein Name oder Text damit ließe sich nicht zurücklesen.
                if (plain) plain = scan(document%key(item), "=" // achar(10)) == 0 .and. scan(line, achar(10)) == 0 &
                                   .and. len(document%key(item)) > 0
                if (plain) then
                    line = document%key(item) // "=" // line
                    if (used + len(line) + 1 <= PROPERTY_LENGTH) then
                        if (used > 0) then
                            lines(used + 1:used + 1) = achar(10)
                            used = used + 1
                        end if
                        lines(used + 1:used + len(line)) = line
                        used = used + len(line)
                    end if
                end if
                item = document%next(item)
            end do
        end function properties_of

        ! Ob ein Knoten die Eigenschaft limb trägt (ein Glied einer Gliederpuppe): Auch dann braucht das Modell sein
        ! Gerüst, selbst ohne Bewegungsabläufe.
        function has_limb_nodes() result(found)
            logical :: found

            integer :: node

            found = .false.
            node = document%first(document%member(root, "nodes"))
            do while (node /= 0 .and. .not. found)
                found = document%member(document%member(node, "extras"), "limb") /= 0
                node = document%next(node)
            end do
        end function has_limb_nodes

        ! Ob der Knoten ausgeblendet beginnt: Eigenschaft hidden in seinen extras, wahr mit true, einer Zahl
        ! ungleich 0 (so schreibt Blender Häkchen) oder dem Text "true".
        function hidden_of(node) result(hidden)
            integer, intent(in) :: node
            logical :: hidden

            integer :: entry

            hidden = .false.
            entry = document%member(document%member(node, "extras"), "hidden")
            if (entry == 0) return
            select case (document%kind(entry))
            case (JSON_TRUE)
                hidden = .true.
            case (JSON_NUMBER)
                hidden = document%number(entry, 0.0_real64) /= 0.0_real64
            case (JSON_STRING)
                hidden = document%string(entry) == "true"
            end select
        end function hidden_of

        ! Ob ein Knoten die Eigenschaft hidden trägt, gleich mit welchem Wert: Mit false ist er zu sehen, lässt
        ! sich aber ausblenden, weil das Modell dann sein Gerüst behält.
        function has_hidden_nodes() result(found)
            logical :: found

            integer :: node

            found = .false.
            node = document%first(document%member(root, "nodes"))
            do while (node /= 0 .and. .not. found)
                found = document%member(document%member(node, "extras"), "hidden") /= 0
                node = document%next(node)
            end do
        end function has_hidden_nodes

        ! Ein Griff mit Lage aus extras braucht seine Knoten auch in einem unbewegten Gegenstand.
        ! Ohne diese Eigenschaften bleibt die gewöhnliche Wahl.
        function has_grip_nodes() result(found)
            logical :: found
            integer :: node, extras

            found = .false.
            node = document%first(document%member(root, "nodes"))
            do while (node /= 0 .and. .not. found)
                extras = document%member(node, "extras")
                found = document%member(extras, "grip_position") /= 0 &
                        .or. document%member(extras, "grip-position") /= 0 &
                        .or. document%member(extras, "grip_turn") /= 0 &
                        .or. document%member(extras, "grip-turn") /= 0
                node = document%next(node)
            end do
        end function has_grip_nodes

        function has_billboard_nodes() result(found)
            logical :: found

            integer :: node

            found = .false.
            node = document%first(document%member(root, "nodes"))
            do while (node /= 0 .and. .not. found)
                found = billboard_of(node) /= 0
                node = document%next(node)
            end do
        end function has_billboard_nodes

        function has_morph_targets() result(found)
            logical :: found

            integer :: mesh, primitive

            found = .false.
            mesh = document%first(document%member(root, "meshes"))
            do while (mesh /= 0 .and. .not. found)
                primitive = document%first(document%member(mesh, "primitives"))
                do while (primitive /= 0 .and. .not. found)
                    found = document%count(document%member(primitive, "targets")) > 0
                    primitive = document%next(primitive)
                end do
                mesh = document%next(mesh)
            end do
        end function has_morph_targets

        ! Merkt sich vom ersten Mesh mit Verformungen deren Gewichte in Ruhe (weights) und Namen
        ! (extras.targetNames, wie Blender sie schreibt). Das Modell führt einen Satz für alle seine Meshes.
        subroutine note_morphs(mesh)
            integer, intent(in) :: mesh

            integer :: list, item, n

            if (allocated(morph_rest)) return
            if (document%count(document%member(document%first(document%member(mesh, "primitives")), "targets")) == 0) return
            allocate (morph_rest(MAX_MORPHS), morph_names(MAX_MORPHS))
            morph_rest = 0.0_c_float
            morph_names = ""
            list = document%member(mesh, "weights")
            call read_numbers(list, morph_rest(:min(document%count(list), MAX_MORPHS)))
            item = document%first(document%member(document%member(mesh, "extras"), "targetNames"))
            n = 0
            do while (item /= 0 .and. n < MAX_MORPHS)
                n = n + 1
                morph_names(n) = document%string(item)
                item = document%next(item)
            end do
        end subroutine note_morphs

        subroutine read_numbers(array, values)
            integer, intent(in) :: array
            real(c_float), intent(out) :: values(:)

            integer :: item, n

            item = document%first(array)
            do n = 1, size(values)
                values(n) = real(document%number(item, 0.0_real64), c_float)
                item = document%next(item)
            end do
        end subroutine read_numbers

        subroutine note_tangent(reason)
            character(len=*), intent(in) :: reason
            if (tangent_noted) return
            print '(3a)', "Hinweis: ", source_name, ": TANGENT ungültig (" // reason // "), es gilt die Ableitungsbasis."
            tangent_noted = .true.
        end subroutine note_tangent

        ! Hängt die Dreiecke eines Primitivs an, transformiert mit world, und legt dafür einen Teil an.
        ! mirrored: Der Knoten dieser Dreiecke ist mit keep_nodes gehalten und seine Kette spiegelt; dann dreht
        ! die Laufzeit den Umlaufsinn, also muss die Folge hier gedreht werden. Gehäutete Primitive bleiben aus: Ihre
        ! Eckpunkte werden von den Gelenkmatrizen bewegt, nicht von der Knotenmatrix.
        subroutine add_primitive(primitive, world, mirrored)
            integer, intent(in) :: primitive
            real(c_float), intent(in) :: world(4, 4)
            logical, intent(in) :: mirrored

            type(mesh_data) :: local
            real(c_float), allocatable :: positions(:, :), normals(:, :), texcoords(:, :), joints(:, :), weights(:, :)
            real(c_float), allocatable :: colors(:, :), shifts(:, :), bends(:, :), deltas(:, :, :), seconds(:, :)
            integer :: accessor, target_entry, target_count, t
            real(c_float), allocatable :: supplied(:, :), tangent_shifts(:, :), tangent_targets(:, :, :)
            character(len=:), allocatable :: tangent_error
            integer(c_int32_t), allocatable :: local_indices(:)
            integer(c_int32_t) :: swap
            integer :: attributes, count, base, v, first_index, joint_count, sides, material_index
            logical :: file_sided
            real(c_float) :: linear(3, 3), turn(3, 3), total
            ! Wahl je Materialkarte (UV-Lage, -1 ohne Karte) und die vorhandenen Lagen 1 und 2.
            integer :: map_sets(MAP_KINDS)
            real(real64) :: map_linear(2, 2, MAP_KINDS), map_offsets(2, MAP_KINDS)
            logical :: map_plain
            real(c_float), allocatable :: uv_one(:, :), uv_two(:, :)
            ! Rohe Attribute _MP_0.._MP_3 dieses Primitivs (16 Zahlen je Eckpunkt) und welche es gibt.
            real(c_float), allocatable :: raw_attributes(:, :), one_attribute(:, :)
            integer :: present_attributes, attribute_k
            ! Rohe Lagen 1 und 2, wirksame Farbe und Normale; present wie UV_USES_* (Lage 0 bis Normale).
            real(c_float), allocatable :: raw_one(:, :), raw_two(:, :), uv_color(:, :), uv_normal(:, :)
            integer :: present_inputs, custom_maps, k

            if (document%integer_value(document%member(primitive, "mode"), MODE_TRIANGLES) /= MODE_TRIANGLES) then
                print '(a)', "Hinweis: glTF-Primitiv ist keine Dreiecksliste und wird übersprungen."
                return
            end if

            attributes = document%member(primitive, "attributes")
            if (document%member(attributes, "POSITION") == 0) then
                call fail("Primitiv ohne POSITION")
                return
            end if
            call content%read_floats(document%integer_value(document%member(attributes, "POSITION"), -1), 3, positions, error)
            if (len(error) > 0) return
            count = size(positions, 2)

            if (document%member(attributes, "NORMAL") /= 0) then
                call content%read_floats(document%integer_value(document%member(attributes, "NORMAL"), -1), 3, normals, error)
                ! Getrennt geprüft: Fortran wertet .and. nicht verkürzt aus, und nach einem Fehler fehlt normals.
                if (len(error) == 0) then
                    if (size(normals, 2) /= count) call fail("NORMAL hat eine andere Anzahl als POSITION")
                end if
            end if
            if (len(error) == 0 .and. document%member(attributes, "TEXCOORD_0") /= 0) then
                ! Gleitkommazahlen oder normierte Bytes und Zwei-Byte-Zahlen, wie glTF es erlaubt.
                call content%read_components(document%integer_value(document%member(attributes, "TEXCOORD_0"), -1), 2, &
                                             .true., texcoords, error)
                if (len(error) == 0) then
                    if (size(texcoords, 2) /= count) call fail("TEXCOORD_0 hat eine andere Anzahl als POSITION")
                end if
            end if
            ! Fehlerhafte Tangenten lassen nur dieses Primitiv auf die Ableitungsbasis zurückfallen.
            if (use_full_materials .and. document%member(attributes, "TANGENT") /= 0) then
                tangent_error = ""   ! read_floats erwartet eine angelegte Meldung
                call content%read_floats(document%integer_value(document%member(attributes, "TANGENT"), -1), &
                                         4, supplied, tangent_error)
                if (len(tangent_error) == 0) then
                    if (size(supplied, 2) /= count) tangent_error = "Anzahl ungleich POSITION"
                end if
                if (len(tangent_error) == 0) then
                    if (.not. all(ieee_is_finite(supplied))) tangent_error = "nicht endliche Werte"
                end if
                if (len(tangent_error) == 0) then
                    if (any(maxval(abs(supplied(1:3, :)), dim=1) < 1.0e-12_c_float)) tangent_error = "Nullrichtung"
                    if (any(abs(abs(supplied(4, :)) - 1.0_c_float) > 1.0e-4_c_float)) tangent_error = "w ist nicht ±1"
                end if
                if (len(tangent_error) > 0) then
                    if (allocated(supplied)) deallocate(supplied)
                    call note_tangent(tangent_error)
                end if
            end if
            ! Zweite Texturkoordinaten, wenn das Material eine Lichtkarte nennt.
            if (len(error) == 0 .and. document%member(attributes, "TEXCOORD_1") /= 0 &
                .and. has_lightmap(document%integer_value(document%member(primitive, "material"), -1))) then
                call content%read_components(document%integer_value(document%member(attributes, "TEXCOORD_1"), -1), 2, &
                                             .true., seconds, error)
                if (len(error) == 0) then
                    if (size(seconds, 2) /= count) call fail("TEXCOORD_1 hat eine andere Anzahl als POSITION")
                end if
            end if
            ! UV-Lage und feste Transformation je Materialkarte. Eine gewählte Lage, die das Primitiv nicht hat,
            ! weist das Modell ab, statt still UV0 zu nehmen.
            map_plain = .true.
            map_sets = -1
            if (len(error) == 0 .and. use_material_uvs) then
                material_index = document%integer_value(document%member(primitive, "material"), -1)
                call map_choices(material_index, map_sets, map_linear, map_offsets, map_plain)
                if (len(error) == 0 .and. .not. map_plain) then
                    if (any(map_sets == 0) .and. .not. allocated(texcoords)) &
                        call fail(material_label(material_index) // "verlangt TEXCOORD_0, das Primitiv hat keine")
                    if (len(error) == 0 .and. any(map_sets == 1)) &
                        call read_map_set(attributes, "TEXCOORD_1", count, material_label(material_index), uv_one)
                    if (len(error) == 0 .and. any(map_sets == 2)) &
                        call read_map_set(attributes, "TEXCOORD_2", count, material_label(material_index), uv_two)
                end if
            end if
            ! Eingaben der UV-Programme. Was fehlt, bleibt null und fehlt in present_inputs; ob ein Programm es
            ! braucht, entscheidet der Bau des Modells (models.f90) je Teil.
            present_inputs = 0
            custom_maps = 0
            if (len(error) == 0 .and. use_uv_programs) then
                if (allocated(texcoords)) present_inputs = UV_INPUT_UV0
                if (document%member(attributes, "TEXCOORD_1") /= 0) then
                    call read_map_set(attributes, "TEXCOORD_1", count, "", raw_one)
                    present_inputs = ior(present_inputs, UV_INPUT_UV1)
                end if
                if (len(error) == 0 .and. document%member(attributes, "TEXCOORD_2") /= 0) then
                    call read_map_set(attributes, "TEXCOORD_2", count, "", raw_two)
                    present_inputs = ior(present_inputs, UV_INPUT_UV2)
                end if
                if (len(error) == 0 .and. use_uv_attributes .and. document%member(attributes, "_UV_COLOR") /= 0) then
                    call read_input(attributes, "_UV_COLOR", 4, count, uv_color)
                    present_inputs = ior(present_inputs, UV_INPUT_COLOR)
                end if
                if (len(error) == 0 .and. use_uv_attributes .and. document%member(attributes, "_UV_NORMAL") /= 0) then
                    call read_input(attributes, "_UV_NORMAL", 3, count, uv_normal)
                    present_inputs = ior(present_inputs, UV_INPUT_NORMAL)
                end if
                ! Rohe Attribute der Materialprogramme, unverändert (kein Normieren, keine Transformation).
                present_attributes = 0
                do attribute_k = 0, 3
                    if (len(error) > 0 .or. .not. use_program_attributes) exit
                    if (document%member(attributes, "_MP_" // achar(48 + attribute_k)) == 0) cycle
                    call read_input(attributes, "_MP_" // achar(48 + attribute_k), 4, count, one_attribute)
                    if (len(error) > 0) exit
                    if (.not. allocated(raw_attributes)) then
                        allocate (raw_attributes(16, count))
                        raw_attributes = 0.0_c_float
                    end if
                    raw_attributes(4 * attribute_k + 1:4 * attribute_k + 4, :) = one_attribute
                    present_attributes = ior(present_attributes, 2**attribute_k)
                end do
                ! Karten mit eigener Wahl (Lage ungleich 0 oder Transformation): Ein Programm dort weist der Bau ab.
                if (.not. map_plain) then
                    do k = 1, MAP_KINDS
                        if (map_sets(k) < 0) cycle
                        if (map_sets(k) /= 0 .or. any(map_offsets(:, k) /= 0) .or. map_linear(1, 1, k) /= 1 &
                            .or. map_linear(2, 2, k) /= 1 .or. map_linear(1, 2, k) /= 0 .or. map_linear(2, 1, k) /= 0) &
                            custom_maps = ior(custom_maps, 2**(k - 1))
                    end do
                end if
            end if
            ! Eckpunktfarben: drei oder vier Zahlen je Eckpunkt, Gleitkomma oder normierte Ganzzahlen.
            if (len(error) == 0 .and. document%member(attributes, "COLOR_0") /= 0) then
                accessor = document%integer_value(document%member(attributes, "COLOR_0"), -1)
                if (document%string(document%member(content%accessor_entry(accessor), "type")) == "VEC3") then
                    call content%read_components(accessor, 3, .true., shifts, error)
                    if (len(error) == 0) then
                        allocate (colors(4, size(shifts, 2)))
                        colors(1:3, :) = shifts
                        colors(4, :) = 1.0_c_float
                    end if
                else
                    call content%read_components(accessor, 4, .true., colors, error)
                end if
                if (len(error) == 0) then
                    if (size(colors, 2) /= count) call fail("COLOR_0 hat eine andere Anzahl als POSITION")
                end if
            end if
            ! Verformungen (Morph-Targets): je Ziel, um wie viel sich Orte und Normalen ändern. Nur in Modellen mit
            ! Gerüst; mehr als MAX_MORPHS Ziele entfallen.
            target_count = 0
            if (len(error) == 0 .and. morphing) then
                target_count = min(document%count(document%member(primitive, "targets")), MAX_MORPHS)
                if (target_count > 0) then
                    allocate (deltas(6, count, target_count))
                    deltas = 0.0_c_float
                    if (allocated(supplied)) then
                        allocate(tangent_targets(3, count, target_count))
                        tangent_targets = 0.0_c_float
                    end if
                    target_entry = document%first(document%member(primitive, "targets"))
                    do t = 1, target_count
                        if (len(error) > 0) exit
                        if (document%member(target_entry, "POSITION") /= 0) then
                            call content%read_floats(document%integer_value(document%member(target_entry, "POSITION"), -1), 3, &
                                                     shifts, error)
                            if (len(error) == 0) then
                                if (size(shifts, 2) == count) then
                                    deltas(1:3, :, t) = shifts
                                else
                                    call fail("Verformung hat eine andere Anzahl von Eckpunkten als POSITION")
                                end if
                            end if
                        end if
                        if (len(error) == 0 .and. document%member(target_entry, "NORMAL") /= 0) then
                            call content%read_floats(document%integer_value(document%member(target_entry, "NORMAL"), -1), 3, &
                                                     bends, error)
                            if (len(error) == 0) then
                                if (size(bends, 2) == count) deltas(4:6, :, t) = bends
                            end if
                        end if
                        if (allocated(supplied) .and. document%member(target_entry, "TANGENT") /= 0) then
                            tangent_error = ""   ! read_floats erwartet eine angelegte Meldung
                            call content%read_floats(document%integer_value(document%member(target_entry, "TANGENT"), -1), &
                                                     3, tangent_shifts, tangent_error)
                            if (len(tangent_error) == 0) then
                                if (size(tangent_shifts, 2) /= count) tangent_error = "Morph-Anzahl ungleich POSITION"
                            end if
                            if (len(tangent_error) == 0) then
                                if (.not. all(ieee_is_finite(tangent_shifts))) tangent_error = "nicht endliche Morph-Tangente"
                            end if
                            if (len(tangent_error) == 0) then
                                tangent_targets(:, :, t) = tangent_shifts
                            else
                                call note_tangent(tangent_error)
                                deallocate(supplied)
                            end if
                        end if
                        target_entry = document%next(target_entry)
                    end do
                end if
            end if
            ! Haut: nur, wenn der Knoten eine nennt und das Primitiv Gelenke und Gewichte mitbringt.
            primitive_skin = 0
            if (use_raw_weights) then
                ! Eigenes Attribut statt WEIGHTS_0 (das laut glTF auf 1 summiert), Werte unverändert.
                if (len(error) == 0 .and. current_skin > 0 .and. document%member(attributes, "JOINTS_0") /= 0) then
                    if (document%member(attributes, "_WEIGHTS_RAW_0") == 0) then
                        call fail("Hautgewichte roh gewählt (set-model-skin-weights), aber ein Primitiv mit Haut " // &
                                  "hat kein _WEIGHTS_RAW_0")
                    else
                        call content%read_components(document%integer_value(document%member(attributes, "JOINTS_0"), -1), &
                                                     4, .false., joints, error)
                        if (len(error) == 0) call content%read_floats(document%integer_value(document%member(attributes, &
                                                                      "_WEIGHTS_RAW_0"), -1), 4, weights, error)
                        if (len(error) == 0) then
                            if (size(joints, 2) /= count .or. size(weights, 2) /= count) then
                                call fail("JOINTS_0 oder _WEIGHTS_RAW_0 hat eine andere Anzahl als POSITION")
                            else if (.not. all(ieee_is_finite(weights))) then
                                call fail("_WEIGHTS_RAW_0 enthält nicht endliche Gewichte")
                            else if (any(weights < 0.0_c_float)) then
                                call fail("_WEIGHTS_RAW_0 enthält negative Gewichte")
                            else if (any(sum(weights, 1) <= 0.0_c_float)) then
                                call fail("_WEIGHTS_RAW_0 hat einen Eckpunkt ohne positives Gewicht")
                            else
                                primitive_skin = current_skin
                            end if
                        end if
                    end if
                end if
            else if (len(error) == 0 .and. current_skin > 0 .and. document%member(attributes, "JOINTS_0") /= 0 &
                .and. document%member(attributes, "WEIGHTS_0") /= 0) then
                call content%read_components(document%integer_value(document%member(attributes, "JOINTS_0"), -1), 4, .false., joints, error)
                if (len(error) == 0) call content%read_components(document%integer_value(document%member(attributes, "WEIGHTS_0"), -1), &
                                                          4, .true., weights, error)
                if (len(error) == 0) then
                    if (size(joints, 2) /= count .or. size(weights, 2) /= count) then
                        call fail("JOINTS_0 oder WEIGHTS_0 hat eine andere Anzahl als POSITION")
                    else
                        primitive_skin = current_skin
                    end if
                end if
            end if
            if (len(error) > 0) return
            ! Nur tatsächlich gehäutete Primitive übernehmen gelieferte NORMAL unverändert.
            ! Kein Ersatz für fehlende Quellwerte und keine stille Reparatur nicht endlicher Werte.
            if (use_source_normals .and. primitive_skin > 0) then
                if (.not. allocated(normals)) then
                    call fail("Quellnormalen der Haut gewählt, aber ein Primitiv mit Haut hat kein NORMAL")
                else if (.not. all(ieee_is_finite(normals))) then
                    call fail("NORMAL enthält nicht endliche Quellnormalen der Haut")
                end if
                if (len(error) > 0) return
            end if

            if (document%member(primitive, "indices") /= 0) then
                call content%read_indices(document%integer_value(document%member(primitive, "indices"), -1), local_indices, error)
                if (len(error) > 0) return
                if (any(local_indices < 0 .or. local_indices >= count)) then
                    call fail("Index verweist auf einen Eckpunkt, den es nicht gibt")
                    return
                end if
            else
                local_indices = [(int(v, c_int32_t), v = 0, count - 1)]
            end if
            ! Ein unvollständiges letztes Dreieck entfällt.
            local_indices = local_indices(:3 * (size(local_indices) / 3))
            if (size(local_indices) == 0) return

            ! Eckpunkte in Weltkoordinaten des Modells bringen.
            linear = world(1:3, 1:3)
            ! Normalen gehen mit der inversen Transponierten: Bei ungleichmäßiger Streckung stünden sie sonst schief.
            ! Die Matrix der Kofaktoren ist sie bis auf den Faktor der Determinante, deren Vorzeichen bleiben muss.
            turn = cofactors(linear) * sign(1.0_c_float, determinant(linear))
            allocate (local%vertices(FLOATS_PER_VERTEX, count))
            local%vertices = 0.0_c_float
            do v = 1, count
                local%vertices(1:3, v) = matmul(linear, positions(:, v)) + world(1:3, 4)
                if (allocated(normals)) then
                    if (use_source_normals .and. primitive_skin > 0) then
                        ! world ist bei Häuten Identität. Selbst matmul(I,n) würde Minusnull verändern.
                        local%vertices(4:6, v) = normals(:, v)
                    else
                        local%vertices(4:6, v) = normalize(matmul(turn, normals(:, v)))
                    end if
                end if
                if (allocated(texcoords)) local%vertices(7:8, v) = texcoords(:, v)
            end do

            ! Eine spiegelnde Transformation kehrt den Umlaufsinn um; dann zwei Ecken jedes Dreiecks tauschen.
            ! Bei gehaltenen Knoten steht die Spiegelung erst im Gerüst (world = Identität); dort trägt sie mirrored.
            ! Gehäutete Primitive bleiben aus: Ihre Eckpunkte bewegen die Gelenkmatrizen, nicht die Knotenmatrix.
            if ((determinant(linear) < 0.0_c_float) .neqv. (mirrored .and. primitive_skin == 0)) then
                do v = 2, size(local_indices), 3
                    swap = local_indices(v)
                    local_indices(v) = local_indices(v + 1)
                    local_indices(v + 1) = swap
                end do
            end if
            local%indices = local_indices
            if (.not. allocated(normals)) call compute_normals(local)

            base = vertex_count
            first_index = index_count
            material_index = document%integer_value(document%member(primitive, "material"), -1)
            file_sided = two_sided(material_index)
            sides = merge(2, 1, chosen_sides(material_index, file_sided))
            if (count > (huge(0) - vertex_count) / sides .or. &
                size(local%indices) > (huge(0) - index_count) / sides) then
                call fail("Netz überschreitet die darstellbare Größe")
                return
            end if
            call reserve(sides * count, sides * size(local%indices))
            vertices(:, vertex_count + 1:vertex_count + count) = local%vertices
            if (allocated(supplied) .and. .not. allocated(tangent_values)) then
                allocate(tangent_values(4, size(vertices, 2)))
                tangent_values = 0.0_c_float
            end if
            if (allocated(tangent_values)) then
                tangent_values(:, base + 1:base + count) = 0.0_c_float
                if (allocated(supplied)) then
                    do v = 1, count
                        tangent_values(1:3, base + v) = matmul(linear, supplied(1:3, v))
                        tangent_values(4, base + v) = sign(1.0_c_float, supplied(4, v)) * sign(1.0_c_float, determinant(linear))
                    end do
                end if
            end if
            if (.not. map_plain .and. .not. allocated(map_values)) then
                ! Bisherige Eckpunkte hatten keine eigene Wahl: Jede Karte nimmt ihre UV0.
                allocate (map_values(12, size(vertices, 2)))
                map_values = 0.0_c_float
                do v = 1, vertex_count
                    map_values(:, v) = [vertices(7:8, v), vertices(7:8, v), vertices(7:8, v), &
                                        vertices(7:8, v), vertices(7:8, v), vertices(7:8, v)]
                end do
            end if
            if (allocated(map_values)) call fill_map_uvs(base, count, map_plain, map_sets, map_linear, map_offsets, uv_one, uv_two)
            if (allocated(supplied) .and. target_count > 0 .and. .not. allocated(tangent_deltas)) then
                allocate(tangent_deltas(3, size(vertices, 2), MAX_MORPHS))
                tangent_deltas = 0.0_c_float
            end if
            if (allocated(tangent_deltas)) then
                tangent_deltas(:, base + 1:base + count, :) = 0.0_c_float
                if (allocated(supplied)) then
                    do t = 1, target_count
                        do v = 1, count
                            tangent_deltas(:, base + v, t) = matmul(linear, tangent_targets(:, v, t))
                        end do
                    end do
                end if
            end if
            ! Die Basis gehört zur Karte, die an der Stelle der Normalenkarte liest (ohne eigene: die Farbkarte).
            if (allocated(supplied) .and. .not. map_plain) then
                if (map_sets(MAP_NORMAL) >= 0) then
                    call follow_normal_transform(base, count, target_count, map_linear(:, :, MAP_NORMAL))
                else if (map_sets(MAP_BASE) >= 0) then
                    call follow_normal_transform(base, count, target_count, map_linear(:, :, MAP_BASE))
                end if
            end if
            ! Farben: Wer als Erster welche mitbringt, legt sie für alle an; Eckpunkte ohne sind weiß.
            if (allocated(colors) .and. .not. allocated(color_values)) then
                allocate (color_values(4, size(vertices, 2)))
                color_values = 1.0_c_float
            end if
            if (allocated(color_values)) then
                color_values(:, vertex_count + 1:vertex_count + count) = 1.0_c_float
                if (allocated(colors)) color_values(:, vertex_count + 1:vertex_count + count) = &
                    min(max(colors, 0.0_c_float), 1.0_c_float)
            end if
            if (allocated(seconds) .and. .not. allocated(second_values)) then
                allocate (second_values(2, size(vertices, 2)))
                second_values = 0.0_c_float
            end if
            if (allocated(second_values)) then
                second_values(:, vertex_count + 1:vertex_count + count) = 0.0_c_float
                if (allocated(seconds)) second_values(:, vertex_count + 1:vertex_count + count) = seconds
            end if
            if (use_uv_programs .and. .not. allocated(program_values)) then
                allocate (program_values(12, size(vertices, 2)))
                program_values = 0.0_c_float
            end if
            if (allocated(program_values)) then
                program_values(:, vertex_count + 1:vertex_count + count) = 0.0_c_float
                if (allocated(raw_one)) program_values(1:2, vertex_count + 1:vertex_count + count) = raw_one
                if (allocated(raw_two)) program_values(3:4, vertex_count + 1:vertex_count + count) = raw_two
                if (allocated(uv_color)) program_values(5:8, vertex_count + 1:vertex_count + count) = uv_color
                if (allocated(uv_normal)) program_values(9:11, vertex_count + 1:vertex_count + count) = uv_normal
            end if
            if (allocated(raw_attributes) .and. .not. allocated(attribute_values)) then
                allocate (attribute_values(16, size(vertices, 2)))
                attribute_values = 0.0_c_float
            end if
            if (allocated(attribute_values)) then
                attribute_values(:, vertex_count + 1:vertex_count + count) = 0.0_c_float
                if (allocated(raw_attributes)) attribute_values(:, vertex_count + 1:vertex_count + count) = raw_attributes
            end if
            if (target_count > 0 .and. .not. allocated(morph_values)) then
                allocate (morph_values(6, size(vertices, 2), MAX_MORPHS))
                morph_values = 0.0_c_float
            end if
            if (allocated(morph_values)) then
                morph_values(:, vertex_count + 1:vertex_count + count, :) = 0.0_c_float
                do t = 1, target_count
                    do v = 1, count
                        morph_values(1:3, vertex_count + v, t) = matmul(linear, deltas(1:3, v, t))
                        morph_values(4:6, vertex_count + v, t) = matmul(turn, deltas(4:6, v, t))
                    end do
                end do
                morph_count = max(morph_count, target_count)
            end if
            if (allocated(skin_values)) then
                skin_values(:, vertex_count + 1:vertex_count + count) = 0.0_c_float
                if (primitive_skin > 0) then
                    joint_count = document%count(document%member(document%element(document%member(root, "skins"), &
                                                                                  primitive_skin - 1), "joints"))
                    do v = 1, count
                        ! Gelenknummern auf den gültigen Bereich begrenzen; die Gewichte ergeben zusammen 1 (ohne raw_weights).
                        skin_values(1:4, vertex_count + v) = min(max(joints(:, v), 0.0_c_float), real(max(joint_count - 1, 0), c_float))
                        if (use_raw_weights) then
                            ! Wie geliefert, samt Summe (geprüft beim Lesen).
                            skin_values(5:8, vertex_count + v) = weights(:, v)
                            cycle
                        end if
                        total = sum(weights(:, v))
                        if (total > 0.0_c_float) then
                            skin_values(5:8, vertex_count + v) = weights(:, v) / total
                        else
                            skin_values(5, vertex_count + v) = 1.0_c_float
                        end if
                    end do
                end if
            end if
            indices(index_count + 1:index_count + size(local%indices)) = local%indices + int(base, c_int32_t)
            vertex_count = vertex_count + count
            index_count = index_count + size(local%indices)

            ! Doppelseitige Materialien: Rückseiten zeichnet die Engine nicht, also bekommt der Teil seine Dreiecke
            ! ein zweites Mal, mit umgekehrtem Umlauf und umgekehrten Normalen. Von jeder Seite ist dann genau eine
            ! Fassung zu sehen, mit dem Licht dieser Seite; Schatten und alles Weitere stimmen ohne Zutun.
            if (sides == 2) then
                vertices(:, vertex_count + 1:vertex_count + count) = vertices(:, base + 1:base + count)
                vertices(4:6, vertex_count + 1:vertex_count + count) = -vertices(4:6, base + 1:base + count)
                if (allocated(skin_values)) skin_values(:, vertex_count + 1:vertex_count + count) = &
                    skin_values(:, base + 1:base + count)
                if (allocated(color_values)) color_values(:, vertex_count + 1:vertex_count + count) = &
                    color_values(:, base + 1:base + count)
                if (allocated(second_values)) second_values(:, vertex_count + 1:vertex_count + count) = &
                    second_values(:, base + 1:base + count)
                if (allocated(map_values)) map_values(:, vertex_count + 1:vertex_count + count) = &
                    map_values(:, base + 1:base + count)
                ! Die Eingaben der UV-Programme bleiben auch auf der Rückseite unverändert (keine umgekehrte Normale).
                if (allocated(program_values)) program_values(:, vertex_count + 1:vertex_count + count) = &
                    program_values(:, base + 1:base + count)
                if (allocated(attribute_values)) attribute_values(:, vertex_count + 1:vertex_count + count) = &
                    attribute_values(:, base + 1:base + count)
                if (allocated(tangent_values)) then
                    tangent_values(:, vertex_count + 1:vertex_count + count) = tangent_values(:, base + 1:base + count)
                    tangent_values(4, vertex_count + 1:vertex_count + count) = -tangent_values(4, base + 1:base + count)
                end if
                if (allocated(tangent_deltas)) tangent_deltas(:, vertex_count + 1:vertex_count + count, :) = &
                    tangent_deltas(:, base + 1:base + count, :)
                if (allocated(morph_values)) then
                    morph_values(1:3, vertex_count + 1:vertex_count + count, :) = morph_values(1:3, base + 1:base + count, :)
                    morph_values(4:6, vertex_count + 1:vertex_count + count, :) = -morph_values(4:6, base + 1:base + count, :)
                end if
                ! Die umgekehrte Fassung steht im Teil vorn: Bei einem durchsichtigen Körper sind es die Flächen der
                ! abgewandten Seite, die vor denen der zugewandten ins Bild müssen.
                indices(index_count + 1:index_count + size(local%indices)) = indices(first_index + 1:index_count)
                do v = 1, size(local%indices), 3
                    indices(first_index + v) = local%indices(v) + int(vertex_count, c_int32_t)
                    indices(first_index + v + 1) = local%indices(v + 2) + int(vertex_count, c_int32_t)
                    indices(first_index + v + 2) = local%indices(v + 1) + int(vertex_count, c_int32_t)
                end do
                vertex_count = vertex_count + count
                index_count = index_count + size(local%indices)
            end if

            call add_part(first_index, sides * size(local%indices), material_index)
            parts(part_count)%sides = sides
            parts(part_count)%file_two_sided = file_sided
            if (use_uv_programs) then
                parts(part_count)%uv_present = present_inputs
                parts(part_count)%map_custom = custom_maps
                parts(part_count)%attribute_present = present_attributes
            end if
        end subroutine add_primitive

        ! Welche UV-Lage und welche feste Transformation jede Materialkarte des Materials material_index wählt
        ! (Folge MAP_*). sets ist -1 für Karten, die das Material nicht nennt oder die ohne full_materials ungelesen
        ! bleiben. Die Transformation folgt KHR_texture_transform, q = linear · uv + offsets mit
        ! linear = R(rotation) · S(scale): u' = cos r · sx · u + sin r · sy · v + ox, v' = -sin r · sx · u + cos r · sy · v + oy
        ! (Gegenuhrzeigersinn im Bild, v nach unten). Null und negative endliche Skalierungen bleiben, wie sie sind.
        ! plain: Jede genannte Karte nimmt UV0 ohne Transformation; dann bleibt der gewöhnliche Weg.
        subroutine map_choices(material_index, sets, linear, offsets, plain)
            integer, intent(in) :: material_index
            integer, intent(out) :: sets(MAP_KINDS)
            real(real64), intent(out) :: linear(2, 2, MAP_KINDS), offsets(2, MAP_KINDS)
            logical, intent(out) :: plain

            integer :: material, pbr, extension, k
            integer :: references(MAP_KINDS)
            character(len=:), allocatable :: material_name

            sets = -1
            linear = 0.0_real64
            linear(1, 1, :) = 1.0_real64
            linear(2, 2, :) = 1.0_real64
            offsets = 0.0_real64
            plain = .true.
            if (material_index < 0) return
            material = document%element(document%member(root, "materials"), material_index)
            if (material == 0) return
            material_name = document%string(document%member(material, "name"))
            pbr = document%member(material, "pbrMetallicRoughness")
            references = 0
            references(MAP_BASE) = document%member(pbr, "baseColorTexture")
            references(MAP_NORMAL) = document%member(material, "normalTexture")
            references(MAP_SURFACE) = document%member(pbr, "metallicRoughnessTexture")
            ! Glanz- und Emissionskarten liest die Engine nur mit full_materials.
            if (use_full_materials) then
                extension = document%member(document%member(material, "extensions"), "KHR_materials_specular")
                references(MAP_SPECULAR) = document%member(extension, "specularTexture")
                references(MAP_SPECULAR_COLOR) = document%member(extension, "specularColorTexture")
                references(MAP_EMISSIVE) = document%member(material, "emissiveTexture")
            end if
            do k = 1, MAP_KINDS
                if (references(k) == 0) cycle
                call read_choice(references(k), "Material „" // material_name // "“, " // trim(MAP_NAMES(k)), &
                                 sets(k), linear(:, :, k), offsets(:, k))
                if (len(error) > 0) return
                if (sets(k) /= 0 .or. linear(1, 1, k) /= 1.0_real64 .or. linear(2, 2, k) /= 1.0_real64 &
                    .or. linear(1, 2, k) /= 0.0_real64 .or. linear(2, 1, k) /= 0.0_real64 &
                    .or. any(offsets(:, k) /= 0.0_real64)) plain = .false.
            end do
        end subroutine map_choices

        ! Anfang einer Meldung über das Material material_index: „Material „Name“: eine Materialkarte “.
        function material_label(material_index) result(label)
            integer, intent(in) :: material_index
            character(len=:), allocatable :: label

            label = "Material „" // document%string(document%member(document%element(document%member(root, &
                    "materials"), material_index), "name")) // "“: eine Materialkarte "
        end function material_label

        ! Liest texCoord und KHR_texture_transform eines textureInfo (reference); Fehler nennen what.
        subroutine read_choice(reference, what, set, linear, offset)
            integer, intent(in) :: reference
            character(len=*), intent(in) :: what
            integer, intent(out) :: set
            real(real64), intent(out) :: linear(2, 2), offset(2)

            integer :: transform
            real(real64) :: scale(2), turn

            set = 0
            linear = reshape([1.0_real64, 0.0_real64, 0.0_real64, 1.0_real64], [2, 2])
            offset = 0.0_real64
            if (.not. coordinate_set(document%member(reference, "texCoord"), what, set)) return
            transform = document%member(document%member(reference, "extensions"), "KHR_texture_transform")
            if (transform == 0) return
            if (.not. coordinate_set(document%member(transform, "texCoord"), what, set)) return
            scale = 1.0_real64
            turn = 0.0_real64
            if (.not. number_pair(document%member(transform, "offset"), what // ": offset", offset)) return
            if (.not. number_pair(document%member(transform, "scale"), what // ": scale", scale)) return
            if (document%member(transform, "rotation") /= 0) then
                if (document%kind(document%member(transform, "rotation")) /= JSON_NUMBER) then
                    call fail(what // ": rotation ist keine Zahl")
                    return
                end if
                turn = document%number(document%member(transform, "rotation"), 0.0_real64)
                if (.not. ieee_is_finite(turn)) then
                    call fail(what // ": rotation ist nicht endlich")
                    return
                end if
            end if
            if (turn == 0.0_real64) then
                linear = reshape([scale(1), 0.0_real64, 0.0_real64, scale(2)], [2, 2])
            else
                linear(1, 1) = cos(turn) * scale(1)
                linear(1, 2) = sin(turn) * scale(2)
                linear(2, 1) = -sin(turn) * scale(1)
                linear(2, 2) = cos(turn) * scale(2)
            end if
        end subroutine read_choice

        ! Eine UV-Lage aus item (fehlt item, bleibt set): ganze Zahl von 0 bis 2.
        function coordinate_set(item, what, set) result(ok)
            integer, intent(in) :: item
            character(len=*), intent(in) :: what
            integer, intent(inout) :: set
            logical :: ok

            real(real64) :: value
            character(len=24) :: shown

            ok = .true.
            if (item == 0) return
            ok = .false.
            if (document%kind(item) /= JSON_NUMBER) then
                call fail(what // ": texCoord ist keine Zahl")
                return
            end if
            value = document%number(item, -1.0_real64)
            if (.not. ieee_is_finite(value) .or. value /= aint(value) .or. value < 0.0_real64 .or. value > 2.0_real64) then
                if (ieee_is_finite(value) .and. value == aint(value) .and. abs(value) < 1.0e9_real64) then
                    write (shown, '(i0)') nint(value)
                else
                    write (shown, '(g0)') value
                end if
                call fail(what // ": UV-Lage " // trim(adjustl(shown)) // " wird nicht unterstützt (0 bis 2)")
                return
            end if
            set = nint(value)
            ok = .true.
        end function coordinate_set

        ! Zwei endliche Zahlen aus item (fehlt item, bleiben values).
        function number_pair(item, what, values) result(ok)
            integer, intent(in) :: item
            character(len=*), intent(in) :: what
            real(real64), intent(inout) :: values(2)
            logical :: ok

            integer :: entry, n

            ok = .true.
            if (item == 0) return
            ok = .false.
            if (document%kind(item) /= JSON_ARRAY .or. document%count(item) /= 2) then
                call fail(what // " braucht zwei Zahlen")
                return
            end if
            entry = document%first(item)
            do n = 1, 2
                if (document%kind(entry) /= JSON_NUMBER) then
                    call fail(what // " braucht zwei Zahlen")
                    return
                end if
                values(n) = document%number(entry, 0.0_real64)
                if (.not. ieee_is_finite(values(n))) then
                    call fail(what // " ist nicht endlich")
                    return
                end if
                entry = document%next(entry)
            end do
            ok = .true.
        end function number_pair

        ! Liest die Texturkoordinaten name (TEXCOORD_1 oder TEXCOORD_2) eines Primitivs mit count Eckpunkten.
        subroutine read_map_set(attributes, name, count, label, values)
            integer, intent(in) :: attributes, count
            character(len=*), intent(in) :: name, label
            real(c_float), allocatable, intent(inout) :: values(:, :)

            if (document%member(attributes, name) == 0) then
                call fail(label // "verlangt " // name // ", das Primitiv hat keine")
                return
            end if
            call content%read_components(document%integer_value(document%member(attributes, name), -1), 2, &
                                         .true., values, error)
            if (len(error) == 0) then
                if (size(values, 2) /= count) call fail(name // " hat eine andere Anzahl als POSITION")
            end if
        end subroutine read_map_set

        ! Liest die Eingabe name (_UV_COLOR, _UV_NORMAL) als components Gleitkommazahlen je Eckpunkt; Anzahl
        ! ungleich POSITION oder nicht endliche Werte machen das Modell unladbar.
        subroutine read_input(attributes, name, components, count, values)
            integer, intent(in) :: attributes, components, count
            character(len=*), intent(in) :: name
            real(c_float), allocatable, intent(inout) :: values(:, :)

            call content%read_floats(document%integer_value(document%member(attributes, name), -1), components, &
                                     values, error)
            if (len(error) > 0) then
                error = name // ": " // error
                return
            end if
            if (size(values, 2) /= count) then
                call fail(name // " hat eine andere Anzahl als POSITION")
            else if (.not. all(ieee_is_finite(values))) then
                call fail(name // " enthält nicht endliche Werte")
            end if
        end subroutine read_input

        ! Schreibt für die count Eckpunkte ab base die Texturkoordinaten aller Materialkarten in map_values.
        ! UV0 steht schon in vertices(7:8); Primitive ohne eigene Wahl nehmen sie für jede Karte. Eine Karte, die
        ! die Datei nicht nennt (sets -1), folgt der Farbkarte: Was die Engine an ihre Stelle setzt (abgeleitete
        ! Normalen- und Oberflächenkarten, prozedurale Sätze), entsteht aus dem Farbbild oder passt zu ihm.
        subroutine fill_map_uvs(base, count, plain, sets, linear, offsets, uv_one, uv_two)
            integer, intent(in) :: base, count
            logical, intent(in) :: plain
            integer, intent(in) :: sets(MAP_KINDS)
            real(real64), intent(in) :: linear(2, 2, MAP_KINDS), offsets(2, MAP_KINDS)
            real(c_float), allocatable, intent(in) :: uv_one(:, :), uv_two(:, :)

            integer :: v, k, chosen
            real(real64) :: source(2)

            do v = 1, count
                do k = 1, MAP_KINDS
                    chosen = k
                    if (sets(k) < 0) chosen = MAP_BASE
                    if (plain .or. sets(chosen) < 0) then
                        map_values(2 * k - 1:2 * k, base + v) = vertices(7:8, base + v)
                        cycle
                    end if
                    select case (sets(chosen))
                    case (1)
                        source = real(uv_one(:, v), real64)
                    case (2)
                        source = real(uv_two(:, v), real64)
                    case default
                        source = real(vertices(7:8, base + v), real64)
                    end select
                    map_values(2 * k - 1:2 * k, base + v) = &
                        real(matmul(linear(:, :, chosen), source) + offsets(:, chosen), c_float)
                end do
            end do
        end subroutine fill_map_uvs

        ! Mitgelieferte Tangenten gehören nach glTF zur UV-Lage der Normalenkarte. Deren feste Transformation
        ! q = m · uv dreht, spiegelt oder streckt die Achsen des Bilds gegen diese Lage: T zeigt zu +u, B zu -v,
        ! also im Bild T' = (m22 T + m21 B) / det, B' = (m12 T + m11 B) / det. Gespeichert wird T' (normiert) mit
        ! dem Vorzeichen w, für das cross(N, T') · w zu B' zeigt; mesh.frag bleibt dafür unverändert. Ohne
        ! umkehrbare Matrix (Skalierung null) bleibt die Basis der Datei. Morph-Deltas der Tangenten folgen in
        ! erster Ordnung (B-Anteil aus der Ruhenormale).
        subroutine follow_normal_transform(base, count, target_count, m)
            integer, intent(in) :: base, count, target_count
            real(real64), intent(in) :: m(2, 2)

            integer :: v, t
            real(real64) :: det, n(3), tangent(3), bitangent(3), image_t(3), image_b(3), length, w, delta(3)

            if (.not. allocated(tangent_values)) return
            det = m(1, 1) * m(2, 2) - m(1, 2) * m(2, 1)
            if (det == 0.0_real64 .or. .not. ieee_is_finite(det)) return
            if (m(1, 1) == 1.0_real64 .and. m(2, 2) == 1.0_real64 .and. m(1, 2) == 0.0_real64 &
                .and. m(2, 1) == 0.0_real64) return
            do v = base + 1, base + count
                w = real(tangent_values(4, v), real64)
                if (w == 0.0_real64) cycle
                n = real(vertices(4:6, v), real64)
                tangent = real(tangent_values(1:3, v), real64)
                bitangent = cross64(n, tangent) * w
                image_t = (m(2, 2) * tangent + m(2, 1) * bitangent) / det
                image_b = (m(1, 2) * tangent + m(1, 1) * bitangent) / det
                length = sqrt(sum(image_t**2))
                if (length <= 0.0_real64 .or. .not. ieee_is_finite(length)) cycle
                tangent_values(1:3, v) = real(image_t / length, c_float)
                if (dot_product(cross64(n, image_t), image_b) < 0.0_real64) then
                    tangent_values(4, v) = -1.0_c_float
                else
                    tangent_values(4, v) = 1.0_c_float
                end if
                if (allocated(tangent_deltas)) then
                    do t = 1, target_count
                        delta = real(tangent_deltas(:, v, t), real64)
                        tangent_deltas(:, v, t) = real((m(2, 2) * delta + m(2, 1) * cross64(n, delta) * w) &
                                                       / (det * length), c_float)
                    end do
                end if
            end do
        end subroutine follow_normal_transform

        ! Ob das Material von beiden Seiten zu sehen sein soll. Maßgeblich ist doubleSided der Datei, mit einer
        ! Ausnahme: Blender setzt es beim Export für jedes Material, dem niemand das Verwerfen der Rückseiten
        ! eigens eingeschaltet hat, also fast immer. Für Dateien aus Blender gilt es deshalb nur bei durchsichtigen
        ! und ausgestanzten Materialien (Glas, Laub, Gitter). Die Eigenschaft two_sided am Material (true oder
        ! false) entscheidet in jedem Fall selbst.
        function two_sided(material_index) result(both)
            integer, intent(in) :: material_index
            logical :: both

            integer :: material, wish
            character(len=:), allocatable :: mode

            both = .false.
            if (material_index < 0) return
            material = document%element(document%member(root, "materials"), material_index)
            wish = document%member(document%member(material, "extras"), "two_sided")
            if (wish /= 0) then
                both = document%kind(wish) == JSON_TRUE
                if (document%kind(wish) == JSON_NUMBER) both = document%number(wish, 0.0_real64) /= 0.0_real64
                return
            end if
            if (document%kind(document%member(material, "doubleSided")) /= JSON_TRUE) return
            both = .true.
            if (index(document%string(document%member(document%member(root, "asset"), "generator")), "Blender") > 0) then
                mode = document%string(document%member(material, "alphaMode"))
                both = mode == "BLEND" .or. mode == "MASK"
            end if
        end function two_sided

        ! Die Regel set-model-two-sided des Modellpfads (Material vor Modell) geht der Datei vor.
        function chosen_sides(material_index, file_both) result(both)
            integer, intent(in) :: material_index
            logical, intent(in) :: file_both
            logical :: both

            integer :: material, wish
            character(len=:), allocatable :: name

            both = file_both
            if (.not. present(rules_path)) return
            name = ""
            if (material_index >= 0) then
                material = document%element(document%member(root, "materials"), material_index)
                if (material /= 0) name = document%string(document%member(material, "name"))
            end if
            wish = side_wish(rules_path, name)
            if (wish >= 0) both = wish == 1
        end function chosen_sides

        ! Sorgt für Platz für weitere Eckpunkte und Indizes.
        subroutine reserve(more_vertices, more_indices)
            integer, intent(in) :: more_vertices, more_indices

            real(c_float), allocatable :: larger_vertices(:, :), larger_morphs(:, :, :)
            integer(c_int32_t), allocatable :: larger_indices(:)

            if (vertex_count + more_vertices > size(vertices, 2)) then
                allocate (larger_vertices(FLOATS_PER_VERTEX, max(size(vertices, 2) + min(size(vertices, 2), huge(0) - size(vertices, 2)), &
                    vertex_count + more_vertices)))
                larger_vertices(:, :vertex_count) = vertices(:, :vertex_count)
                call move_alloc(larger_vertices, vertices)
                if (allocated(skin_values)) then
                    allocate (larger_vertices(8, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = skin_values(:, :vertex_count)
                    call move_alloc(larger_vertices, skin_values)
                end if
                if (allocated(color_values)) then
                    allocate (larger_vertices(4, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = color_values(:, :vertex_count)
                    call move_alloc(larger_vertices, color_values)
                end if
                if (allocated(second_values)) then
                    allocate (larger_vertices(2, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = second_values(:, :vertex_count)
                    call move_alloc(larger_vertices, second_values)
                end if
                if (allocated(tangent_values)) then
                    allocate(larger_vertices(4, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = tangent_values(:, :vertex_count)
                    call move_alloc(larger_vertices, tangent_values)
                end if
                if (allocated(map_values)) then
                    allocate(larger_vertices(12, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = map_values(:, :vertex_count)
                    call move_alloc(larger_vertices, map_values)
                end if
                if (allocated(program_values)) then
                    allocate(larger_vertices(12, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = program_values(:, :vertex_count)
                    call move_alloc(larger_vertices, program_values)
                end if
                if (allocated(attribute_values)) then
                    allocate(larger_vertices(16, size(vertices, 2)))
                    larger_vertices(:, :vertex_count) = attribute_values(:, :vertex_count)
                    call move_alloc(larger_vertices, attribute_values)
                end if
                if (allocated(tangent_deltas)) then
                    allocate(larger_morphs(3, size(vertices, 2), MAX_MORPHS))
                    larger_morphs(:, :vertex_count, :) = tangent_deltas(:, :vertex_count, :)
                    call move_alloc(larger_morphs, tangent_deltas)
                end if
                if (allocated(morph_values)) then
                    allocate (larger_morphs(6, size(vertices, 2), MAX_MORPHS))
                    larger_morphs(:, :vertex_count, :) = morph_values(:, :vertex_count, :)
                    call move_alloc(larger_morphs, morph_values)
                end if
            end if
            if (index_count + more_indices > size(indices)) then
                allocate (larger_indices(max(size(indices) + min(size(indices), huge(0) - size(indices)), &
                    index_count + more_indices)))
                larger_indices(:index_count) = indices(:index_count)
                call move_alloc(larger_indices, indices)
            end if
        end subroutine reserve

        ! Legt den Teil für einen Bereich der Indizes an und liest dessen Material (-1: keines, also weiß und deckend).
        subroutine add_part(first_index, count, material_index)
            integer, intent(in) :: first_index, count, material_index

            type(source_part), allocatable :: larger(:)
            character(len=:), allocatable :: alpha_mode
            real(c_float) :: factor(4)
            real(real64) :: emissive_power
            integer :: material, pbr, extensions, extension, height_texture
            character(len=:), allocatable :: height_error, height_path

            if (part_count == size(parts)) then
                allocate (larger(2 * part_count))
                larger(:part_count) = parts
                call move_alloc(larger, parts)
            end if
            part_count = part_count + 1
            associate (part => parts(part_count))
                part%first_index = first_index
                part%index_count = count
                part%material = ""
                part%texture_path = ""
                part%alpha_mode = ALPHA_OPAQUE
                part%node = current_node
                part%skin = primitive_skin

                material = document%element(document%member(root, "materials"), material_index)
                if (material == 0) return
                part%material = document%string(document%member(material, "name"))

                alpha_mode = document%string(document%member(material, "alphaMode"))
                if (alpha_mode == "BLEND") part%alpha_mode = ALPHA_BLEND
                if (alpha_mode == "MASK") then
                    ! Ausgestanzt: Die Form steckt im Alphakanal des Bildes (Laub, Gitter, Ketten).
                    part%alpha_mode = ALPHA_MASK
                    part%alpha_cutoff = real(document%number(document%member(material, "alphaCutoff"), 0.5_real64), c_float)
                end if

                pbr = document%member(material, "pbrMetallicRoughness")
                call read_occlusion(part, material, pbr)
                if (document%count(document%member(pbr, "baseColorFactor")) == 4) then
                    call read_numbers(document%member(pbr, "baseColorFactor"), factor)
                    part%base_color = factor(1:3)
                    part%opacity = factor(4)
                end if
                ! Ohne Angabe gelten in glTF beide Faktoren als 1.
                part%metallic = real(document%number(document%member(pbr, "metallicFactor"), 1.0_real64), c_float)
                part%roughness = real(document%number(document%member(pbr, "roughnessFactor"), 1.0_real64), c_float)
                if (document%count(document%member(material, "emissiveFactor")) == 3) then
                    call read_numbers(document%member(material, "emissiveFactor"), part%emissive)
                end if
                ! Derselbe ausdrückliche Importwunsch wie bei TANGENT; alte Materialien bleiben unverändert.
                if (use_full_materials) then
                    call read_texture(document%member(material, "emissiveTexture"), part%emissive_path, part%emissive_bytes)
                    extension = document%member(document%member(material, "extensions"), "KHR_materials_emissive_strength")
                    emissive_power = document%number(document%member(extension, "emissiveStrength"), 1.0_real64)
                    ! Vor dem Verengen prüfen, damit eine zu große JSON-Zahl keinen Floatüberlauf auslöst.
                    if (.not. ieee_is_finite(emissive_power)) emissive_power = 1.0_real64
                    if (emissive_power > real(huge(1.0_c_float), real64)) emissive_power = 1.0_real64
                    part%emissive_strength = real(max(0.0_real64, emissive_power), c_float)
                end if

                ! Mehr als das Grundmodell: Klarlack und Samtglanz nach den Erweiterungen von glTF, Streuung unter
                ! der Oberfläche als Durchscheinen (KHR_materials_diffuse_transmission) oder, weil Blender das je
                ! nach Version nicht schreibt, als eigene Eigenschaften des Materials (subsurface und
                ! subsurface_color unter extras).
                extensions = document%member(material, "extensions")
                part%unlit = document%member(extensions, "KHR_materials_unlit") /= 0
                extension = document%member(extensions, "KHR_materials_clearcoat")
                if (extension /= 0) then
                    part%coat = real(document%number(document%member(extension, "clearcoatFactor"), 0.0_real64), c_float)
                    part%coat_roughness = real(document%number(document%member(extension, "clearcoatRoughnessFactor"), &
                                                               0.0_real64), c_float)
                end if
                extension = document%member(extensions, "KHR_materials_sheen")
                if (extension /= 0) then
                    if (document%count(document%member(extension, "sheenColorFactor")) == 3) then
                        call read_numbers(document%member(extension, "sheenColorFactor"), part%sheen)
                    end if
                end if
                extension = document%member(extensions, "KHR_materials_anisotropy")
                if (extension /= 0) then
                    part%grain = real(document%number(document%member(extension, "anisotropyStrength"), 0.0_real64), c_float)
                    part%grain_turn = real(document%number(document%member(extension, "anisotropyRotation"), 0.0_real64), &
                                           c_float)
                end if
                extension = document%member(extensions, "KHR_materials_diffuse_transmission")
                if (extension /= 0) then
                    part%scatter = real(document%number(document%member(extension, "diffuseTransmissionFactor"), &
                                                        0.0_real64), c_float)
                    if (document%count(document%member(extension, "diffuseTransmissionColorFactor")) == 3) then
                        call read_numbers(document%member(extension, "diffuseTransmissionColorFactor"), part%scatter_color)
                    end if
                end if
                ! Glanzanteil des Nichtmetalls: Faktoren, lineare Stärke in Alpha und sRGB-Farbe.
                extension = document%member(extensions, "KHR_materials_specular")
                if (extension /= 0) then
                    part%specular = real(document%number(document%member(extension, "specularFactor"), 1.0_real64), c_float)
                    if (document%count(document%member(extension, "specularColorFactor")) == 3) then
                        call read_numbers(document%member(extension, "specularColorFactor"), part%specular_color)
                    end if
                    if (use_full_materials) then
                        call read_texture(document%member(extension, "specularTexture"), part%specular_path, part%specular_bytes)
                        call read_texture(document%member(extension, "specularColorTexture"), &
                                          part%specular_color_path, part%specular_color_bytes)
                    end if
                end if
                extension = document%member(material, "extras")
                if (extension /= 0) then
                    ! Dasselbe als einfache Eigenschaften, für Dateien aus Werkzeugen ohne die Erweiterung; wo beides
                    ! steht, gilt die Eigenschaft (wie bei subsurface).
                    if (document%member(extension, "specular") /= 0) then
                        part%specular = real(document%number(document%member(extension, "specular"), 1.0_real64), c_float)
                    end if
                    if (document%count(document%member(extension, "specular_color")) == 3) then
                        call read_numbers(document%member(extension, "specular_color"), part%specular_color)
                    end if
                    if (document%member(extension, "subsurface") /= 0) then
                        part%scatter = real(document%number(document%member(extension, "subsurface"), 0.0_real64), c_float)
                    end if
                    if (document%count(document%member(extension, "subsurface_color")) == 3) then
                        call read_numbers(document%member(extension, "subsurface_color"), part%scatter_color)
                    end if
                end if

                ! Mischart: glTF kennt nur Decken, Mischen und Ausstanzen; „addieren“ steht als Eigenschaft blend am
                ! Material.
                extension = document%member(document%member(material, "extras"), "blend")
                if (extension /= 0) part%additive = document%string(extension) == "add"
                call read_texture(document%member(pbr, "baseColorTexture"), part%texture_path, part%texture_bytes)
                ! Wandernde Textur (Wasser, Förderbänder): Eigenschaft uv_scroll am Material, zwei Zahlen je Sekunde.
                extension = document%member(document%member(material, "extras"), "uv_scroll")
                if (extension /= 0) call read_numbers(extension, part%uv_scroll)
                ! Lichtkarte: glTF hat dafür kein Feld; sie steht als Eigenschaft lightmap am Material, als Verweis
                ! auf eine Textur der Datei ({"index": n} oder nur die Zahl) oder als Pfad eines Bilds neben der Datei.
                extension = document%member(document%member(material, "extras"), "lightmap")
                if (extension /= 0) then
                    select case (document%kind(extension))
                    case (JSON_OBJECT)
                        call read_texture(extension, part%lightmap_path, part%lightmap_bytes)
                    case (JSON_NUMBER)
                        call read_texture_number(document%integer_value(extension, -1), part%lightmap_path, part%lightmap_bytes)
                    case (JSON_STRING)
                        if (len(document%string(extension)) > 0) part%lightmap_path = external_image(document%string(extension))
                    end select
                    part%lightmap_scale = real(document%number(document%member(document%member(material, "extras"), &
                                                                               "lightmap_scale"), 1.0_real64), c_float)
                end if
                ! Umgebungskarte: ebenso eine Eigenschaft am Material (environment), als Verweis auf eine Textur der
                ! Datei oder als Pfad eines Bilds neben ihr; dazu environment_strength und environment_mode ("add"
                ! oder "double").
                extension = document%member(document%member(material, "extras"), "environment")
                if (extension /= 0) then
                    select case (document%kind(extension))
                    case (JSON_OBJECT)
                        call read_texture(extension, part%environment_path, part%environment_bytes)
                    case (JSON_NUMBER)
                        call read_texture_number(document%integer_value(extension, -1), part%environment_path, &
                                                 part%environment_bytes)
                    case (JSON_STRING)
                        if (len(document%string(extension)) > 0) part%environment_path = external_image(document%string(extension))
                    end select
                    part%environment_strength = real(document%number(document%member(document%member(material, "extras"), &
                                                     "environment_strength"), 1.0_real64), c_float)
                    extension = document%member(document%member(material, "extras"), "environment_mode")
                    if (extension /= 0) then
                        select case (document%string(extension))
                        case ("double")
                            part%environment_mode = ENVIRONMENT_DOUBLE
                        case ("add")
                            part%environment_mode = ENVIRONMENT_ADD
                        case default
                            print '(3a)', "glTF: unbekannte Mischart der Umgebungskarte (", document%string(extension), &
                                "), es gilt add"
                        end select
                    end if
                end if
                part%normal_scale = real(document%number(document%member(document%member(material, "normalTexture"), &
                    "scale"), 1.0_real64), c_float)
                if (.not. ieee_is_finite(part%normal_scale)) part%normal_scale = 1.0_c_float
                extension=document%member(document%member(material,'extras'),'parallax')
                if(extension/=0) then
                    call read_height_extras(document,extension,part%height_parameters,part%height_encoding, &
                        part%height_wrap,height_path,height_texture,height_error,part%parallax_settings)
                    if(len(height_error)>0) then
                        call fail(height_error)
                        return
                    end if
                    if(height_texture>=0) then
                        call read_texture_number(height_texture,part%height_path,part%height_bytes)
                        if(len(part%height_path)==0) then
                            call fail('Höhe: ungültiger glTF-Texturverweis.')
                            return
                        end if
                    else
                        part%height_path = external_image(height_path)
                    end if
                end if
                call read_texture(document%member(material, "normalTexture"), part%normal_path, part%normal_bytes)
                call read_texture(document%member(pbr, "metallicRoughnessTexture"), part%surface_path, part%surface_bytes)
            end associate
        end subroutine add_part

        ! glTF occlusionTexture (Verdeckung aus dem Material): Kern-glTF, also unabhängig von full_materials. Gelesen
        ! werden Bild, Stärke (0..1, Vorgabe 1) und die wirksame UV-Wahl. Eine ungültige UV-Lage der Verdeckungskarte
        ! ist hier eine Meldung und kein Ladefehler: read_choice setzt sonst error, und das Modell wäre unladbar. ORM:
        ! Dasselbe Bild wie Rauheit/Metall, R trägt die Verdeckung schon. Eigenes Bild: nur bei gleicher wirksamer
        ! Wahl mischbar, weil die Karte an der UV der Oberflächenkarte gelesen wird.
        subroutine read_occlusion(part, material, pbr)
            type(source_part), intent(inout) :: part
            integer, intent(in) :: material, pbr

            integer :: reference, own_set, surface_set
            real(real64) :: own_linear(2, 2), own_offset(2), surface_linear(2, 2), surface_offset(2)
            character(len=:), allocatable :: surface_path, saved_error, material_name
            integer(c_int8_t), allocatable :: surface_bytes(:)
            real(real64) :: strength
            logical :: bad, same_choice

            reference = document%member(material, "occlusionTexture")
            if (reference == 0) return
            call read_texture(reference, part%occlusion_path, part%occlusion_bytes)
            strength = document%number(document%member(reference, "strength"), 1.0_real64)
            if (.not. ieee_is_finite(strength)) strength = 1.0_real64
            part%occlusion_strength = real(min(max(strength, 0.0_real64), 1.0_real64), c_float)
            if (len(part%occlusion_path) == 0) return
            material_name = document%string(document%member(material, "name"))

            ! Die Verdeckungskarte wird immer geprüft: Eine ungültige UV-Lage ist eine Meldung, kein Ladefehler.
            ! Wirksam wird die Lage aber nur mit RULE_MATERIAL_UVS; sonst liest jede Karte UV0 ohne Transformation,
            ! und nur die Bytes der Verdeckungskarte zählen.
            own_set = 0
            own_linear = reshape([1.0_real64, 0.0_real64, 0.0_real64, 1.0_real64], [2, 2])
            own_offset = 0.0_real64
            surface_set = 0
            surface_linear = own_linear
            surface_offset = 0.0_real64
            saved_error = error
            error = ""
            call read_choice(reference, "Material „" // material_name // "“, Verdeckungskarte", own_set, &
                             own_linear, own_offset)
            bad = len(error) > 0
            error = saved_error
            if (bad) then
                print '(4a)', "Material „", material_name, "“: ungültige UV-Lage der Verdeckungskarte, ", &
                    "sie wird nicht gelesen"
                return
            end if
            if (use_material_uvs) then
                saved_error = error
                error = ""
                call read_choice(document%member(pbr, "metallicRoughnessTexture"), &
                                 "Material „" // material_name // "“, Oberflächenkarte", surface_set, &
                                 surface_linear, surface_offset)
                error = saved_error
                same_choice = own_set == surface_set .and. all(own_linear == surface_linear) .and. &
                              all(own_offset == surface_offset)
            else
                own_set = 0
                own_linear = reshape([1.0_real64, 0.0_real64, 0.0_real64, 1.0_real64], [2, 2])
                own_offset = 0.0_real64
                same_choice = .true.
            end if
            call read_texture(document%member(pbr, "metallicRoughnessTexture"), surface_path, surface_bytes)
            if (len(surface_path) > 0 .and. same_choice .and. surface_path == part%occlusion_path .and. &
                (allocated(surface_bytes) .eqv. allocated(part%occlusion_bytes))) then
                ! Dieselbe Karte (am Bild, nicht am Texturindex): R ist bereits die Verdeckung.
                part%occlusion_orm = .true.
            else if (same_choice) then
                part%occlusion_mix = .true.
            else
                print '(4a)', "Material „", material_name, "“: Verdeckungskarte mit eigener UV-Lage ", &
                    "wird nicht gelesen (R der Oberflächenkarte folgt deren Wahl)"
            end if
        end subroutine read_occlusion

        ! Liest das Bild, auf das ein Texturverweis des Materials zeigt (reference ist der Knoten mit "index"):
        ! als Dateipfad oder, bei eingebetteten Bildern, als Bytes samt eindeutigem Namen. Ohne Bild bleibt path leer.
        subroutine read_texture(reference, path, bytes)
            integer, intent(in) :: reference
            character(len=:), allocatable, intent(inout) :: path
            integer(c_int8_t), allocatable, intent(inout) :: bytes(:)

            call read_texture_number(document%integer_value(document%member(reference, "index"), -1), path, bytes)
        end subroutine read_texture

        ! Dasselbe für die Textur mit der Nummer texture_index (ab 0).
        subroutine read_texture_number(texture_index, path, bytes)
            integer, intent(in) :: texture_index
            character(len=:), allocatable, intent(inout) :: path
            integer(c_int8_t), allocatable, intent(inout) :: bytes(:)

            character(len=:), allocatable :: uri
            character(len=16) :: number
            integer :: texture, image, image_index, view, buffer, offset, length

            path = ""
            texture = document%element(document%member(root, "textures"), texture_index)
            image_index = document%integer_value(document%member(texture, "source"), -1)
            image = document%element(document%member(root, "images"), image_index)
            if (image == 0) return

            write (number, '(i0)') image_index
            uri = document%string(document%member(image, "uri"))
            if (len(uri) > 0) then
                if (index(uri, "data:") == 1) then
                    if (decode_data_uri(uri, bytes)) then
                        path = source_name // "#image" // trim(number)
                    else
                        print '(a)', "Hinweis: in den glTF-Text eingebettetes Bild ist kein lesbares Base64 und wird ignoriert."
                    end if
                else
                    path = external_image(uri)
                end if
                return
            end if

            view = content%view_entry(document%integer_value(document%member(image, "bufferView"), -1))
            if (view == 0) return
            buffer = document%integer_value(document%member(view, "buffer"), -1)
            offset = document%integer_value(document%member(view, "byteOffset"), 0)
            length = document%integer_value(document%member(view, "byteLength"), 0)
            if (buffer < 0 .or. buffer > ubound(content%buffers, 1)) return
            if (.not. associated(content%buffers(buffer)%view)) return
            if (offset < 0 .or. length <= 0 .or. &
                int(offset, int64) + int(length, int64) > size(content%buffers(buffer)%view, kind=int64)) then
                print '(a)', "Hinweis: eingebettetes Bild reicht über das Ende des Puffers und wird ignoriert."
                return
            end if
            path = source_name // "#image" // trim(number)
            bytes = content%buffers(buffer)%view(offset + 1:offset + length)
        end subroutine read_texture_number

        function external_image(uri) result(path)
            character(len=*), intent(in) :: uri
            character(len=:), allocatable :: path

            if (verify_files) then
                path = asset_dependency_path(directory, uri, keep_name=.true., allow_missing=.true., &
                                             engine_assets_only=engine_assets_only)
            else
                path = directory // uri
            end if
        end function external_image

        subroutine fail(message)
            character(len=*), intent(in) :: message

            if (len(error) == 0) error = "glTF: " // message
        end subroutine fail

    end subroutine interpret_gltf

    ! Matrix der Kofaktoren: die Inverse mal der Determinante, transponiert.
    pure function cofactors(m) result(c)
        real(c_float), intent(in) :: m(3, 3)
        real(c_float) :: c(3, 3)

        c(1, :) = [m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2), m(2, 3) * m(3, 1) - m(2, 1) * m(3, 3), &
                   m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1)]
        c(2, :) = [m(1, 3) * m(3, 2) - m(1, 2) * m(3, 3), m(1, 1) * m(3, 3) - m(1, 3) * m(3, 1), &
                   m(1, 2) * m(3, 1) - m(1, 1) * m(3, 2)]
        c(3, :) = [m(1, 2) * m(2, 3) - m(1, 3) * m(2, 2), m(1, 3) * m(2, 1) - m(1, 1) * m(2, 3), &
                   m(1, 1) * m(2, 2) - m(1, 2) * m(2, 1)]
    end function cofactors

    pure function cross64(a, b) result(c)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross64

    pure function determinant(m) result(value)
        real(c_float), intent(in) :: m(3, 3)
        real(c_float) :: value

        value = m(1, 1) * (m(2, 2) * m(3, 3) - m(2, 3) * m(3, 2)) - m(1, 2) * (m(2, 1) * m(3, 3) - m(2, 3) * m(3, 1)) &
                + m(1, 3) * (m(2, 1) * m(3, 2) - m(2, 2) * m(3, 1))
    end function determinant

end module gltf_loader
