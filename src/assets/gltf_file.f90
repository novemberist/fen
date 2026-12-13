! Inhalt einer glTF-Datei, wie der Lader ihn braucht: die Datei selbst (binär als .glb oder als JSON-Text), ihre
! Puffer (eigene Dateien, der Binärabschnitt oder als Base64 in den Text eingebettet) und das Lesen der Accessoren
! daraus (Gleitkommazahlen, Gelenke und Gewichte, Indizes). Was die Zahlen bedeuten, weiß gltf_loader.
!
! Dateien kommen auch aus selbst geschriebenen Umwandlern und können unvollständig oder kaputt sein: Jede Lage und
! Länge wird gegen ihren Puffer und ihren bufferView geprüft (ohne Überlauf, in 64 Bit gerechnet), und ein Accessor
! muss den Typ haben, den der Lader erwartet. Was nicht passt, ist ein Fehler mit Ursache statt eines Lesens
! daneben.
module gltf_file
    use :: files, only: read_binary_file
    use :: project, only: asset_dependency_path
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_int16_t, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: json
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_BUFFERS, LOAD_TIME_GLTF
    implicit none
    private

    public :: byte_buffer, gltf_content, read_gltf_file, split_glb, decode_data_uri, list_entries

    integer(c_int32_t), parameter :: GLB_MAGIC = 1179937895_c_int32_t    ! "glTF"
    integer(int64), parameter :: GLTF_FILE_LIMIT = 2_int64 * 1024**3 - 2
    integer(c_int32_t), parameter :: CHUNK_JSON = 1313821514_c_int32_t   ! "JSON"
    integer(c_int32_t), parameter :: CHUNK_BINARY = 5130562_c_int32_t    ! "BIN" und ein Nullbyte
    integer, parameter :: COMPONENT_UNSIGNED_BYTE = 5121, COMPONENT_UNSIGNED_SHORT = 5123
    integer, parameter :: COMPONENT_UNSIGNED_INT = 5125, COMPONENT_FLOAT = 5126

    ! Ein Puffer der Datei: view zeigt auf seine Bytes, entweder auf den Binärabschnitt der GLB-Datei (ohne Kopie;
    ! bei großen Szenen wird sie für jedes Mesh einzeln befragt) oder auf own, den Inhalt einer eigenen Datei.
    type :: byte_buffer
        integer(c_int8_t), pointer :: view(:) => null()
        integer(c_int8_t), allocatable :: own(:)
    end type byte_buffer

    ! Die zerlegte Beschreibung (gehört dem Aufrufer), ihr Wurzelknoten und die Puffer, auf die sie verweist
    ! (gezählt ab 0 wie in der Datei). Fehler landen im Argument error; ist es schon gesetzt, bleibt es stehen.
    type :: gltf_content
        type(json_document), pointer :: document => null()
        integer :: root = 0
        type(byte_buffer), allocatable :: buffers(:)
        ! Verzeichnisse der Listen accessors und bufferViews (Nummer ab 0 zu Eintrag; gehören dem Aufrufer, siehe
        ! list_entries). Ohne sie zählt sich jeder Zugriff vom Anfang der Liste durch: In einer Welt mit
        ! hunderttausend Accessoren kostete das je Modell rund zehn Millisekunden.
        integer, pointer :: accessor_ids(:) => null(), view_ids(:) => null()
    contains
        procedure :: accessor_entry
        procedure :: view_entry
        procedure :: load_buffers
        procedure :: read_floats
        procedure :: read_components
        procedure :: read_indices
    end type gltf_content

contains

    ! Die Einträge einer Liste der Beschreibung der Reihe nach, mit Grenzen ab 0; leer, wenn array keine Liste ist.
    subroutine list_entries(document, array, ids)
        type(json_document), intent(in) :: document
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

    ! Der Accessor mit dieser Nummer (ab 0); 0, wenn es ihn nicht gibt.
    pure function accessor_entry(self, number) result(id)
        class(gltf_content), intent(in) :: self
        integer, intent(in) :: number
        integer :: id

        if (associated(self%accessor_ids)) then
            id = 0
            if (number >= 0 .and. number < size(self%accessor_ids)) id = self%accessor_ids(lbound(self%accessor_ids, 1) + number)
        else
            id = self%document%element(self%document%member(self%root, "accessors"), number)
        end if
    end function accessor_entry

    ! Der bufferView mit dieser Nummer (ab 0); 0, wenn es ihn nicht gibt.
    pure function view_entry(self, number) result(id)
        class(gltf_content), intent(in) :: self
        integer, intent(in) :: number
        integer :: id

        if (associated(self%view_ids)) then
            id = 0
            if (number >= 0 .and. number < size(self%view_ids)) id = self%view_ids(lbound(self%view_ids, 1) + number)
        else
            id = self%document%element(self%document%member(self%root, "bufferViews"), number)
        end if
    end function view_entry

    ! Liest eine .glb- oder .gltf-Datei und trennt die JSON-Beschreibung vom Binärabschnitt (Länge 0, wenn es
    ! keinen gibt).
    subroutine read_gltf_file(path, json_text, binary, error)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: json_text, error
        integer(c_int8_t), allocatable, intent(out) :: binary(:)

        integer(c_int8_t), allocatable :: file(:)

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_GLTF)
        if (.not. read_binary_file(path, file, GLTF_FILE_LIMIT)) then
            error = "Datei nicht lesbar"
            json_text = ""
            allocate (binary(0))
            return
        end if
        call split_glb(file, json_text, binary, error)
    end subroutine read_gltf_file

    ! Trennt den Inhalt einer Datei in JSON-Beschreibung und Binärabschnitt: bei .glb nach ihren Abschnitten, sonst
    ! ist alles JSON.
    subroutine split_glb(file, json_text, binary, error)
        integer(c_int8_t), intent(in) :: file(:)
        character(len=:), allocatable, intent(out) :: json_text, error
        integer(c_int8_t), allocatable, intent(out) :: binary(:)

        integer :: position, chunk_length
        integer(c_int32_t) :: header(3), chunk_header(2)

        error = ""
        json_text = ""
        allocate (binary(0))
        if (size(file) < 12) then
            json_text = bytes_to_text(file)
            return
        end if
        header = transfer(file(1:12), header)
        if (header(1) == GLB_MAGIC) then
            if (header(2) /= 2) then
                error = "GLB-Version wird nicht unterstützt (nur 2)"
            else
                ! Hinter dem Kopf folgen Abschnitte aus Länge, Art und Daten: erst JSON, dann höchstens einmal binär.
                json_text = ""
                position = 12
                do while (position <= size(file) - 8)
                    chunk_header = transfer(file(position + 1:position + 8), chunk_header)
                    chunk_length = int(chunk_header(1))
                    if (chunk_length < 0 .or. chunk_length > size(file) - position - 8) then
                        error = "GLB-Abschnitt reicht über das Dateiende"
                        exit
                    end if
                    if (chunk_header(2) == CHUNK_JSON) then
                        json_text = bytes_to_text(file(position + 9:position + 8 + chunk_length))
                    else if (chunk_header(2) == CHUNK_BINARY) then
                        binary = file(position + 9:position + 8 + chunk_length)
                    end if
                    position = position + 8 + chunk_length
                end do
                if (len(error) == 0 .and. len(json_text) == 0) error = "GLB ohne JSON-Abschnitt"
            end if
        else
            json_text = bytes_to_text(file)
        end if
    end subroutine split_glb

    ! Sucht die Puffer zusammen: binary ist der Binärabschnitt der GLB-Datei, directory das Verzeichnis, in dem
    ! ausgelagerte Puffer liegen. binary muss so lange bestehen wie dieser Inhalt.
    subroutine load_buffers(self, binary, directory, error, engine_assets_only)
        class(gltf_content), intent(inout), target :: self
        integer(c_int8_t), intent(in), target :: binary(:)
        character(len=*), intent(in) :: directory
        logical, optional, intent(in) :: engine_assets_only
        character(len=:), allocatable, intent(inout) :: error

        character(len=:), allocatable :: uri, path
        integer :: list, buffer, number

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_BUFFERS)
        list = self%document%member(self%root, "buffers")
        allocate (self%buffers(0:max(0, self%document%count(list) - 1)))
        buffer = self%document%first(list)
        number = 0
        do while (buffer /= 0)
            uri = self%document%string(self%document%member(buffer, "uri"))
            if (len(uri) == 0) then
                ! Ein Puffer ohne Adresse ist der Binärabschnitt der GLB-Datei.
                self%buffers(number)%view => binary
            else if (index(uri, "data:") == 1) then
                ! In den Text eingebettet, als Base64 (so schreiben viele Umwandler eine einzelne .gltf-Datei).
                if (.not. decode_data_uri(uri, self%buffers(number)%own)) then
                    call fail(error, "eingebetteter Puffer (data:-URI) ist kein lesbares Base64")
                    return
                end if
                self%buffers(number)%view => self%buffers(number)%own
            else
                path = asset_dependency_path(directory, uri, engine_assets_only=engine_assets_only)
                if (len(path) == 0) then
                    call fail(error, "Puffer nicht lesbar oder außerhalb der Projektwurzel: " // directory // uri)
                    return
                end if
                if (.not. read_binary_file(path, self%buffers(number)%own, GLTF_FILE_LIMIT)) then
                    call fail(error, "Puffer nicht lesbar: " // directory // uri)
                    return
                end if
                self%buffers(number)%view => self%buffers(number)%own
            end if
            number = number + 1
            buffer = self%document%next(buffer)
        end do
    end subroutine load_buffers

    ! Findet zu einem Accessor den Puffer, die Stelle des ersten Elements, den Abstand der Elemente und ihre Zahl.
    ! element_bytes ist die Größe eines Elements, wanted sein Typ (SCALAR, VEC2 ...); ein Accessor mit anderem Typ
    ! ist ein Fehler. Alle Elemente müssen in ihrem bufferView und dieser in seinem Puffer liegen.
    subroutine locate_accessor(self, accessor_index, element_bytes, wanted, accessor, buffer, start, stride, count, error)
        class(gltf_content), intent(in) :: self
        character(len=:), allocatable, intent(inout) :: error
        integer, intent(in) :: accessor_index, element_bytes
        character(len=*), intent(in) :: wanted
        integer, intent(out) :: accessor, buffer, start, stride, count

        character(len=:), allocatable :: kind
        integer :: view
        integer(int64) :: view_start, view_length, accessor_start, last_byte

        buffer = 0
        start = 0
        stride = 0
        count = 0
        accessor = self%accessor_entry(accessor_index)
        if (accessor == 0) then
            call fail(error, "Verweis auf einen Accessor, den es nicht gibt")
            return
        end if
        if (self%document%member(accessor, "sparse") /= 0) then
            call fail(error, "dünn besetzte Accessoren werden nicht unterstützt")
            return
        end if
        kind = self%document%string(self%document%member(accessor, "type"))
        if (kind /= wanted) then
            call fail(error, "Accessor hat den Typ " // kind // ", erwartet " // wanted)
            return
        end if
        view = self%view_entry(self%document%integer_value(self%document%member(accessor, "bufferView"), -1))
        if (view == 0) then
            call fail(error, "Accessor ohne gültigen bufferView")
            return
        end if
        buffer = self%document%integer_value(self%document%member(view, "buffer"), -1)
        if (buffer < 0 .or. buffer > ubound(self%buffers, 1)) then
            call fail(error, "Verweis auf einen Puffer, den es nicht gibt")
            return
        end if
        ! Ohne Liste buffers gibt es trotzdem den Platz 0, aber ohne Inhalt.
        if (.not. associated(self%buffers(buffer)%view)) then
            call fail(error, "Verweis auf einen Puffer, den es nicht gibt")
            return
        end if
        view_start = self%document%integer_value(self%document%member(view, "byteOffset"), 0)
        view_length = self%document%integer_value(self%document%member(view, "byteLength"), -1)
        accessor_start = self%document%integer_value(self%document%member(accessor, "byteOffset"), 0)
        stride = self%document%integer_value(self%document%member(view, "byteStride"), 0)
        if (stride == 0) stride = element_bytes
        count = self%document%integer_value(self%document%member(accessor, "count"), 0)
        if (count <= 0 .or. view_start < 0 .or. view_length < 0 .or. accessor_start < 0 .or. stride < element_bytes) then
            call fail(error, "Accessor oder bufferView mit ungültigen Angaben")
            return
        end if
        if (view_start + view_length > size(self%buffers(buffer)%view, kind=int64)) then
            call fail(error, "bufferView reicht über das Ende des Puffers")
            return
        end if
        last_byte = accessor_start + int(count - 1, int64) * int(stride, int64) + element_bytes
        if (last_byte > view_length) then
            call fail(error, "Accessor reicht über das Ende des Puffers oder seines bufferView")
            return
        end if
        start = int(view_start + accessor_start)
    end subroutine locate_accessor

    ! Liest einen Accessor mit Gleitkommazahlen: values(components, Anzahl).
    subroutine read_floats(self, accessor_index, components, values, error)
        class(gltf_content), intent(in) :: self
        character(len=:), allocatable, intent(inout) :: error
        integer, intent(in) :: accessor_index, components
        real(c_float), allocatable, intent(out) :: values(:, :)

        integer :: accessor, buffer, start, stride, count, element, offset

        call locate_accessor(self, accessor_index, 4 * components, type_name(components), accessor, buffer, start, stride, &
                             count, error)
        if (len(error) > 0) return
        if (self%document%integer_value(self%document%member(accessor, "componentType"), 0) /= COMPONENT_FLOAT) then
            call fail(error, "Attribut ist nicht als Gleitkommazahl gespeichert (nicht unterstützt)")
            return
        end if
        allocate (values(components, count))
        if (stride == 4 * components) then
            ! Dicht gepackt (besonders Abläufe): dieselben Bytes in Fortran-Spaltenfolge als ein Block statt
            ! einer TRANSFER-Allokation je Schlüsselbild. locate_accessor hat den gesamten Bereich geprüft.
            values = reshape(transfer(self%buffers(buffer)%view(start + 1:start + 4 * components * count), &
                                      [0.0_c_float]), [components, count])
        else
            do element = 1, count
                offset = start + (element - 1) * stride
                values(:, element) = transfer(self%buffers(buffer)%view(offset + 1:offset + 4 * components), values(:, element))
            end do
        end if
    end subroutine read_floats

    ! Liest einen Accessor mit components Zahlen je Element als Gleitkommazahlen, gleich ob er sie als solche oder
    ! als vorzeichenlose Bytes oder Zwei-Byte-Zahlen speichert. as_fraction teilt ganze Zahlen durch ihren
    ! Höchstwert (so speichert glTF Gewichte); sonst bleiben sie, wie sie sind (Gelenknummern).
    subroutine read_components(self, accessor_index, components, as_fraction, values, error)
        class(gltf_content), intent(in) :: self
        character(len=:), allocatable, intent(inout) :: error
        integer, intent(in) :: accessor_index, components
        logical, intent(in) :: as_fraction
        real(c_float), allocatable, intent(out) :: values(:, :)

        integer :: accessor, buffer, start, stride, count, element, offset, component, width, c
        integer(c_int16_t) :: short

        accessor = self%accessor_entry(accessor_index)
        component = self%document%integer_value(self%document%member(accessor, "componentType"), 0)
        select case (component)
        case (COMPONENT_UNSIGNED_BYTE); width = 1
        case (COMPONENT_UNSIGNED_SHORT); width = 2
        case (COMPONENT_FLOAT); width = 4
        case default
            call fail(error, "Gelenke oder Gewichte in einem nicht unterstützten Zahlentyp")
            return
        end select
        call locate_accessor(self, accessor_index, width * components, type_name(components), accessor, buffer, start, &
                             stride, count, error)
        if (len(error) > 0) return

        allocate (values(components, count))
        associate (bytes => self%buffers(buffer)%view)
            do element = 1, count
                offset = start + (element - 1) * stride
                select case (width)
                case (1)
                    do c = 1, components
                        values(c, element) = real(iand(int(bytes(offset + c), c_int32_t), 255_c_int32_t), c_float)
                    end do
                    if (as_fraction) values(:, element) = values(:, element) / 255.0_c_float
                case (2)
                    do c = 1, components
                        short = transfer(bytes(offset + 2 * c - 1:offset + 2 * c), short)
                        values(c, element) = real(iand(int(short, c_int32_t), 65535_c_int32_t), c_float)
                    end do
                    if (as_fraction) values(:, element) = values(:, element) / 65535.0_c_float
                case (4)
                    values(:, element) = transfer(bytes(offset + 1:offset + 4 * components), values(:, element))
                end select
            end do
        end associate
    end subroutine read_components

    ! Liest einen Accessor mit Indizes (8, 16 oder 32 Bit ohne Vorzeichen; 32 Bit ab 2 hoch 31 kommen negativ an
    ! und gelten dem Lader als ungültig).
    subroutine read_indices(self, accessor_index, values, error)
        class(gltf_content), intent(in) :: self
        character(len=:), allocatable, intent(inout) :: error
        integer, intent(in) :: accessor_index
        integer(c_int32_t), allocatable, intent(out) :: values(:)

        integer :: accessor, buffer, start, stride, count, element, offset, component, width
        integer(c_int16_t) :: short

        accessor = self%accessor_entry(accessor_index)
        component = self%document%integer_value(self%document%member(accessor, "componentType"), 0)
        select case (component)
        case (COMPONENT_UNSIGNED_BYTE); width = 1
        case (COMPONENT_UNSIGNED_SHORT); width = 2
        case (COMPONENT_UNSIGNED_INT); width = 4
        case default
            call fail(error, "Indizes in einem nicht unterstützten Zahlentyp")
            return
        end select
        call locate_accessor(self, accessor_index, width, "SCALAR", accessor, buffer, start, stride, count, error)
        if (len(error) > 0) return

        allocate (values(count))
        associate (bytes => self%buffers(buffer)%view)
            do element = 1, count
                offset = start + (element - 1) * stride
                select case (width)
                case (1)
                    ! Fortran kennt keine vorzeichenlosen Zahlen; die Maske macht aus -1 wieder 255.
                    values(element) = iand(int(bytes(offset + 1), c_int32_t), 255_c_int32_t)
                case (2)
                    short = transfer(bytes(offset + 1:offset + 2), short)
                    values(element) = iand(int(short, c_int32_t), 65535_c_int32_t)
                case (4)
                    values(element) = transfer(bytes(offset + 1:offset + 4), values(element))
                end select
            end do
        end associate
    end subroutine read_indices

    ! Name des Accessor-Typs mit so vielen Zahlen je Element.
    pure function type_name(components) result(name)
        integer, intent(in) :: components
        character(len=:), allocatable :: name

        select case (components)
        case (1); name = "SCALAR"
        case (2); name = "VEC2"
        case (3); name = "VEC3"
        case (4); name = "VEC4"
        case (16); name = "MAT4"
        case default; name = "?"
        end select
    end function type_name

    ! Inhalt einer data:-URI mit Base64 (data:[Art];base64,...). Falsch, wenn sie kein Base64 ist oder Zeichen
    ! außerhalb des Alphabets enthält.
    function decode_data_uri(uri, bytes) result(ok)
        character(len=*), intent(in) :: uri
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        logical :: ok

        character(len=*), parameter :: ALPHABET = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
        integer :: comma, i, value, bits, count, digit, byte

        ok = .false.
        allocate (bytes(0))
        comma = index(uri, ",")
        if (comma == 0 .or. index(uri(:comma), ";base64") == 0) return
        deallocate (bytes)
        allocate (bytes(3 * ((len(uri) - comma) / 4) + 3))
        value = 0
        bits = 0
        count = 0
        do i = comma + 1, len(uri)
            if (uri(i:i) == "=") exit
            digit = index(ALPHABET, uri(i:i)) - 1
            if (digit < 0) return
            value = ior(shiftl(iand(value, 65535), 6), digit)
            bits = bits + 6
            if (bits >= 8) then
                bits = bits - 8
                byte = iand(shiftr(value, bits), 255)
                count = count + 1
                bytes(count) = int(merge(byte - 256, byte, byte > 127), c_int8_t)
            end if
        end do
        bytes = bytes(:count)
        ok = .true.
    end function decode_data_uri

    subroutine fail(error, message)
        character(len=:), allocatable, intent(inout) :: error
        character(len=*), intent(in) :: message

        if (len(error) == 0) error = "glTF: " // message
    end subroutine fail

    pure function bytes_to_text(bytes) result(text)
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=:), allocatable :: text

        allocate (character(len=size(bytes)) :: text)
        text = transfer(bytes, text)
    end function bytes_to_text

end module gltf_file
