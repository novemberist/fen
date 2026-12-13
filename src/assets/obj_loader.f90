! Liest Modelle im Wavefront-OBJ-Format samt Materialdatei (MTL).
! Unterstützt: Positionen, Texturkoordinaten, Normalen, Flächen mit drei oder mehr Ecken, negative Indizes,
! mehrere Materialien pro Modell, je mit Grundfarbe (Kd), Deckkraft (d oder Tr), Farbtextur (map_Kd), Glanz (Ns
! oder die PBR-Angaben Pr für Rauheit und Pm für Metall), Eigenleuchten (Ke) und Normalenkarte (map_Bump, bump
! oder norm; so schreibt Blender sie).
! Nicht unterstützt: Linien, Kurven, Glättungsgruppen, weitere Texturarten (eine Höhenkarte unter map_Bump wird als
! Normalenkarte gedeutet).
module obj_loader
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: index_triple_map, only: triple_map
    use :: meshes, only: FLOATS_PER_VERTEX, compute_normals, mesh_data
    use :: model_source, only: source_model, source_part
    use :: project, only: asset_dependency_path, asset_source_directory
    use :: string_map_module, only: string_map
    implicit none
    private

    public :: obj_material, load_obj, parse_obj, parse_mtl
    integer(int64), parameter :: OBJ_TEXT_LIMIT = 256_int64 * 1024 * 1024

    type :: obj_material
        character(len=:), allocatable :: name
        character(len=:), allocatable :: texture        ! Pfad wie in der MTL-Datei; leer ohne map_Kd
        character(len=:), allocatable :: normal_map     ! ebenso; leer ohne map_Bump, bump oder norm
        real(c_float) :: base_color(3) = 1.0_c_float
        real(c_float) :: opacity = 1.0_c_float
        real(c_float) :: metallic = 0.0_c_float
        real(c_float) :: roughness = 0.5_c_float
        real(c_float) :: emissive(3) = 0.0_c_float
        logical :: roughness_given = .false.   ! Pr stand in der Datei und geht Ns vor
    end type obj_material

    ! Wachsender Puffer für Zahlen, die in Gruppen fester Breite kommen (z. B. drei pro Position).
    type :: float_rows
        real(c_float), allocatable :: values(:, :)
        integer :: count = 0
    contains
        procedure :: push => float_rows_push
    end type float_rows

    character(len=*), parameter :: WHITESPACE = " " // achar(9)

contains

    ! Lädt die OBJ-Datei path und, falls genannt, ihre Materialien. Bei Fehlern steht die Ursache in error.
    function load_obj(path, model, error) result(ok)
        character(len=*), intent(in) :: path
        type(source_model), intent(out) :: model
        character(len=:), allocatable, intent(out) :: error
        logical :: ok

        type(obj_material), allocatable :: materials(:)
        character(len=:), allocatable :: text, material_library, library_path, checked_path, problem, directory
        logical :: engine_assets_only, library_assets_only
        integer :: i, found

        ok = read_text_file(path, text)
        if (.not. ok) then
            error = "Datei nicht lesbar"
            return
        end if

        call parse_obj(text, model%mesh, material_library, model%parts, error)
        ok = len(error) == 0
        if (.not. ok .or. len(material_library) == 0) return

        ! Fehlende Materialien sind kein Grund, das Modell abzulehnen: Die Teile erscheinen dann weiß ohne Textur.
        directory = asset_source_directory(path, engine_assets_only)
        library_path = join_path(directory, material_library)
        checked_path = asset_dependency_path(directory, join_path("", material_library), engine_assets_only=engine_assets_only)
        if (len(checked_path) == 0) then
            print '(3a)', "Hinweis: Materialdatei nicht lesbar oder außerhalb der Projektwurzel (", library_path, ")"
            return
        end if
        if (.not. read_text_file(checked_path, text)) then
            print '(3a)', "Hinweis: Materialdatei nicht lesbar (", library_path, ")"
            return
        end if
        directory = asset_source_directory(library_path, library_assets_only)
        engine_assets_only = engine_assets_only .or. library_assets_only
        call parse_mtl(text, materials, problem)
        ! Eine Zahl ohne endlichen Wert (nan, inf, 1e999) kommt nicht ins Material: Die Zeile bleibt außen vor, und
        ! ein Hinweis nennt die erste mit Datei und Zeile.
        if (len(problem) > 0) print '(4a)', "Hinweis: ", library_path, ":", problem

        do i = 1, size(model%parts)
            found = material_index(materials, model%parts(i)%material)
            if (found == 0) then
                print '(4a)', "Hinweis: Material '", model%parts(i)%material, "' fehlt in ", library_path
                cycle
            end if
            model%parts(i)%base_color = materials(found)%base_color
            model%parts(i)%opacity = materials(found)%opacity
            model%parts(i)%metallic = materials(found)%metallic
            model%parts(i)%roughness = materials(found)%roughness
            model%parts(i)%emissive = materials(found)%emissive
            if (len(materials(found)%texture) > 0) then
                model%parts(i)%texture_path = asset_dependency_path(directory, &
                    join_path("", materials(found)%texture), keep_name=.true., allow_missing=.true., &
                    engine_assets_only=engine_assets_only)
            end if
            if (len(materials(found)%normal_map) > 0) then
                model%parts(i)%normal_path = asset_dependency_path(directory, &
                    join_path("", materials(found)%normal_map), keep_name=.true., allow_missing=.true., &
                    engine_assets_only=engine_assets_only)
            end if
        end do
    end function load_obj

    ! Nummer des Materials mit diesem Namen; ein leerer Name (Flächen vor dem ersten usemtl) meint das erste.
    pure function material_index(materials, name) result(found)
        type(obj_material), intent(in) :: materials(:)
        character(len=*), intent(in) :: name
        integer :: found

        integer :: i

        found = 0
        if (len(name) == 0) then
            found = min(1, size(materials))
            return
        end if
        do i = 1, size(materials)
            if (materials(i)%name == name .and. len(materials(i)%name) == len(name)) then
                found = i
                return
            end if
        end do
    end function material_index

    ! Wandelt den Text einer OBJ-Datei in ein Dreiecksnetz. error ist leer, wenn alles gelesen werden konnte,
    ! sonst steht dort die Ursache mit Zeilennummer. material_library ist leer, wenn die Datei keine nennt.
    ! parts nennt pro verwendetem Material den Bereich der Indizes; die Dreiecke sind danach sortiert.
    subroutine parse_obj(text, mesh, material_library, parts, error)
        character(len=*), intent(in) :: text
        type(mesh_data), intent(out) :: mesh
        character(len=:), allocatable, intent(out) :: material_library, error
        type(source_part), allocatable, intent(out) :: parts(:)

        type(float_rows) :: positions, texcoords, normals, vertices
        type(triple_map) :: vertex_of_corner
        integer(c_int32_t), allocatable :: indices(:)
        type(string_map) :: material_ids
        type(source_part), allocatable :: named(:)
        integer, allocatable :: triangle_material(:)
        integer :: index_count, line_number, line_start, line_end, first, last, material_count, current_material
        logical :: needs_normals

        material_library = ""
        error = ""
        allocate (indices(1024), triangle_material(512), named(8))
        index_count = 0
        material_count = 0
        current_material = 0
        needs_normals = .false.
        line_number = 0
        line_start = 1

        do while (line_start <= len(text) .and. len(error) == 0)
            line_end = index(text(line_start:), new_line("a"))
            line_end = merge(line_start + line_end - 2, len(text), line_end > 0)
            line_number = line_number + 1
            call handle_line(text(line_start:line_end))
            line_start = line_end + 2
        end do
        if (len(error) > 0) return

        if (index_count == 0) then
            error = "keine Flächen gefunden"
            return
        end if
        mesh%vertices = vertices%values(:, :vertices%count)
        call group_by_material()
        if (needs_normals) call compute_normals(mesh)

    contains

        subroutine handle_line(line)
            character(len=*), intent(in) :: line

            real(c_float) :: numbers(3)
            integer :: status

            call trim_bounds(line, first, last)
            if (last < first) return

            select case (keyword(line(first:last)))
            case ("v")
                read (line(first + 1:last), *, iostat=status) numbers
                if (status /= 0) then
                    call fail("Position braucht drei Zahlen")
                    return
                end if
                call positions%push(numbers)
            case ("vt")
                ! Eine dritte Koordinate ist erlaubt und wird ignoriert.
                read (line(first + 2:last), *, iostat=status) numbers(1:2)
                if (status /= 0) then
                    call fail("Texturkoordinate braucht zwei Zahlen")
                    return
                end if
                ! OBJ zählt v von unten, die Engine von oben.
                call texcoords%push([numbers(1), 1.0_c_float - numbers(2)])
            case ("vn")
                read (line(first + 2:last), *, iostat=status) numbers
                if (status /= 0) then
                    call fail("Normale braucht drei Zahlen")
                    return
                end if
                call normals%push(numbers)
            case ("f")
                call handle_face(line(first + 1:last))
            case ("mtllib")
                if (len(material_library) == 0) material_library = rest_of_line(line(first + 6:last))
            case ("usemtl")
                current_material = material_id(rest_of_line(line(first + 6:last)))
            end select
        end subroutine handle_line

        ! Nummer des Materials mit diesem Namen; neue Namen bekommen die nächste Nummer.
        function material_id(name) result(id)
            character(len=*), intent(in) :: name
            integer :: id

            type(source_part), allocatable :: larger(:)

            if (material_ids%find(name, id)) return
            if (material_count == size(named)) then
                allocate (larger(2 * size(named)))
                larger(:material_count) = named(:material_count)
                call move_alloc(larger, named)
            end if
            material_count = material_count + 1
            named(material_count)%material = name
            named(material_count)%texture_path = ""
            call material_ids%set(name, material_count)
            id = material_count
        end function material_id

        ! Sortiert die Dreiecke nach Material (Reihenfolge innerhalb eines Materials bleibt) und trägt in parts
        ! die Bereiche ein. Materialien ohne Flächen entfallen.
        subroutine group_by_material()
            integer, allocatable :: index_sizes(:), next_index(:)
            integer :: triangle_count, id, triangle, target, used

            triangle_count = index_count / 3
            allocate (index_sizes(material_count), next_index(material_count))
            index_sizes = 0
            do triangle = 1, triangle_count
                id = triangle_material(triangle)
                index_sizes(id) = index_sizes(id) + 3
            end do
            allocate (mesh%indices(index_count), parts(count(index_sizes > 0)))
            target = 0
            used = 0
            do id = 1, material_count
                if (index_sizes(id) == 0) cycle
                used = used + 1
                parts(used) = named(id)
                parts(used)%first_index = target
                parts(used)%index_count = index_sizes(id)
                next_index(id) = target
                target = target + index_sizes(id)
            end do
            do triangle = 1, triangle_count
                id = triangle_material(triangle)
                target = next_index(id)
                mesh%indices(target + 1:target + 3) = indices(3 * triangle - 2:3 * triangle)
                next_index(id) = target + 3
            end do
        end subroutine group_by_material

        ! Zerlegt eine Fläche fächerförmig in Dreiecke: (1, 2, 3), (1, 3, 4), ...
        subroutine handle_face(corners)
            character(len=*), intent(in) :: corners

            integer :: position, token_start, token_end, corner_count, vertex, first_vertex, previous_vertex

            position = 1
            corner_count = 0
            first_vertex = 0
            previous_vertex = 0
            do
                call next_token(corners, position, token_start, token_end)
                if (token_end < token_start) exit
                vertex = vertex_for(corners(token_start:token_end))
                if (len(error) > 0) return
                corner_count = corner_count + 1
                if (corner_count == 1) first_vertex = vertex
                if (corner_count >= 3) call push_triangle(first_vertex, previous_vertex, vertex)
                previous_vertex = vertex
            end do
            if (corner_count < 3) call fail("Fläche braucht mindestens drei Ecken")
        end subroutine handle_face

        ! Liefert den Vertex (ab 0 gezählt) zu einer Ecke der Form v, v/vt, v//vn oder v/vt/vn.
        function vertex_for(corner) result(vertex)
            character(len=*), intent(in) :: corner
            integer :: vertex

            real(c_float) :: assembled(FLOATS_PER_VERTEX)
            integer :: key(3), slash1, slash2
            logical :: valid, added

            vertex = 0
            key = 0
            slash1 = index(corner, "/")
            if (slash1 == 0) then
                valid = parse_index(corner, positions%count, key(1))
            else
                slash2 = index(corner(slash1 + 1:), "/")
                slash2 = merge(slash1 + slash2, len(corner) + 1, slash2 > 0)
                valid = parse_index(corner(:slash1 - 1), positions%count, key(1))
                if (valid .and. slash2 > slash1 + 1) valid = parse_index(corner(slash1 + 1:slash2 - 1), texcoords%count, key(2))
                if (valid .and. slash2 < len(corner)) valid = parse_index(corner(slash2 + 1:), normals%count, key(3))
            end if
            if (.not. valid .or. key(1) == 0) then
                call fail("ungültige Ecke '" // corner // "'")
                return
            end if

            vertex = vertex_of_corner%find_or_add(key, vertices%count + 1, added) - 1
            if (added) then
                assembled = 0.0_c_float
                assembled(1:3) = positions%values(:, key(1))
                if (key(3) > 0) assembled(4:6) = normals%values(:, key(3))
                if (key(2) > 0) assembled(7:8) = texcoords%values(:, key(2))
                call vertices%push(assembled)
            end if
            if (key(3) == 0) needs_normals = .true.
        end function vertex_for

        subroutine push_triangle(a, b, c)
            integer, intent(in) :: a, b, c

            integer(c_int32_t), allocatable :: larger(:)
            integer, allocatable :: larger_materials(:)

            if (index_count + 3 > size(indices)) then
                allocate (larger(2 * size(indices)))
                larger(:index_count) = indices(:index_count)
                call move_alloc(larger, indices)
            end if
            if (index_count / 3 == size(triangle_material)) then
                allocate (larger_materials(2 * size(triangle_material)))
                larger_materials(:index_count / 3) = triangle_material(:index_count / 3)
                call move_alloc(larger_materials, triangle_material)
            end if
            ! Flächen vor dem ersten usemtl gehören zu einem Material ohne Namen.
            if (current_material == 0) current_material = material_id("")
            indices(index_count + 1:index_count + 3) = int([a, b, c], c_int32_t)
            index_count = index_count + 3
            triangle_material(index_count / 3) = current_material
        end subroutine push_triangle

        subroutine fail(message)
            character(len=*), intent(in) :: message

            character(len=16) :: number

            write (number, '(i0)') line_number
            error = "Zeile " // trim(number) // ": " // message
        end subroutine fail

    end subroutine parse_obj

    ! Liest alle Materialien einer MTL-Datei in der Reihenfolge der Datei.
    ! problem (freiwillig): die erste übergangene Zeile mit einer Zahl ohne endlichen Wert („N: …“ mit der Zeilennummer,
    ! der Aufrufer setzt den Pfad davor), sonst leer.
    subroutine parse_mtl(text, materials, problem)
        character(len=*), intent(in) :: text
        type(obj_material), allocatable, intent(out) :: materials(:)
        character(len=:), allocatable, intent(out), optional :: problem

        type(obj_material), allocatable :: larger(:)
        integer :: line_start, line_end, first, last, status, count, line_number
        real(c_float) :: color(3), number

        allocate (materials(8))
        count = 0
        line_start = 1
        line_number = 0
        if (present(problem)) problem = ""

        do while (line_start <= len(text))
            line_end = index(text(line_start:), new_line("a"))
            line_end = merge(line_start + line_end - 2, len(text), line_end > 0)
            line_number = line_number + 1
            call trim_bounds(text(line_start:line_end), first, last)
            if (last >= first) then
                first = line_start + first - 1
                last = line_start + last - 1
                select case (keyword(text(first:last)))
                case ("newmtl")
                    if (count == size(materials)) then
                        allocate (larger(2 * count))
                        larger(:count) = materials
                        call move_alloc(larger, materials)
                    end if
                    count = count + 1
                    materials(count)%name = rest_of_line(text(first + 6:last))
                    materials(count)%texture = ""
                    materials(count)%normal_map = ""
                case ("Kd")
                    read (text(first + 2:last), *, iostat=status) color
                    if (status == 0) call refuse_infinite(color)
                    if (status == 0 .and. count > 0) materials(count)%base_color = color
                case ("d")
                    read (text(first + 1:last), *, iostat=status) number
                    if (status == 0) call refuse_infinite([number])
                    if (status == 0 .and. count > 0) materials(count)%opacity = number
                case ("Tr")
                    ! Tr ist die Durchsichtigkeit, also das Gegenstück zu d.
                    read (text(first + 2:last), *, iostat=status) number
                    if (status == 0) call refuse_infinite([number])
                    if (status == 0 .and. count > 0) materials(count)%opacity = 1.0_c_float - number
                case ("Ns")
                    ! Glanzexponent von 0 bis 1000. Blender schreibt ihn als (1 - Rauheit)**2 * 1000.
                    read (text(first + 2:last), *, iostat=status) number
                    if (status == 0) call refuse_infinite([number])
                    if (status == 0 .and. count > 0) then
                        if (.not. materials(count)%roughness_given) then
                            materials(count)%roughness = 1.0_c_float - sqrt(min(max(number, 0.0_c_float), 1000.0_c_float) &
                                                                            / 1000.0_c_float)
                        end if
                    end if
                case ("Pr")
                    read (text(first + 2:last), *, iostat=status) number
                    if (status == 0) call refuse_infinite([number])
                    if (status == 0 .and. count > 0) then
                        materials(count)%roughness = number
                        materials(count)%roughness_given = .true.
                    end if
                case ("Pm")
                    read (text(first + 2:last), *, iostat=status) number
                    if (status == 0) call refuse_infinite([number])
                    if (status == 0 .and. count > 0) materials(count)%metallic = number
                case ("Ke")
                    read (text(first + 2:last), *, iostat=status) color
                    if (status == 0) call refuse_infinite(color)
                    if (status == 0 .and. count > 0) materials(count)%emissive = color
                case ("map_Bump", "map_bump", "bump", "norm")
                    ! Blender schreibt Normalenkarten als map_Bump. Eine echte Höhenkarte unter diesem Namen würde
                    ! falsch gedeutet; das Format unterscheidet beides nicht.
                    if (count > 0) materials(count)%normal_map = last_token(text(first:last))
                case ("map_Kd")
                    if (count > 0) materials(count)%texture = last_token(text(first + 6:last))
                end select
            end if
            line_start = line_end + 2
        end do
        materials = materials(:count)

    contains

        ! Eine gelesene Zahl ohne endlichen Wert macht die Zeile ungültig (status), wie eine unlesbare.
        subroutine refuse_infinite(values)
            real(c_float), intent(in) :: values(:)

            character(len=16) :: digits

            if (all(ieee_is_finite(values))) return
            status = 1
            if (present(problem)) then
                if (len(problem) == 0) then
                    write (digits, '(i0)') line_number
                    problem = trim(digits) // ": Zahl ohne endlichen Wert, Zeile übergangen"
                end if
            end if
        end subroutine refuse_infinite
    end subroutine parse_mtl

    ! Liest eine ganze Datei als Text.
    function read_text_file(path, text) result(ok)
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: text
        logical :: ok

        integer :: unit, status
        integer(int64) :: file_size

        text = ""
        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        ok = status == 0
        if (.not. ok) return
        inquire (unit=unit, size=file_size, iostat=status)
        if (status == 0) then
            if (file_size < 0 .or. file_size > OBJ_TEXT_LIMIT) status = 1
        end if
        if (status == 0) then
            deallocate (text)
            allocate (character(len=int(file_size)) :: text, stat=status)
            if (status == 0 .and. file_size > 0) read (unit, iostat=status) text
        end if
        close (unit)
        ok = status == 0
        if (.not. ok) text = ""
    end function read_text_file

    ! Hängt einen relativen Pfad an ein Verzeichnis; absolute Pfade bleiben, Rückstriche werden Schrägstriche.
    pure function join_path(directory, relative) result(path)
        character(len=*), intent(in) :: directory, relative
        character(len=:), allocatable :: path

        integer :: i

        path = relative
        do i = 1, len(path)
            if (path(i:i) == "\") path(i:i) = "/"
        end do
        if (len(path) > 0) then
            if (path(1:1) /= "/") path = directory // path
        end if
    end function join_path

    ! Grenzen des Inhalts einer Zeile ohne Leerraum, Zeilenende-Zeichen und Kommentar. last < first: nichts da.
    pure subroutine trim_bounds(line, first, last)
        character(len=*), intent(in) :: line
        integer, intent(out) :: first, last

        last = index(line, "#") - 1
        if (last < 0) last = len(line)
        do while (last >= 1)
            if (scan(line(last:last), WHITESPACE // achar(13)) == 0) exit
            last = last - 1
        end do
        first = verify(line(:last), WHITESPACE)
        if (first == 0) first = last + 1
    end subroutine trim_bounds

    ! Erstes Wort einer Zeile ohne führenden Leerraum.
    pure function keyword(line) result(word)
        character(len=*), intent(in) :: line
        character(len=:), allocatable :: word

        integer :: length

        length = scan(line, WHITESPACE) - 1
        if (length < 0) length = len(line)
        word = line(:length)
    end function keyword

    ! Inhalt hinter einem Schlüsselwort ohne umgebenden Leerraum (Namen dürfen Leerzeichen enthalten).
    pure function rest_of_line(text) result(rest)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: rest

        integer :: first

        first = verify(text, WHITESPACE)
        if (first == 0) then
            rest = ""
        else
            rest = text(first:)
        end if
    end function rest_of_line

    ! Letztes Wort einer Zeile; bei map_Kd stehen davor gelegentlich Optionen.
    pure function last_token(text) result(token)
        character(len=*), intent(in) :: text
        character(len=:), allocatable :: token

        token = text(scan(text, WHITESPACE, back=.true.) + 1:)
    end function last_token

    ! Sucht ab position das nächste Wort. token_end < token_start: keines mehr da.
    pure subroutine next_token(text, position, token_start, token_end)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: position
        integer, intent(out) :: token_start, token_end

        integer :: offset

        token_start = len(text) + 1
        token_end = len(text)
        if (position > len(text)) return
        offset = verify(text(position:), WHITESPACE)
        if (offset == 0) then
            position = len(text) + 1
            return
        end if
        token_start = position + offset - 1
        offset = scan(text(token_start:), WHITESPACE)
        token_end = merge(token_start + offset - 2, len(text), offset > 0)
        position = token_end + 1
    end subroutine next_token

    ! Liest einen OBJ-Index: positiv zählt ab 1, negativ vom Ende her (-1 ist der zuletzt gelesene Eintrag).
    ! Liefert .false. bei Schreibfehlern, bei 0 und bei Indizes außerhalb von 1..count.
    function parse_index(text, count, resolved) result(valid)
        character(len=*), intent(in) :: text
        integer, intent(in) :: count
        integer, intent(out) :: resolved
        logical :: valid

        integer :: i, digit, start
        logical :: negative

        resolved = 0
        valid = .false.
        if (len(text) == 0) return
        negative = text(1:1) == "-"
        start = merge(2, 1, negative)
        if (start > len(text)) return
        do i = start, len(text)
            digit = iachar(text(i:i)) - iachar("0")
            if (digit < 0 .or. digit > 9) return
            ! Mehr als neun Stellen wären ohnehin außerhalb jedes Modells und würden überlaufen.
            if (i - start >= 9) return
            resolved = 10 * resolved + digit
        end do
        if (negative) resolved = count + 1 - resolved
        valid = resolved >= 1 .and. resolved <= count
        if (.not. valid) resolved = 0
    end function parse_index

    subroutine float_rows_push(self, row)
        class(float_rows), intent(inout) :: self
        real(c_float), intent(in) :: row(:)

        real(c_float), allocatable :: larger(:, :)

        if (.not. allocated(self%values)) allocate (self%values(size(row), 1024))
        if (self%count == size(self%values, 2)) then
            allocate (larger(size(row), 2 * self%count))
            larger(:, :self%count) = self%values
            call move_alloc(larger, self%values)
        end if
        self%count = self%count + 1
        self%values(:, self%count) = row
    end subroutine float_rows_push

end module obj_loader
