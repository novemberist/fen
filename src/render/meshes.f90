! Dreiecksnetze: die Daten im Hauptspeicher (mesh_data) und ihre Kopie in GPU-Buffern (gpu_mesh).
module meshes
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int32_t, c_loc, c_null_ptr, &
                                           c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: gpu_helpers, only: create_buffer_from
    use :: math3d, only: cross, normalize
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: mesh_data, gpu_mesh, upload_mesh, release_mesh, compute_normals
    ! Netz aus dem Skript: Kern ohne Gerät und Hochladen je Bild.
    public :: interleave_vertices, weld_points, welded_normals, indices_valid, mesh_hull
    public :: create_vertex_transfer, upload_vertices, replace_index_buffer, replace_extras

    ! So viele Verformungen (Morph-Targets) führt ein Modell höchstens; ihre Gewichte reisen je Exemplar als eine
    ! Matrix mit.
    integer, parameter, public :: MAX_MORPHS = 16

    ! Layout eines Vertex: Position (3), Normale (3), Texturkoordinate (2).
    integer, parameter, public :: FLOATS_PER_VERTEX = 8
    integer, parameter, public :: FLOAT_BYTES = 4
    integer, parameter, public :: INDEX_BYTES = 4

    type :: mesh_data
        real(c_float), allocatable :: vertices(:, :)       ! (FLOATS_PER_VERTEX, Anzahl Vertices)
        integer(c_int32_t), allocatable :: indices(:)      ! je drei pro Dreieck, ab 0 gezählt
        ! Nur bei Modellen mit Haut über Knochen: pro Vertex vier Gelenknummern (ab 0, als Gleitkommazahl) und
        ! vier Gewichte. Vertices ohne Haut haben überall 0.
        real(c_float), allocatable :: skin(:, :)           ! (8, Anzahl Vertices)
        ! Nur mit set-model-skin-weights :raw: Die Gewichte sind die gelieferten, nicht auf Summe 1 normiert.
        logical :: raw_skin = .false.
        ! Nur bei Modellen mit Eckpunktfarben: je Vertex rot, grün, blau (linear) und Deckkraft; sie multiplizieren
        ! die Farbe des Materials.
        real(c_float), allocatable :: colors(:, :)         ! (4, Anzahl Vertices)
        ! Nur bei Modellen mit Lichtkarte: je Vertex die zweite Texturkoordinate, die in die Lichtkarte zeigt.
        real(c_float), allocatable :: second_uv(:, :)      ! (2, Anzahl Vertices)
        ! Nur bei Modellen mit Verformungen: je Verformung und Vertex, um wie viel sich Ort (1:3) und Normale (4:6)
        ! bei vollem Gewicht ändern.
        real(c_float), allocatable :: morphs(:, :, :)      ! (6, Anzahl Vertices, Anzahl Verformungen)
        ! Nur bei ausdrücklich aktiviertem glTF-Import; w=0 kennzeichnet Primitive mit Ableitungsbasis.
        real(c_float), allocatable :: tangents(:, :)       ! (4, Anzahl Vertices)
        real(c_float), allocatable :: tangent_morphs(:, :, :) ! (3, Anzahl Vertices, Anzahl Verformungen)
        ! Nur mit set-model-material-uvs und einer Wahl, die von UV0 ohne Transformation abweicht: je Vertex
        ! die fertig transformierte Texturkoordinate jeder Materialkarte, paarweise in der Folge MAP_* (gltf_loader):
        ! Farbe, Normale, Oberfläche, Glanzstärke, Glanzfarbe, Emission.
        real(c_float), allocatable :: map_uvs(:, :)         ! (12, Anzahl Vertices)
        ! Nur bei Modellen mit UV-Programmen: je Vertex TEXCOORD_1 und TEXCOORD_2 roh, die wirksame Farbe
        ! (_UV_COLOR) und die wirksame Normale (_UV_NORMAL, vierter Wert 0); fehlende Werte null.
        real(c_float), allocatable :: program_inputs(:, :)  ! (12, Anzahl Vertices)
        ! Nur bei Modellen, deren Materialregeln rohe Attribute lesen: je Vertex _MP_0.._MP_3 unverändert
        ! (vier Vierer hintereinander, fehlende null).
        real(c_float), allocatable :: program_attributes(:, :)  ! (16, Anzahl Vertices)
    end type mesh_data

    type :: gpu_mesh
        type(c_ptr) :: vertex_buffer = c_null_ptr
        type(c_ptr) :: index_buffer = c_null_ptr
        type(c_ptr) :: skin_buffer = c_null_ptr            ! Gelenke und Gewichte; nur bei Modellen mit Haut
        integer :: index_count = 0
        ! Was der Vertex-Shader über die Nummer des Eckpunkts liest (shaders/morph.glsl): erst, wenn es welche gibt,
        ! die Farbe je Eckpunkt, dann die zweite Texturkoordinate, dann je Verformung und Eckpunkt zwei Vierer (Ort,
        ! Normale), optional dahinter Tangenten und deren Morph-Deltas, dann je Eckpunkt drei Vierer mit den
        ! Texturkoordinaten der Materialkarten, dann je Eckpunkt drei Vierer mit den Eingaben der UV-Programme, zuletzt
        ! je Eckpunkt vier Vierer mit den rohen Attributen _MP_0.._MP_3. c_null_ptr ohne all das.
        type(c_ptr) :: extras_buffer = c_null_ptr
        logical :: colored = .false.
        logical :: tangented = .false.
        logical :: tangent_morphed = .false.
        ! Nur mit Tangenten und ausdrücklicher Angabe je Modell: B = cross(N, T) · interpoliertes w.
        logical :: tangent_interpolated = .false.
        ! Nur gehäutete Aufträge; Abstand vom letzten Posenplatz zum Weltmatrixträger.
        logical :: weighted_skin_normals = .false.
        logical :: skin_directions = .false. ! Programm-Attribute mit Haut, unabhängig vom Normalenoperator.
        integer :: skin_world_back = 0
        logical :: mapped = .false.                        ! mit zweiter Texturkoordinate
        logical :: uv_maps = .false.                       ! mit eigener Texturkoordinate je Materialkarte (map_uvs)
        logical :: uv_inputs = .false.                     ! mit Eingaben der UV-Programme (program_inputs)
        logical :: attributes = .false.                    ! mit rohen Attributen _MP_k (program_attributes)
        integer :: morph_count = 0
        integer :: vertex_count = 0
        ! So viele Bytes belegt das Netz in seinen Buffern (ohne Gerät: so viele wären es).
        integer(int64) :: bytes = 0
    end type gpu_mesh

    ! Bytes aller Netze, die gerade hochgeladen sind: für Messungen des Speichers (Streaming).
    integer(int64), public, protected :: resident_mesh_bytes = 0

contains

    ! Kopiert das Netz in GPU-Buffer. Bei Fehlern ist index_count 0 und beide Buffer sind c_null_ptr.
    ! Ohne Gerät (Betrieb ohne Grafik, --headless) gibt es keine Buffer, aber index_count wie nach einem Erfolg.
    function upload_mesh(device, data) result(mesh)
        type(c_ptr), intent(in) :: device
        type(mesh_data), intent(in), target :: data
        type(gpu_mesh) :: mesh

        real(c_float), allocatable, target :: extras(:, :)
        integer :: count, tangent_count, uv_count, input_count, attribute_count

        if (size(data%indices) == 0 .or. size(data%vertices) == 0) return
        count = size(data%vertices, 2)
        mesh%vertex_count = count
        if (allocated(data%tangents)) mesh%tangented = size(data%tangents, 2) == count
        if (mesh%tangented .and. allocated(data%tangent_morphs)) mesh%tangent_morphed = .true.
        if (allocated(data%colors)) mesh%colored = size(data%colors, 2) == count
        if (allocated(data%morphs)) then
            if (size(data%morphs, 2) == count) then
                call limit_miss("Modellverformungen", size(data%morphs, 3) - MAX_MORPHS, MAX_MORPHS)
                mesh%morph_count = min(size(data%morphs, 3), MAX_MORPHS)
            end if
        end if
        if (allocated(data%second_uv)) mesh%mapped = size(data%second_uv, 2) == count
        if (allocated(data%map_uvs)) mesh%uv_maps = size(data%map_uvs, 1) == 12 .and. size(data%map_uvs, 2) == count
        tangent_count = merge(count, 0, mesh%tangented) + merge(count * mesh%morph_count, 0, mesh%tangent_morphed)
        uv_count = merge(3 * count, 0, mesh%uv_maps)
        if (allocated(data%program_inputs)) mesh%uv_inputs = size(data%program_inputs, 1) == 12 .and. &
                                                             size(data%program_inputs, 2) == count
        input_count = merge(3 * count, 0, mesh%uv_inputs)
        if (allocated(data%program_attributes)) mesh%attributes = size(data%program_attributes, 1) == 16 .and. &
                                                                   size(data%program_attributes, 2) == count
        attribute_count = merge(4 * count, 0, mesh%attributes)
        mesh%bytes = int(4 * FLOAT_BYTES, int64) * (tangent_count + uv_count + input_count + attribute_count) &
                     + int(size(data%vertices), int64) * FLOAT_BYTES &
                     + int(size(data%indices), int64) * INDEX_BYTES
        if (allocated(data%skin)) mesh%bytes = mesh%bytes + int(size(data%skin), int64) * FLOAT_BYTES
        if (mesh%colored .or. mesh%mapped .or. mesh%morph_count > 0 .or. mesh%tangented) then
            mesh%bytes = mesh%bytes + int(4 * FLOAT_BYTES, int64) * (merge(count, 0, mesh%colored) &
                                      + merge(count, 0, mesh%mapped) + 2 * count * mesh%morph_count)
        end if
        if (.not. c_associated(device)) then
            mesh%index_count = size(data%indices)
            resident_mesh_bytes = resident_mesh_bytes + mesh%bytes
            return
        end if
        if (mesh%colored .or. mesh%mapped .or. mesh%morph_count > 0 .or. mesh%tangented .or. mesh%uv_maps &
            .or. mesh%uv_inputs .or. mesh%attributes) then
            call pack_extras(data, mesh, extras)
            mesh%extras_buffer = create_buffer_from(device, SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ, c_loc(extras), &
                                                    size(extras) * FLOAT_BYTES)
            if (.not. c_associated(mesh%extras_buffer)) then
                mesh%attributes = .false.
                mesh%uv_inputs = .false.
                mesh%uv_maps = .false.
                mesh%tangented = .false.
                mesh%tangent_morphed = .false.
                mesh%mapped = .false.
                mesh%colored = .false.
                mesh%morph_count = 0
            end if
        end if
        mesh%vertex_buffer = create_buffer_from(device, SDL_GPU_BUFFERUSAGE_VERTEX, c_loc(data%vertices), &
                                                size(data%vertices) * FLOAT_BYTES)
        mesh%index_buffer = create_buffer_from(device, SDL_GPU_BUFFERUSAGE_INDEX, c_loc(data%indices), &
                                               size(data%indices) * INDEX_BYTES)
        if (allocated(data%skin)) then
            mesh%skin_buffer = create_buffer_from(device, SDL_GPU_BUFFERUSAGE_VERTEX, c_loc(data%skin), &
                                                  size(data%skin) * FLOAT_BYTES)
        end if
        if (c_associated(mesh%vertex_buffer) .and. c_associated(mesh%index_buffer) &
            .and. (c_associated(mesh%skin_buffer) .or. .not. allocated(data%skin))) then
            mesh%index_count = size(data%indices)
            resident_mesh_bytes = resident_mesh_bytes + mesh%bytes
        else
            mesh%bytes = 0
            call release_mesh(device, mesh)
        end if
    end function upload_mesh

    ! Packt, was der Vertex-Shader über die Nummer des Eckpunkts liest (Folge in gpu_mesh%extras_buffer), nach den
    ! Kennzeichen von mesh. Von upload_mesh und replace_extras benutzt, damit beide dieselben Bytes schreiben.
    subroutine pack_extras(data, mesh, extras)
        type(mesh_data), intent(in) :: data
        type(gpu_mesh), intent(in) :: mesh
        real(c_float), allocatable, intent(out) :: extras(:, :)

        integer :: count, first, target_index, tail, tangent_count, uv_count, input_count, attribute_count, v

        count = mesh%vertex_count
        tangent_count = merge(count, 0, mesh%tangented) + merge(count * mesh%morph_count, 0, mesh%tangent_morphed)
        uv_count = merge(3 * count, 0, mesh%uv_maps)
        input_count = merge(3 * count, 0, mesh%uv_inputs)
        attribute_count = merge(4 * count, 0, mesh%attributes)
        first = merge(count, 0, mesh%colored) + merge(count, 0, mesh%mapped)
        tail = first + 2 * count * mesh%morph_count
        allocate (extras(4, tail + tangent_count + uv_count + input_count + attribute_count))
        extras = 0.0_c_float
        if (mesh%colored) extras(:, :count) = data%colors
        if (mesh%mapped) extras(1:2, first - count + 1:first) = data%second_uv
        do target_index = 1, mesh%morph_count
            extras(1:3, first + 2 * count * (target_index - 1) + 1:first + 2 * count * target_index:2) = &
                data%morphs(1:3, :, target_index)
            extras(1:3, first + 2 * count * (target_index - 1) + 2:first + 2 * count * target_index:2) = &
                data%morphs(4:6, :, target_index)
        end do
        if (mesh%tangented) extras(:, tail + 1:tail + count) = data%tangents
        if (mesh%tangent_morphed) then
            do target_index = 1, mesh%morph_count
                extras(1:3, tail + target_index * count + 1:tail + (target_index + 1) * count) = &
                    data%tangent_morphs(:, :, target_index)
            end do
        end if
        if (mesh%uv_maps) then
            do v = 1, count
                extras(:, tail + tangent_count + 3 * v - 2) = data%map_uvs(1:4, v)
                extras(:, tail + tangent_count + 3 * v - 1) = data%map_uvs(5:8, v)
                extras(:, tail + tangent_count + 3 * v) = data%map_uvs(9:12, v)
            end do
        end if
        if (mesh%uv_inputs) then
            do v = 1, count
                extras(:, tail + tangent_count + uv_count + 3 * v - 2) = data%program_inputs(1:4, v)
                extras(:, tail + tangent_count + uv_count + 3 * v - 1) = data%program_inputs(5:8, v)
                extras(:, tail + tangent_count + uv_count + 3 * v) = data%program_inputs(9:12, v)
            end do
        end if
        ! Die rohen Attribute Bit für Bit (vier Vierer je Eckpunkt).
        if (mesh%attributes) extras(:, tail + tangent_count + uv_count + input_count + 1:) = &
            reshape(data%program_attributes, [4, 4 * count])
    end subroutine pack_extras

    subroutine release_mesh(device, mesh)
        type(c_ptr), intent(in) :: device
        type(gpu_mesh), intent(inout) :: mesh

        if (c_associated(mesh%vertex_buffer)) call sdl_release_gpu_buffer(device, mesh%vertex_buffer)
        if (c_associated(mesh%index_buffer)) call sdl_release_gpu_buffer(device, mesh%index_buffer)
        if (c_associated(mesh%skin_buffer)) call sdl_release_gpu_buffer(device, mesh%skin_buffer)
        if (c_associated(mesh%extras_buffer)) call sdl_release_gpu_buffer(device, mesh%extras_buffer)
        resident_mesh_bytes = max(0_int64, resident_mesh_bytes - mesh%bytes)
        mesh = gpu_mesh()
    end subroutine release_mesh

    ! Berechnet für jeden Vertex die Normale aus den angrenzenden Dreiecken, gewichtet nach deren Fläche.
    subroutine compute_normals(mesh)
        type(mesh_data), intent(inout) :: mesh

        real(c_float) :: face_normal(3)
        integer :: triangle, a, b, c, vertex

        mesh%vertices(4:6, :) = 0.0_c_float
        do triangle = 1, size(mesh%indices), 3
            a = mesh%indices(triangle) + 1
            b = mesh%indices(triangle + 1) + 1
            c = mesh%indices(triangle + 2) + 1
            ! Die Länge des Kreuzprodukts ist die doppelte Dreiecksfläche und dient als Gewicht.
            face_normal = cross(mesh%vertices(1:3, b) - mesh%vertices(1:3, a), mesh%vertices(1:3, c) - mesh%vertices(1:3, a))
            mesh%vertices(4:6, a) = mesh%vertices(4:6, a) + face_normal
            mesh%vertices(4:6, b) = mesh%vertices(4:6, b) + face_normal
            mesh%vertices(4:6, c) = mesh%vertices(4:6, c) + face_normal
        end do
        do vertex = 1, size(mesh%vertices, 2)
            mesh%vertices(4:6, vertex) = normalize(mesh%vertices(4:6, vertex))
        end do
    end subroutine compute_normals

    ! ---------------------------------------------------------------- Netz aus dem Skript

    ! Lage, Normale und UV aus getrennten Feldern (je Eckpunkt des Skripts) ins Eckpunktformat (FLOATS_PER_VERTEX je
    ! Eckpunkt des Netzes). origin(r) nennt je Eckpunkt r des Netzes den Eckpunkt s der Felder (ab 1); negativ heißt
    ! Rückseitenkopie eines doppelseitigen Teils: dieselbe Lage und UV, die Normale umgekehrt (wie der glTF-Lader sie
    ! anlegt). Die Normale wird nicht normiert: Was das Skript schreibt, kommt so an.
    pure subroutine interleave_vertices(positions, normals, uvs, origin, vertices)
        real(c_float), intent(in) :: positions(:, :), normals(:, :), uvs(:, :)
        integer, intent(in) :: origin(:)
        real(c_float), intent(inout) :: vertices(:, :)

        integer :: r, s

        do concurrent (r = 1:size(origin)) local(s)
            s = abs(origin(r))
            vertices(1:3, r) = positions(:, s)
            if (origin(r) > 0) then
                vertices(4:6, r) = normals(:, s)
            else
                vertices(4:6, r) = -normals(:, s)
            end if
            vertices(7:8, r) = uvs(:, s)
        end do
    end subroutine interleave_vertices

    ! Schweißliste: weld(s) ist der kleinste Eckpunkt mit genau denselben Bits der Lage wie s (also s selbst, wenn es
    ! keinen kleineren gibt). Eckpunkte an UV-Nähten und Nähten zwischen Teilen liegen bitgleich übereinander und
    ! summieren in welded_normals gemeinsam. Mit groups schweißen nur Eckpunkte derselben Gruppe (Raum eines Knotens
    ! oder einer Haut: gleiche Lage im Raum zweier Knoten ist im Bild nicht derselbe Ort). Stabiles Mischsortieren nach
    ! den Bits, unabhängig von Threads.
    pure subroutine weld_points(positions, weld, groups)
        real(c_float), intent(in) :: positions(:, :)
        integer, intent(out) :: weld(:)
        integer, intent(in), optional :: groups(:)

        integer(c_int32_t), allocatable :: keys(:, :)
        integer, allocatable :: order(:), work(:)
        integer :: n, width, low, middle, high, i, j, k, s

        n = size(positions, 2)
        if (n == 0) return
        allocate (keys(4, n), order(n), work(n))
        keys(1:3, :) = reshape(transfer(positions(1:3, :), 0_c_int32_t, 3 * n), [3, n])
        keys(4, :) = 0_c_int32_t
        if (present(groups)) keys(4, :) = int(groups(:n), c_int32_t)
        order = [(i, i = 1, n)]
        width = 1
        do while (width < n)
            do low = 1, n, 2 * width
                middle = min(low + width - 1, n)
                high = min(low + 2 * width - 1, n)
                i = low
                j = middle + 1
                do k = low, high
                    if (j > high) then
                        work(k) = order(i)
                        i = i + 1
                    else if (i > middle) then
                        work(k) = order(j)
                        j = j + 1
                    else if (after(order(i), order(j))) then
                        work(k) = order(j)
                        j = j + 1
                    else
                        work(k) = order(i)
                        i = i + 1
                    end if
                end do
            end do
            order = work
            width = 2 * width
        end do
        ! Stabil sortiert: Der erste einer Gruppe gleicher Bits ist ihr kleinster Eckpunkt.
        s = order(1)
        weld(s) = s
        do k = 2, n
            if (.not. all(keys(:, order(k)) == keys(:, s))) s = order(k)
            weld(order(k)) = s
        end do

    contains

        pure logical function after(a, b)
            integer, intent(in) :: a, b
            integer :: axis

            after = .false.
            do axis = 1, 4
                if (keys(axis, a) /= keys(axis, b)) then
                    after = keys(axis, a) > keys(axis, b)
                    return
                end if
            end do
        end function after
    end subroutine weld_points

    ! Normalen je Eckpunkt aus den angrenzenden Dreiecken, nach Fläche gewichtet wie compute_normals, aber über die
    ! Schweißliste: Eckpunkte gleicher Lage bekommen dieselbe Normale. Seriell in der Folge der Dreiecke, damit jede
    ! Threadzahl dieselben Bits ergibt; mit weld(s) = s gleich Bit für Bit compute_normals. indices ab 0 im Raum der
    ! Felder; sum ist ein Arbeitsfeld (3, Eckpunkte).
    pure subroutine welded_normals(positions, indices, weld, normals, sum)
        real(c_float), intent(in) :: positions(:, :)
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in) :: weld(:)
        real(c_float), intent(inout) :: normals(:, :), sum(:, :)

        real(c_float) :: u(3), v(3), n(3)
        integer :: triangle, a, b, c, s

        sum = 0.0_c_float
        do triangle = 1, size(indices) - 2, 3
            a = indices(triangle) + 1
            b = indices(triangle + 1) + 1
            c = indices(triangle + 2) + 1
            ! cross aus math3d ausgeschrieben (dieselben Rechenschritte, also dieselben Bits): Der Aufruf mit
            ! Feldergebnis über die Modulgrenze kostete je Dreieck mehr als die Rechnung.
            u(1) = positions(1, b) - positions(1, a)
            u(2) = positions(2, b) - positions(2, a)
            u(3) = positions(3, b) - positions(3, a)
            v(1) = positions(1, c) - positions(1, a)
            v(2) = positions(2, c) - positions(2, a)
            v(3) = positions(3, c) - positions(3, a)
            n(1) = u(2) * v(3) - u(3) * v(2)
            n(2) = u(3) * v(1) - u(1) * v(3)
            n(3) = u(1) * v(2) - u(2) * v(1)
            a = weld(a)
            b = weld(b)
            c = weld(c)
            sum(1, a) = sum(1, a) + n(1)
            sum(2, a) = sum(2, a) + n(2)
            sum(3, a) = sum(3, a) + n(3)
            sum(1, b) = sum(1, b) + n(1)
            sum(2, b) = sum(2, b) + n(2)
            sum(3, b) = sum(3, b) + n(3)
            sum(1, c) = sum(1, c) + n(1)
            sum(2, c) = sum(2, c) + n(2)
            sum(3, c) = sum(3, c) + n(3)
        end do
        do concurrent (s = 1:size(weld))
            normals(:, s) = normalize(sum(:, weld(s)))
        end do
    end subroutine welded_normals

    ! Ob eine Indexliste Dreiecke über count Eckpunkte beschreibt: Länge durch 3 teilbar, jeder Index in 0..count-1.
    pure logical function indices_valid(indices, count) result(valid)
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in) :: count

        valid = .false.
        if (modulo(size(indices), 3) /= 0) return
        if (size(indices) == 0) then
            valid = .true.
            return
        end if
        valid = minval(indices) >= 0 .and. maxval(indices) < count
    end function indices_valid

    ! Hülle starrer Modelle wie beim Laden (models%build): Quader, seine Mitte und die Kugel um sie. Dieselben
    ! Ausdrücke je Eckpunkt wie dort; Minimum und Maximum hängen nicht an der Folge, also dieselben Bits. Als Schleifen
    ! ohne Zwischenfelder, weil es jedes Bild mit neuen Lagen läuft.
    pure subroutine mesh_hull(positions, center, bound, low, high)
        real(c_float), intent(in) :: positions(:, :)
        real(c_float), intent(out) :: center(3), bound, low(3), high(3)

        real(c_float) :: farthest
        integer :: v

        center = 0.0_c_float
        bound = 0.0_c_float
        low = 0.0_c_float
        high = 0.0_c_float
        if (size(positions, 2) == 0) return
        low = positions(1:3, 1)
        high = positions(1:3, 1)
        do v = 2, size(positions, 2)
            low(1) = min(low(1), positions(1, v))
            low(2) = min(low(2), positions(2, v))
            low(3) = min(low(3), positions(3, v))
            high(1) = max(high(1), positions(1, v))
            high(2) = max(high(2), positions(2, v))
            high(3) = max(high(3), positions(3, v))
        end do
        center = 0.5_c_float * (low + high)
        farthest = -huge(1.0_c_float)
        do v = 1, size(positions, 2)
            farthest = max(farthest, (positions(1, v) - center(1))**2 + (positions(2, v) - center(2))**2 &
                                     + (positions(3, v) - center(3))**2)
        end do
        bound = sqrt(max(0.0_c_float, farthest))
    end subroutine mesh_hull

    ! Transferpuffer für das Hochladen je Bild: so groß wie der Vertex-Buffer von vertex_count Eckpunkten.
    function create_vertex_transfer(device, vertex_count) result(transfer)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: vertex_count
        type(c_ptr) :: transfer

        type(sdl_gpu_transfer_buffer_create_info) :: info

        transfer = c_null_ptr
        if (.not. c_associated(device) .or. vertex_count <= 0) return
        info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        info%size = int(FLOATS_PER_VERTEX * FLOAT_BYTES * vertex_count, uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, info)
    end function create_vertex_transfer

    ! Schreibt den ganzen Vertex-Buffer neu, ohne auf die Karte zu warten: Transferpuffer und Ziel mit cycle, also
    ! bekommt der Upload einen frischen Puffer, solange die Karte den des letzten Bildes noch liest (SDL wechselt ihn
    ! hinter derselben Kennung). Eigener Befehlspuffer, vor dem des Bildes abgegeben. Ohne Gerät nichts.
    function upload_vertices(device, mesh, transfer, positions, normals, uvs, origin) result(ok)
        type(c_ptr), intent(in) :: device, transfer
        type(gpu_mesh), intent(in) :: mesh
        real(c_float), intent(in) :: positions(:, :), normals(:, :), uvs(:, :)
        integer, intent(in) :: origin(:)
        logical :: ok

        type(sdl_gpu_transfer_buffer_location) :: source
        type(sdl_gpu_buffer_region) :: destination
        type(c_ptr) :: mapped, command_buffer, copy_pass
        real(c_float), pointer :: vertices(:, :)
        logical(c_bool) :: submitted

        ok = .false.
        if (.not. c_associated(device) .or. .not. c_associated(transfer)) return
        if (.not. c_associated(mesh%vertex_buffer) .or. size(origin) /= mesh%vertex_count) return
        mapped = sdl_map_gpu_transfer_buffer(device, transfer, .true._c_bool)
        if (.not. c_associated(mapped)) return
        call c_f_pointer(mapped, vertices, [FLOATS_PER_VERTEX, size(origin)])
        call interleave_vertices(positions, normals, uvs, origin, vertices)
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        command_buffer = sdl_acquire_gpu_command_buffer(device)
        if (.not. c_associated(command_buffer)) return
        copy_pass = sdl_begin_gpu_copy_pass(command_buffer)
        source%transfer_buffer = transfer
        source%offset = 0
        destination%buffer = mesh%vertex_buffer
        destination%offset = 0
        destination%size = int(FLOATS_PER_VERTEX * FLOAT_BYTES * size(origin), uint32)
        call sdl_upload_to_gpu_buffer(copy_pass, source, destination, .true._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        submitted = sdl_submit_gpu_command_buffer(command_buffer)
        ok = logical(submitted)
    end function upload_vertices

    ! Ersetzt den Indexbuffer (neue Dreiecke): neuer Buffer über create_buffer_from, der alte geht an SDL zurück (es
    ! hält ihn, bis die Karte fertig ist). Selten, deshalb der wartende Weg. Ohne Gerät nur die Zahlen.
    function replace_index_buffer(device, mesh, indices) result(ok)
        type(c_ptr), intent(in) :: device
        type(gpu_mesh), intent(inout) :: mesh
        integer(c_int32_t), intent(in), target :: indices(:)
        logical :: ok

        type(c_ptr) :: fresh
        integer(int64) :: change

        ok = .false.
        if (size(indices) == 0) return
        if (c_associated(device)) then
            fresh = create_buffer_from(device, SDL_GPU_BUFFERUSAGE_INDEX, c_loc(indices), size(indices) * INDEX_BYTES)
            if (.not. c_associated(fresh)) return
            if (c_associated(mesh%index_buffer)) call sdl_release_gpu_buffer(device, mesh%index_buffer)
            mesh%index_buffer = fresh
        end if
        change = int(size(indices) - mesh%index_count, int64) * INDEX_BYTES
        mesh%bytes = mesh%bytes + change
        resident_mesh_bytes = max(0_int64, resident_mesh_bytes + change)
        mesh%index_count = size(indices)
        ok = .true.
    end function replace_index_buffer

    ! Lädt den Zusatzpuffer neu (geänderte Tangenten): dieselbe Packung wie upload_mesh, neuer Buffer, der alte geht an
    ! SDL zurück. Die Kennzeichen von mesh bleiben; data muss zu ihnen passen (dieselben Felder wie beim Laden).
    function replace_extras(device, mesh, data) result(ok)
        type(c_ptr), intent(in) :: device
        type(gpu_mesh), intent(inout) :: mesh
        type(mesh_data), intent(in) :: data
        logical :: ok

        real(c_float), allocatable, target :: extras(:, :)
        type(c_ptr) :: fresh

        ok = .false.
        if (.not. c_associated(mesh%extras_buffer)) return
        call pack_extras(data, mesh, extras)
        fresh = create_buffer_from(device, SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ, c_loc(extras), &
                                   size(extras) * FLOAT_BYTES)
        if (.not. c_associated(fresh)) return
        call sdl_release_gpu_buffer(device, mesh%extras_buffer)
        mesh%extras_buffer = fresh
        ok = .true.
    end function replace_extras

end module meshes
