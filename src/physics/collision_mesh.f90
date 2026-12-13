! Dreiecksnetze für die Kollision gegen Level-Geometrie: ein Netz in Weltkoordinaten mit einer Suchstruktur, die
! schnell die Dreiecke in einem Quader oder entlang eines Strahls findet, und die Abstandsrechnung zwischen Punkt
! oder Strecke und Dreieck.
! Die Suchstruktur ist ein Baum aus Quadern (jeder Knoten umschließt seine Dreiecke, die Blätter halten wenige).
module collision_mesh
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none
    private

    public :: prepared_mesh_tree, triangle_mesh, closest_on_triangle, closest_segment_triangle

    ! Blattgröße; der schnelle Bau darf an der Tiefengrenze größere Blätter behalten.
    integer, parameter :: LEAF_SIZE = 4
    integer, parameter :: STACK_DEPTH = 64
    integer, parameter :: BINS = 16
    integer, parameter :: MAX_BUILD_DEPTH = 60

    ! Namen und Zuordnung einmal je Teil, nicht je Dreieck. -1: Untergrund des Körpers.
    type :: mesh_material
        character(len=:), allocatable :: name
        integer :: surface = -1
    end type mesh_material

    ! Kompakte Suchstruktur und vorbereitete Weltgeometrie; Materialien gehören weiterhin dem Körper.
    ! Ein Vorbau gehört ausschließlich zu der unveränderten Geometrie seines Modellauftrags.
    type :: prepared_mesh_tree
        real(c_float) :: transform(4,4)=0
        logical :: fast=.false.
        integer :: triangles=0,input_triangles=0
        integer(c_int32_t), allocatable :: source_triangle(:)
        real(c_float), allocatable :: corner(:,:,:),normal(:,:),triangle_low(:,:),triangle_high(:,:)
        real(c_float), allocatable :: low(:,:),high(:,:)
        integer, allocatable :: left(:),right(:),first(:),count(:),order(:)
    contains
        procedure :: prepare => prepare_tree
        procedure :: capture => capture_tree
    end type

    type :: triangle_mesh
        integer(c_int32_t), allocatable :: part(:) ! Nur Modelle: vier Bytes je behaltenem Dreieck
        type(mesh_material), allocatable :: materials(:)
        character(len=:), allocatable :: model_path
        real(c_float), allocatable :: corner(:, :, :)     ! (Koordinate, Ecke, Dreieck)
        real(c_float), allocatable :: normal(:, :)        ! (Koordinate, Dreieck), Länge 1
        real(c_float), allocatable :: triangle_low(:, :), triangle_high(:, :)
        ! Alter Prüfweg, beim Anlegen gesetzt; Abfragen ändern keinen gemeinsamen Zustand.
        logical :: reference_boxes = .false.
        real(c_float) :: low(3) = 0.0_c_float             ! Quader um das ganze Netz
        real(c_float) :: high(3) = 0.0_c_float
        ! Knoten des Baums: ihr Quader, die beiden Kinder (0 bei Blättern) und bei Blättern ihr Abschnitt in order.
        real(c_float), allocatable :: node_low(:, :), node_high(:, :)
        integer, allocatable :: node_left(:), node_right(:), node_first(:), node_count(:)
        integer, allocatable :: order(:)
        real(real64) :: build_ms = 0.0_real64
        integer :: node_total = 0
        ! Geführtes Netz (guide, place): Dreiecke und Normalen im Raum des Körpers (um
        ! seinen Ort, ohne seine Drehung um die Hochachse und Größe; Nicken und Rollen vom Anlegen sind darin, laid),
        ! dazu die Lage, für die corner zuletzt gilt (Ort, Drehung um die Hochachse, Größe, Drehung um x und um z).
        ! Ohne guide bleiben die Felder leer und das Netz liegt fest in der Welt.
        real(c_float), allocatable :: local_corner(:, :, :), local_normal(:, :)
        real(c_float) :: placed(7) = 0.0_c_float
        ! Nicken und Rollen beim Anlegen (guide): Solange sie gelten, dreht place nur um die Hochachse.
        real(c_float) :: laid(2) = 0.0_c_float
        ! Die Lage am Ende des vorigen Schritts der Körperwelt (setzt sie): Weicht placed davon ab, bewegt sich das Netz.
        real(c_float) :: stepped(7) = 0.0_c_float
        ! Ob der letzte Aufruf von place das Netz versetzt hat.
        logical :: moving = .false.
        ! Festkörper: Das Netz ist geschlossen, und Überlappungsabfragen zählen den Raum hinter
        ! seinen Flächen als belegt (bodies_queries, mesh_solid); solid_inverted: Gesamtvolumen negativ (Hülle um Luft,
        ! außen fest). Nur über api_body_set_solid gesetzt; Kontakte und Strahlen sehen weiter die Fläche. Ein geleertes
        ! Netz (triangle_mesh()) verliert beides.
        logical :: solid = .false.
        logical :: solid_inverted = .false.
    contains
        procedure :: move_to => move_mesh
        procedure :: part_of
        procedure :: surface_of
        procedure :: build
        procedure :: triangles_in_box
        procedure :: triangles_in_box_reference
        procedure :: raycast
        procedure :: raycast_all
        procedure :: raycast_blocking
        procedure :: frame
        procedure :: memory_bytes
        procedure :: triangle_count
        procedure :: guide
        procedure :: place
        procedure :: guided
    end type triangle_mesh

contains

    ! Vorratswachstum überträgt die großen Felder, statt alle bisherigen Netze zu kopieren.
    ! Die normale Zuweisung erhält sämtliche übrigen Werte und künftig ergänzte Komponenten.
    subroutine move_mesh(self,target)
        class(triangle_mesh), intent(inout) :: self
        type(triangle_mesh), intent(out) :: target
        type(triangle_mesh) :: storage
        call move_mesh_arrays(self,storage)
        target=self
        call move_mesh_arrays(storage,target)
        self%node_total=0
    end subroutine

    subroutine move_mesh_arrays(source,target)
        class(triangle_mesh), intent(inout) :: source
        type(triangle_mesh), intent(inout) :: target
        call move_alloc(source%part,target%part)
        call move_alloc(source%materials,target%materials)
        call move_alloc(source%model_path,target%model_path)
        call move_alloc(source%corner,target%corner)
        call move_alloc(source%normal,target%normal)
        call move_alloc(source%triangle_low,target%triangle_low)
        call move_alloc(source%triangle_high,target%triangle_high)
        call move_alloc(source%node_low,target%node_low)
        call move_alloc(source%node_high,target%node_high)
        call move_alloc(source%node_left,target%node_left)
        call move_alloc(source%node_right,target%node_right)
        call move_alloc(source%node_first,target%node_first)
        call move_alloc(source%node_count,target%node_count)
        call move_alloc(source%order,target%order)
        call move_alloc(source%local_corner,target%local_corner)
        call move_alloc(source%local_normal,target%local_normal)
    end subroutine

    ! Läuft im vorhandenen Modellauftrag; nur benutzte Knoten bleiben im Vorrat.
    subroutine prepare_tree(self,positions,indices,transform,fast_build)
        class(prepared_mesh_tree), intent(out) :: self
        real(c_float), intent(in) :: positions(:,:),transform(4,4)
        integer(c_int32_t), intent(in) :: indices(:)
        logical, intent(in), optional :: fast_build
        type(triangle_mesh) :: built
        integer(c_int32_t), allocatable :: ordinal(:)
        integer :: i,total
        total=size(indices)/3
        ordinal=[(int(i,c_int32_t),i=1,total)]
        call built%build(positions,indices,transform,parts=ordinal,fast_build=fast_build)
        call self%capture(built,transform,fast_build,total,built%part)
    end subroutine

    ! Auch der erste synchrone Aufbau (etwa settle beim Start) darf seinen Baum behalten.
    subroutine capture_tree(self,built,transform,fast_build,input_triangles,source_triangle)
        class(prepared_mesh_tree), intent(out) :: self
        type(triangle_mesh), intent(in) :: built
        real(c_float), intent(in) :: transform(4,4)
        logical, intent(in), optional :: fast_build
        integer, intent(in), optional :: input_triangles
        integer(c_int32_t), intent(in), optional :: source_triangle(:)
        integer :: n,i
        self%transform=transform
        if(present(fast_build)) self%fast=fast_build
        self%triangles=built%triangle_count()
        self%input_triangles=self%triangles
        if(present(input_triangles)) self%input_triangles=input_triangles
        n=built%node_total
        if(n==0) return
        self%order=built%order
        self%low=built%node_low(:,:n);self%high=built%node_high(:,:n)
        self%left=built%node_left(:n);self%right=built%node_right(:n)
        self%first=built%node_first(:n);self%count=built%node_count(:n)
        ! Die Zuordnung erhält Materialteile auch nach dem Entfernen entarteter Dreiecke.
        if(present(source_triangle)) then
            self%source_triangle=source_triangle
        else if(self%input_triangles==self%triangles) then
            self%source_triangle=[(int(i,c_int32_t),i=1,self%triangles)]
        end if
        if(allocated(self%source_triangle)) then
            self%corner=built%corner;self%normal=built%normal
            self%triangle_low=built%triangle_low;self%triangle_high=built%triangle_high
        end if
    end subroutine

    subroutine copy_prepared_tree(self,prepared)
        class(triangle_mesh), intent(inout) :: self
        type(prepared_mesh_tree), intent(in) :: prepared
        integer :: n,k
        n=prepared%triangles
        if(.not.allocated(self%node_low)) then
            allocate(self%node_low(3,2*n+1),self%node_high(3,2*n+1))
            allocate(self%node_left(2*n+1),self%node_right(2*n+1))
            allocate(self%node_first(2*n+1),self%node_count(2*n+1))
        end if
        self%node_total=size(prepared%left)
        self%order=prepared%order
        k=self%node_total
        self%node_low(:,:k)=prepared%low;self%node_high(:,:k)=prepared%high
        self%node_left(:k)=prepared%left;self%node_right(:k)=prepared%right
        self%node_first(:k)=prepared%first;self%node_count(:k)=prepared%count
        self%low=self%node_low(:,1);self%high=self%node_high(:,1)
    end subroutine

    ! Baut das Netz aus Eckpunkten (3, Anzahl) und Indizes (je drei pro Dreieck, ab 0) und bringt es mit transform
    ! in die Welt. Entartete Dreiecke ohne Fläche entfallen.
    subroutine build(self, positions, indices, transform, parts, fast_build, prepared)
        class(triangle_mesh), intent(out) :: self
        real(c_float), intent(in) :: positions(:, :), transform(4, 4)
        integer(c_int32_t), intent(in) :: indices(:)
        integer(c_int32_t), intent(in), optional :: parts(:)
        ! Andere Baumform: Kontaktfolge und Gleichstand können sich ändern; Vorgabe ist der vollständige Bau.
        logical, intent(in), optional :: fast_build
        type(prepared_mesh_tree), intent(in), optional :: prepared
        logical :: use_fast
        integer(c_int32_t), allocatable :: compact_part(:)

        real(c_float), allocatable :: centroid(:, :), compact_corner(:, :, :), compact_normal(:, :)
        real(c_float) :: a(3), b(3), c(3), across(3), area, longest
        integer :: total, t, kept, k
        integer(int64) :: started, finished, rate

        call system_clock(started, rate)
        total = size(indices) / 3
        use_fast=.false.
        if(present(fast_build)) use_fast=fast_build
        if(present(prepared)) then
            if(allocated(prepared%corner)) then
                if(prepared%input_triangles==total.and.all(prepared%transform==transform).and. &
                    (prepared%fast.eqv.use_fast)) then
                    self%corner=prepared%corner;self%normal=prepared%normal
                    self%triangle_low=prepared%triangle_low;self%triangle_high=prepared%triangle_high
                    if(present(parts)) self%part=parts(prepared%source_triangle)
                    call copy_prepared_tree(self,prepared)
                    call system_clock(finished)
                    self%build_ms=1000._real64*real(finished-started,real64)/real(rate,real64)
                    return
                end if
            end if
        end if
        allocate (self%corner(3, 3, total), self%normal(3, total))
        if (present(parts)) allocate (self%part(total))
        kept = 0
        do t = 1, total
            a = moved(positions(1:3, indices(3 * t - 2) + 1))
            b = moved(positions(1:3, indices(3 * t - 1) + 1))
            c = moved(positions(1:3, indices(3 * t) + 1))
            across = cross(b - a, c - a)
            area = norm2(across)
            ! Wie im Vorberechner: Rundungsreste fast zusammenfallender Ecken sind keine Flächen.
            longest = max(dot_product(b - a, b - a), dot_product(c - a, c - a), dot_product(c - b, c - b))
            if (area < 1.0e-12_c_float .or. area < 1.0e-6_c_float * longest) cycle
            kept = kept + 1
            if (present(parts)) self%part(kept) = parts(t)
            self%corner(:, 1, kept) = a
            self%corner(:, 2, kept) = b
            self%corner(:, 3, kept) = c
            self%normal(:, kept) = across / area
        end do
        ! Keine Selbstzuweisung mit automatischer Reallokation: gfortran erzeugt dafür beim Kopieren des
        ! Temporärfelds auch Rechnungen mit noch nicht initialisierten Zielgrenzen (Sanitize-Überlauf).
        ! Nur wirklich entfallene Dreiecke kürzen; feste Zielabschnitte kopieren die unveränderten Bits.
        if (kept < total) then
            allocate (compact_corner(3, 3, kept), compact_normal(3, kept))
            compact_corner(:, :, :) = self%corner(:, :, :kept)
            compact_normal(:, :) = self%normal(:, :kept)
            call move_alloc(compact_corner, self%corner)
            call move_alloc(compact_normal, self%normal)
            if (present(parts)) then
                allocate (compact_part(kept))
                compact_part(:) = self%part(:kept)
                call move_alloc(compact_part, self%part)
            end if
        end if

        ! Eine Achse liegt zusammenhängend: Die unveränderte Sortierung liest direkte Schlüssel.
        allocate (self%order(kept), centroid(kept, 3))
        allocate (self%triangle_low(3, kept), self%triangle_high(3, kept))
        allocate (self%node_low(3, 2 * kept + 1), self%node_high(3, 2 * kept + 1))
        allocate (self%node_left(2 * kept + 1), self%node_right(2 * kept + 1))
        allocate (self%node_first(2 * kept + 1), self%node_count(2 * kept + 1))
        self%node_total = 0
        self%low = 0.0_c_float
        self%high = 0.0_c_float
        if (kept == 0) then
            call system_clock(finished)
            self%build_ms = 1000.0_real64 * real(finished - started, real64) / real(rate, real64)
            return
        end if
        ! Dieselben Reduktionen wie im Prüfweg, einmal beim Aufbau statt je Anfrage im Blatt.
        do concurrent (t = 1:kept)
            self%triangle_low(:, t) = minval(self%corner(:, :, t), dim=2)
            self%triangle_high(:, t) = maxval(self%corner(:, :, t), dim=2)
        end do
        ! Der Aufrufer hält den Vorbau bei genau seinem unveränderten Modell. Andere Instanzen
        ! (Matrix oder Baumverfahren) verwenden den vollständigen Aufbau.
        use_fast=.false.
        if(present(fast_build)) use_fast=fast_build
        if(present(prepared)) then
            if(allocated(prepared%order)) then
                if(prepared%triangles==kept.and.all(prepared%transform==transform).and. &
                    (prepared%fast.eqv.use_fast)) then
                    call copy_prepared_tree(self,prepared)
                    call system_clock(finished)
                    self%build_ms=1000._real64*real(finished-started,real64)/real(rate,real64)
                    return
                end if
            end if
        end if
        ! Schwerpunktrechnung bleibt auf beiden Wegen dieselbe.
        do t = 1, kept
            self%order(t) = t
            centroid(t, :) = sum(self%corner(:, :, t), dim=2) / 3.0_c_float
        end do
        k = 0
        if (present(fast_build)) then
            if (fast_build) k = split_area(1, kept, 1)
        end if
        if (k == 0) k = split(1, kept)
        self%low = self%node_low(:, 1)
        self%high = self%node_high(:, 1)
        call system_clock(finished)
        self%build_ms = 1000.0_real64 * real(finished - started, real64) / real(rate, real64)

    contains

        pure function moved(point) result(world)
            real(c_float), intent(in) :: point(3)
            real(c_float) :: world(3)

            world = matmul(transform(1:3, 1:3), point) + transform(1:3, 4)
        end function moved

        ! Legt den Knoten für die Dreiecke order(first:last) an und liefert seine Nummer. Viele Dreiecke werden an
        ! der Mitte ihrer Schwerpunkte entlang der längsten Ausdehnung geteilt.
        recursive function split(first, last) result(node)
            integer, intent(in) :: first, last
            integer :: node

            real(c_float) :: low(3), high(3), center_low(3), center_high(3)
            integer :: i, axis, middle, left, right

            self%node_total = self%node_total + 1
            node = self%node_total
            low = huge(1.0_c_float)
            high = -huge(1.0_c_float)
            center_low = huge(1.0_c_float)
            center_high = -huge(1.0_c_float)
            do i = first, last
                ! Dieselben bereits berechneten Grenzen; Baumform und Sortierfolge bleiben erhalten.
                low = min(low, self%triangle_low(:, self%order(i)))
                high = max(high, self%triangle_high(:, self%order(i)))
                center_low = min(center_low, centroid(self%order(i), :))
                center_high = max(center_high, centroid(self%order(i), :))
            end do
            self%node_low(:, node) = low
            self%node_high(:, node) = high
            self%node_left(node) = 0
            self%node_right(node) = 0
            self%node_first(node) = first
            self%node_count(node) = last - first + 1
            if (last - first + 1 <= LEAF_SIZE) return

            axis = maxloc(center_high - center_low, dim=1)
            call sort_by(self%order(first:last), centroid(:, axis))
            middle = (first + last) / 2
            left = split(first, middle)
            right = split(middle + 1, last)
            self%node_left(node) = left
            self%node_right(node) = right
            self%node_count(node) = 0
        end function split

        ! Oberflächenteilung wie im Strahlkern: lineares Füllen/Teilen statt Sortieren je Knoten.
        ! Die Dreiecke bleiben an ihren Nummern; nur order wird in-place umgeordnet.
        recursive function split_area(first, last, depth) result(node)
            integer, intent(in) :: first, last, depth
            integer :: node, left, right

            real(c_float) :: low(3), high(3), center_low(3), center_high(3), extent, cost, best_cost
            real(c_float) :: bin_low(3, BINS), bin_high(3, BINS), side_low(3), side_high(3), right_area(BINS)
            integer :: bin_count(BINS), right_count(BINS), left_count
            integer :: i, axis, bin, best_axis, best_bin, middle, held, a, b

            self%node_total = self%node_total + 1
            node = self%node_total
            low = huge(1.0_c_float)
            high = -huge(1.0_c_float)
            center_low = huge(1.0_c_float)
            center_high = -huge(1.0_c_float)
            do i = first, last
                low = min(low, self%triangle_low(:, self%order(i)))
                high = max(high, self%triangle_high(:, self%order(i)))
                center_low = min(center_low, centroid(self%order(i), :))
                center_high = max(center_high, centroid(self%order(i), :))
            end do
            self%node_low(:, node) = low
            self%node_high(:, node) = high
            self%node_left(node) = 0
            self%node_right(node) = 0
            self%node_first(node) = first
            self%node_count(node) = last - first + 1
            if (last - first + 1 <= LEAF_SIZE .or. depth >= MAX_BUILD_DEPTH) return

            best_cost = huge(1.0_c_float)
            best_axis = 0
            best_bin = 0
            do axis = 1, 3
                extent = center_high(axis) - center_low(axis)
                if (extent <= 0.0_c_float) cycle
                bin_count = 0
                bin_low = huge(1.0_c_float)
                bin_high = -huge(1.0_c_float)
                do i = first, last
                    bin = bin_of(centroid(self%order(i), axis), center_low(axis), extent)
                    bin_count(bin) = bin_count(bin) + 1
                    bin_low(:, bin) = min(bin_low(:, bin), self%triangle_low(:, self%order(i)))
                    bin_high(:, bin) = max(bin_high(:, bin), self%triangle_high(:, self%order(i)))
                end do
                ! Von rechts: Oberfläche und Zahl der Fächer bin bis BINS.
                side_low = huge(1.0_c_float)
                side_high = -huge(1.0_c_float)
                left_count = 0
                do bin = BINS, 2, -1
                    side_low = min(side_low, bin_low(:, bin))
                    side_high = max(side_high, bin_high(:, bin))
                    left_count = left_count + bin_count(bin)
                    right_count(bin) = left_count
                    right_area(bin) = half_area(side_low, side_high)
                end do
                side_low = huge(1.0_c_float)
                side_high = -huge(1.0_c_float)
                left_count = 0
                do bin = 1, BINS - 1
                    side_low = min(side_low, bin_low(:, bin))
                    side_high = max(side_high, bin_high(:, bin))
                    left_count = left_count + bin_count(bin)
                    if (left_count == 0) cycle
                    if (right_count(bin + 1) == 0) cycle
                    cost = real(left_count, c_float) * half_area(side_low, side_high) &
                           + real(right_count(bin + 1), c_float) * right_area(bin + 1)
                    if (cost < best_cost) then
                        best_cost = cost
                        best_axis = axis
                        best_bin = bin
                    end if
                end do
            end do

            ! Liegen alle Schwerpunkte aufeinander, teilt die Mitte der Liste.
            middle = (first + last) / 2
            if (best_axis > 0) then
                extent = center_high(best_axis) - center_low(best_axis)
                a = first
                b = last
                do while (a <= b)
                    if (bin_of(centroid(self%order(a), best_axis), center_low(best_axis), extent) <= best_bin) then
                        a = a + 1
                    else
                        held = self%order(a)
                        self%order(a) = self%order(b)
                        self%order(b) = held
                        b = b - 1
                    end if
                end do
                if (a - 1 >= first .and. a - 1 < last) middle = a - 1
            end if
            left = split_area(first, middle, depth + 1)
            right = split_area(middle + 1, last, depth + 1)
            self%node_left(node) = left
            self%node_right(node) = right
            self%node_count(node) = 0
        end function split_area
    end subroutine build

    ! Dauerhaft angeforderte Nutzdaten, einschließlich unbenutzter Knotenplätze; ohne Deskriptoren/Allocator.
    pure function memory_bytes(self) result(bytes)
        class(triangle_mesh), intent(in) :: self
        integer(int64) :: bytes
        integer :: material
        bytes = 0_int64
        if (allocated(self%corner)) bytes = bytes + int(size(self%corner), int64) * storage_size(0.0_c_float) / 8
        if (allocated(self%normal)) bytes = bytes + int(size(self%normal), int64) * storage_size(0.0_c_float) / 8
        if (allocated(self%triangle_low)) bytes = bytes + int(size(self%triangle_low), int64) * 2 * storage_size(0.0_c_float) / 8
        if (allocated(self%node_low)) bytes = bytes + int(size(self%node_low), int64) * 2 * storage_size(0.0_c_float) / 8
        if (allocated(self%node_left)) bytes = bytes + int(size(self%node_left), int64) * 4 * storage_size(0) / 8
        if (allocated(self%order)) bytes = bytes + int(size(self%order), int64) * storage_size(0) / 8
        if (allocated(self%part)) bytes = bytes + int(size(self%part), int64) * storage_size(0_c_int32_t) / 8
        if (allocated(self%local_corner)) bytes = bytes + int(size(self%local_corner), int64) * storage_size(0.0_c_float) / 8
        if (allocated(self%local_normal)) bytes = bytes + int(size(self%local_normal), int64) * storage_size(0.0_c_float) / 8
        if (allocated(self%model_path)) bytes = bytes + len(self%model_path)
        if (allocated(self%materials)) then
            do material = 1, size(self%materials)
                bytes = bytes + storage_size(self%materials(material)%surface) / 8
                if (allocated(self%materials(material)%name)) bytes = bytes + len(self%materials(material)%name)
            end do
        end if
    end function memory_bytes

    pure function bin_of(center, low, extent) result(bin)
        real(c_float), intent(in) :: center, low, extent
        integer :: bin

        bin = max(1, min(BINS, 1 + int(real(BINS, c_float) * (center - low) / extent)))
    end function bin_of

    pure function half_area(low, high) result(area)
        real(c_float), intent(in) :: low(3), high(3)
        real(c_float) :: area

        real(c_float) :: d(3)

        d = max(high - low, 0.0_c_float)
        area = d(1) * d(2) + d(2) * d(3) + d(3) * d(1)
    end function half_area

    ! Macht das gebaute Netz zu einem geführten: Es steht jetzt so, wie ein Körper am Ort position, um die Hochachse
    ! um yaw gedreht (Bogenmaß, Sinn wie die Drehung einer Entity), um x um pitch und um z um roll (fehlen sie, 0)
    ! und mit der Größe factor es zeigt. Die Dreiecke werden in den Raum dieses Körpers ohne seine Drehung um die
    ! Hochachse zurückgerechnet (Nicken und Rollen bleiben in ihnen, laid merkt sie sich); place stellt sie später für
    ! eine andere Lage in die Welt. Die Weltdreiecke bleiben bis dahin Bit für Bit die des Aufbaus. extent liefert die
    ! halben Maße des Netzes in diesem Raum ohne Größe, als größten Abstand vom Ort je Achse (für Paarsuche und
    ! body-half).
    subroutine guide(self, position, yaw, factor, extent, pitch, roll)
        class(triangle_mesh), intent(inout) :: self
        real(c_float), intent(in) :: position(3), yaw, factor
        real(c_float), intent(out) :: extent(3)
        real(c_float), intent(in), optional :: pitch, roll

        real(c_float) :: c, s, inverse, v(3)
        integer :: t, k, n

        extent = 0.0_c_float
        n = self%triangle_count()
        if (n == 0 .or. factor <= 0.0_c_float) return
        if (allocated(self%local_corner)) deallocate (self%local_corner)
        if (allocated(self%local_normal)) deallocate (self%local_normal)
        allocate (self%local_corner(3, 3, n), self%local_normal(3, n))
        c = cos(yaw)
        s = sin(yaw)
        inverse = 1.0_c_float / factor
        do concurrent (t = 1:n) local(v, k)
            do k = 1, 3
                v = (self%corner(:, k, t) - position) * inverse
                self%local_corner(:, k, t) = [c * v(1) - s * v(3), v(2), s * v(1) + c * v(3)]
            end do
            v = self%normal(:, t)
            self%local_normal(:, t) = [c * v(1) - s * v(3), v(2), s * v(1) + c * v(3)]
        end do
        do t = 1, n
            do k = 1, 3
                extent = max(extent, abs(self%local_corner(:, k, t)))
            end do
        end do
        self%laid = 0.0_c_float
        if (present(pitch)) self%laid(1) = pitch
        if (present(roll)) self%laid(2) = roll
        self%placed = [position, yaw, factor, self%laid]
        self%stepped = self%placed
        self%moving = .false.
    end subroutine guide

    ! Die Achsen des Körpers in der Welt (Spalten) für die Drehung einer Entity: um z um roll, dann um x um pitch,
    ! dann um die Hochachse um yaw, wie matrices_kernel in entities.f90 ohne Größe und Streckung.
    pure function turning_axes(yaw, pitch, roll) result(axes)
        real(c_float), intent(in) :: yaw, pitch, roll
        real(c_float) :: axes(3, 3)

        real(c_float) :: cx, sx, cy, sy, cz, sz

        cx = cos(pitch)
        sx = sin(pitch)
        cy = cos(yaw)
        sy = sin(yaw)
        cz = cos(roll)
        sz = sin(roll)
        axes(:, 1) = [cy * cz + sy * sx * sz, cx * sz, -sy * cz + cy * sx * sz]
        axes(:, 2) = [-cy * sz + sy * sx * cz, cx * cz, sy * sz + cy * sx * cz]
        axes(:, 3) = [sy * cx, -sx, cy * cx]
    end function turning_axes

    ! Ob das Netz geführt wird (guide).
    pure function guided(self) result(led)
        class(triangle_mesh), intent(in) :: self
        logical :: led

        led = allocated(self%local_corner)
    end function guided

    ! Stellt ein geführtes Netz in die Welt, wie es am Ort position mit der Drehung yaw um die Hochachse, pitch um x
    ! und roll um z (wie bei guide; fehlen sie, 0) und der Größe factor steht: Ecken, Normalen, Quader je Dreieck,
    ! dann die Quader des Baums von den Blättern zur Wurzel (seine Form bleibt die des Aufbaus; für die kleinen Netze
    ! von Türblättern genügt das). Jede Lage wird aus den Dreiecken im Raum des Körpers neu gerechnet, nichts läuft
    ! über die Schritte auf. Steht das Netz schon so, bleibt alles unverändert (moving falsch). Nichts wird angelegt.
    ! Nicken und Rollen wie beim Anlegen (laid): nur um die Hochachse; sonst mit der Drehung, die die Lage des Anlegens
    ! in die verlangte überführt.
    subroutine place(self, position, yaw, factor, pitch, roll)
        class(triangle_mesh), intent(inout) :: self
        real(c_float), intent(in) :: position(3), yaw, factor
        real(c_float), intent(in), optional :: pitch, roll

        real(c_float) :: c, s, v(3), low(3), high(3), axes(3, 3), tilt(2)
        integer :: t, k, node, i

        self%moving = .false.
        if (.not. allocated(self%local_corner)) return
        tilt = 0.0_c_float
        if (present(pitch)) tilt(1) = pitch
        if (present(roll)) tilt(2) = roll
        if (all([position, yaw, factor, tilt] == self%placed)) return
        if (all(tilt == self%laid)) then
            c = cos(yaw)
            s = sin(yaw)
            do concurrent (t = 1:size(self%local_normal, 2)) local(v, k)
                do k = 1, 3
                    v = self%local_corner(:, k, t) * factor
                    self%corner(:, k, t) = position + [c * v(1) + s * v(3), v(2), -s * v(1) + c * v(3)]
                end do
                v = self%local_normal(:, t)
                self%normal(:, t) = [c * v(1) + s * v(3), v(2), -s * v(1) + c * v(3)]
                self%triangle_low(:, t) = min(self%corner(:, 1, t), self%corner(:, 2, t), self%corner(:, 3, t))
                self%triangle_high(:, t) = max(self%corner(:, 1, t), self%corner(:, 2, t), self%corner(:, 3, t))
            end do
        else
            ! Die Dreiecke sind um laid gekippt: erst das zurücknehmen (transponiert), dann die volle Drehung.
            axes = matmul(turning_axes(yaw, tilt(1), tilt(2)), transpose(turning_axes(0.0_c_float, self%laid(1), &
                                                                                         self%laid(2))))
            do concurrent (t = 1:size(self%local_normal, 2)) local(v, k)
                do k = 1, 3
                    v = self%local_corner(:, k, t) * factor
                    self%corner(:, k, t) = position + axes(:, 1) * v(1) + axes(:, 2) * v(2) + axes(:, 3) * v(3)
                end do
                v = self%local_normal(:, t)
                self%normal(:, t) = axes(:, 1) * v(1) + axes(:, 2) * v(2) + axes(:, 3) * v(3)
                self%triangle_low(:, t) = min(self%corner(:, 1, t), self%corner(:, 2, t), self%corner(:, 3, t))
                self%triangle_high(:, t) = max(self%corner(:, 1, t), self%corner(:, 2, t), self%corner(:, 3, t))
            end do
        end if
        ! Kinder haben größere Nummern als ihre Eltern (beide Bauweisen legen den Knoten vor seinen Kindern an).
        do node = self%node_total, 1, -1
            if (self%node_left(node) == 0) then
                low = huge(1.0_c_float)
                high = -huge(1.0_c_float)
                do i = self%node_first(node), self%node_first(node) + self%node_count(node) - 1
                    low = min(low, self%triangle_low(:, self%order(i)))
                    high = max(high, self%triangle_high(:, self%order(i)))
                end do
            else
                low = min(self%node_low(:, self%node_left(node)), self%node_low(:, self%node_right(node)))
                high = max(self%node_high(:, self%node_left(node)), self%node_high(:, self%node_right(node)))
            end if
            self%node_low(:, node) = low
            self%node_high(:, node) = high
        end do
        if (self%node_total > 0) then
            self%low = self%node_low(:, 1)
            self%high = self%node_high(:, 1)
        end if
        self%placed = [position, yaw, factor, tilt]
        self%moving = .true.
    end subroutine place

    pure function triangle_count(self) result(count)
        class(triangle_mesh), intent(in) :: self
        integer :: count

        count = 0
        if (allocated(self%normal)) count = size(self%normal, 2)
    end function triangle_count

    ! Ordnet die Nummern in list aufsteigend nach key(Nummer). Sortieren durch Einfügen mit schrumpfender Schrittweite.
    pure subroutine sort_by(list, key)
        integer, intent(inout) :: list(:)
        real(c_float), intent(in) :: key(:)

        integer :: gap, i, j, held

        gap = size(list) / 2
        do while (gap > 0)
            do i = gap + 1, size(list)
                held = list(i)
                j = i
                do while (j > gap)
                    if (key(list(j - gap)) <= key(held)) exit
                    list(j) = list(j - gap)
                    j = j - gap
                end do
                list(j) = held
            end do
            gap = gap / 2
        end do
    end subroutine sort_by

    ! Nummern der Dreiecke, deren Quader den Quader low..high schneidet; es passen so viele, wie found lang ist.
    pure subroutine triangles_in_box(self, low, high, found, count, overflow)
        class(triangle_mesh), intent(in) :: self
        real(c_float), intent(in) :: low(3), high(3)
        integer, intent(inout) :: found(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow

        ! Median: höchstens 31 Ebenen; Oberfläche: Blätter spätestens auf Ebene 60.
        ! Auch der schnelle Baum braucht deshalb nie mehr als die vorhandenen 64 Stapelplätze.
        integer :: stack(STACK_DEPTH), top, node, i, t

        if (present(overflow)) overflow = .false.
        if (self%reference_boxes) then
            call self%triangles_in_box_reference(low, high, found, count, overflow)
            return
        end if

        count = 0
        if (self%node_total == 0) return
        top = 1
        stack(1) = 1
        do while (top > 0)
            node = stack(top)
            top = top - 1
            if (outside_box(self%node_low, self%node_high, node, low, high)) cycle
            if (self%node_left(node) == 0) then
                do i = self%node_first(node), self%node_first(node) + self%node_count(node) - 1
                    t = self%order(i)
                    if (outside_box(self%triangle_low, self%triangle_high, t, low, high)) cycle
                    if (count == size(found)) then
                        if (present(overflow)) overflow = .true.
                        return
                    end if
                    count = count + 1
                    found(count) = t
                end do
            else if (top + 2 <= STACK_DEPTH) then
                stack(top + 1) = self%node_left(node)
                stack(top + 2) = self%node_right(node)
                top = top + 2
            end if
        end do
    end subroutine triangles_in_box

    ! Alter Prüfweg mit unverändertem Präfix; overflow liefert nur den optionalen Überlaufhinweis.
    ! Nummern der Dreiecke, deren Quader den Quader low..high schneidet; es passen so viele, wie found lang ist.
    pure subroutine triangles_in_box_reference(self, low, high, found, count, overflow)
        class(triangle_mesh), intent(in) :: self
        real(c_float), intent(in) :: low(3), high(3)
        integer, intent(inout) :: found(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow

        integer :: stack(STACK_DEPTH), top, node, i, t

        if (present(overflow)) overflow = .false.
        count = 0
        if (self%node_total == 0) return
        top = 1
        stack(1) = 1
        do while (top > 0)
            node = stack(top)
            top = top - 1
            if (any(self%node_low(:, node) > high) .or. any(self%node_high(:, node) < low)) cycle
            if (self%node_left(node) == 0) then
                do i = self%node_first(node), self%node_first(node) + self%node_count(node) - 1
                    t = self%order(i)
                    if (any(minval(self%corner(:, :, t), dim=2) > high) .or. any(maxval(self%corner(:, :, t), dim=2) < low)) cycle
                    if (count == size(found)) then
                        if (present(overflow)) overflow = .true.
                        return
                    end if
                    count = count + 1
                    found(count) = t
                end do
            else if (top + 2 <= STACK_DEPTH) then
                stack(top + 1) = self%node_left(node)
                stack(top + 2) = self%node_right(node)
                top = top + 2
            end if
        end do
    end subroutine triangles_in_box_reference

    ! Nur skalare Vergleiche, keine Reduktionen und keine kleinen Feldabschnitte im Suchkern.
    pure function outside_box(box_low, box_high, item, low, high) result(outside)
        real(c_float), intent(in) :: box_low(:, :), box_high(:, :), low(3), high(3)
        integer, intent(in) :: item
        logical :: outside

        outside = box_low(1, item) > high(1) .or. box_low(2, item) > high(2) .or. box_low(3, item) > high(3) &
                  .or. box_high(1, item) < low(1) .or. box_high(2, item) < low(2) .or. box_high(3, item) < low(3)
    end function outside_box

    ! Erster Treffer eines Strahls von origin in Richtung unit (Länge 1) innerhalb von max_distance. Getroffen wird
    ! von beiden Seiten; normal zeigt dem Strahl entgegen.
    pure subroutine raycast(self, origin, unit, max_distance, struck, distance, normal, back, triangle)
        class(triangle_mesh), intent(in) :: self
        real(c_float), intent(in) :: origin(3), unit(3), max_distance
        logical, intent(out) :: struck
        real(c_float), intent(out) :: distance, normal(3)
        ! Ob das Dreieck von hinten getroffen wurde (normal zeigt trotzdem dem Strahl entgegen).
        integer, intent(out), optional :: triangle
        logical, intent(out), optional :: back

        real(c_float) :: edge_1(3), edge_2(3), p(3), q(3), s(3), det, u, v, t
        integer :: stack(STACK_DEPTH), top, node, i, tri

        struck = .false.
        distance = max_distance
        normal = 0.0_c_float
        if (present(triangle)) triangle = 0
        if (present(back)) back = .false.
        if (self%node_total == 0) return
        top = 1
        stack(1) = 1
        do while (top > 0)
            node = stack(top)
            top = top - 1
            if (.not. ray_meets_box(origin, unit, distance, self%node_low(:, node), self%node_high(:, node))) cycle
            if (self%node_left(node) /= 0) then
                if (top + 2 <= STACK_DEPTH) then
                    stack(top + 1) = self%node_left(node)
                    stack(top + 2) = self%node_right(node)
                    top = top + 2
                end if
                cycle
            end if
            do i = self%node_first(node), self%node_first(node) + self%node_count(node) - 1
                tri = self%order(i)
                edge_1 = self%corner(:, 2, tri) - self%corner(:, 1, tri)
                edge_2 = self%corner(:, 3, tri) - self%corner(:, 1, tri)
                p = cross(unit, edge_2)
                det = dot_product(edge_1, p)
                if (abs(det) < 1.0e-12_c_float) cycle
                s = origin - self%corner(:, 1, tri)
                u = dot_product(s, p) / det
                if (u < 0.0_c_float .or. u > 1.0_c_float) cycle
                q = cross(s, edge_1)
                v = dot_product(unit, q) / det
                if (v < 0.0_c_float .or. u + v > 1.0_c_float) cycle
                t = dot_product(edge_2, q) / det
                if (t < 0.0_c_float .or. t > distance) cycle
                if (present(triangle)) triangle = tri
                struck = .true.
                distance = t
                normal = self%normal(:, tri)
                if (present(back)) back = dot_product(normal, unit) > 0.0_c_float
                if (dot_product(normal, unit) > 0.0_c_float) normal = -normal
            end do
        end do
    end subroutine raycast

    ! Ob die Gerade des Strahls das Dreieck tri trifft (von welcher Seite auch immer) und bei welchem Weg t entlang
    ! unit; t kann negativ sein (hinter dem Anfang). Dieselbe Rechnung wie in raycast, das sie für sich behält (der
    ! häufige einfache Strahl bleibt, wie er gemessen ist).
    pure subroutine meet_triangle(self, tri, origin, unit, met, t)
        class(triangle_mesh), intent(in) :: self
        integer, intent(in) :: tri
        real(c_float), intent(in) :: origin(3), unit(3)
        logical, intent(out) :: met
        real(c_float), intent(out) :: t

        real(c_float) :: edge_1(3), edge_2(3), p(3), q(3), s(3), det, u, v

        met = .false.
        t = 0.0_c_float
        edge_1 = self%corner(:, 2, tri) - self%corner(:, 1, tri)
        edge_2 = self%corner(:, 3, tri) - self%corner(:, 1, tri)
        p = cross(unit, edge_2)
        det = dot_product(edge_1, p)
        if (abs(det) < 1.0e-12_c_float) return
        s = origin - self%corner(:, 1, tri)
        u = dot_product(s, p) / det
        if (u < 0.0_c_float .or. u > 1.0_c_float) return
        q = cross(s, edge_1)
        v = dot_product(unit, q) / det
        if (v < 0.0_c_float .or. u + v > 1.0_c_float) return
        t = dot_product(edge_2, q) / det
        met = .true.
    end subroutine meet_triangle

    ! Alle Treffer eines Strahls von origin in Richtung unit (Länge 1) innerhalb von max_distance, nach Entfernung
    ! geordnet; bei gleicher Entfernung die von vorn getroffene Fläche zuerst, dann das Dreieck mit der kleineren
    ! Nummer. Es passen so viele, wie distances lang ist; sind es mehr, bleiben die nächsten. Jedes Dreieck zählt
    ! für sich (ein Strahl genau durch eine gemeinsame Kante trifft beide Nachbarn); normals zeigen dem Strahl
    ! entgegen, backs sagt, welche von hinten getroffen sind.
    pure subroutine raycast_all(self, origin, unit, max_distance, distances, normals, backs, count, triangles, overflow)
        class(triangle_mesh), intent(in) :: self
        real(c_float), intent(in) :: origin(3), unit(3), max_distance
        real(c_float), intent(out) :: distances(:), normals(:, :)
        logical, intent(out) :: backs(:)
        integer, intent(out) :: count
        integer, intent(out), optional :: triangles(:)
        logical, intent(out), optional :: overflow

        real(c_float) :: t, reach
        integer :: stack(STACK_DEPTH), top, node, i, tri, place, offered, which(size(distances))
        logical :: met, behind

        if (present(overflow)) overflow = .false.
        if (present(triangles)) triangles = 0
        count = 0
        distances = 0.0_c_float
        normals = 0.0_c_float
        backs = .false.
        if (self%node_total == 0 .or. size(distances) == 0) return
        reach = max_distance
        top = 1
        stack(1) = 1
        do while (top > 0)
            node = stack(top)
            top = top - 1
            if (.not. ray_meets_box(origin, unit, reach, self%node_low(:, node), self%node_high(:, node))) cycle
            if (self%node_left(node) /= 0) then
                if (top + 2 <= STACK_DEPTH) then
                    stack(top + 1) = self%node_left(node)
                    stack(top + 2) = self%node_right(node)
                    top = top + 2
                end if
                cycle
            end if
            do i = self%node_first(node), self%node_first(node) + self%node_count(node) - 1
                tri = self%order(i)
                call meet_triangle(self, tri, origin, unit, met, t)
                if (.not. met) cycle
                if (t < 0.0_c_float .or. t > reach) cycle
                behind = dot_product(self%normal(:, tri), unit) > 0.0_c_float
                if (present(overflow)) then
                    if (count == size(distances)) overflow = .true.
                end if
                ! An seinen Platz in der Ordnung; ist die Liste voll, fällt der fernste Treffer heraus.
                place = min(count + 1, size(distances))
                if (place == count) then
                    if (.not. earlier(t, behind, tri, count)) cycle
                end if
                do while (place > 1)
                    if (.not. earlier(t, behind, tri, place - 1)) exit
                    distances(place) = distances(place - 1)
                    normals(:, place) = normals(:, place - 1)
                    backs(place) = backs(place - 1)
                    which(place) = which(place - 1)
                    place = place - 1
                end do
                distances(place) = t
                normals(:, place) = merge(-self%normal(:, tri), self%normal(:, tri), behind)
                backs(place) = behind
                which(place) = tri
                count = min(count + 1, size(distances))
                ! Eine volle Liste braucht nichts mehr hinter ihrem fernsten Treffer.
                if (count == size(distances)) reach = distances(count)
            end do
        end do

        if (present(overflow)) then
            ! Nur der seltene volle Vorrat braucht einen zusätzlichen lesenden Kontrollgang.
            if (count == size(distances)) then
                offered = 0
                do tri = 1, self%triangle_count()
                    call meet_triangle(self, tri, origin, unit, met, t)
                    if (.not. met) cycle
                    if (t < 0.0_c_float .or. t > max_distance) cycle
                    offered = offered + 1
                    if (offered > size(distances)) then
                        overflow = .true.
                        exit
                    end if
                end do
            end if
        end if
        if (present(triangles)) triangles(:count) = which(:count)

    contains

        ! Ob der neue Treffer vor dem auf dem Platz other steht.
        pure function earlier(way, behind_new, triangle, other) result(before)
            real(c_float), intent(in) :: way
            logical, intent(in) :: behind_new
            integer, intent(in) :: triangle, other
            logical :: before

            if (way /= distances(other)) then
                before = way < distances(other)
            else if (behind_new .neqv. backs(other)) then
                before = backs(other)
            else
                before = triangle < which(other)
            end if
        end function earlier
    end subroutine raycast_all

    ! Erster Treffer, der keine begehbare Fläche ist (Tritt-Prüfung der Spielfigur): Wie raycast, überspringt aber
    ! Treffer mit normal(2) >= walk_cosine. Eine Rampe vor einer Wand im selben Netz verbirgt die Wand so nicht; nur
    ! der erste Treffer hieße „keine Setzstufe“, und eine zu kurze Trittfläche gälte. Sind mehr Dreiecke im Weg, als
    ! der Vorrat fasst, gilt das als Wand.
    pure subroutine raycast_blocking(self, origin, unit, max_distance, walk_cosine, struck, distance, normal)
        class(triangle_mesh), intent(in) :: self
        real(c_float), intent(in) :: origin(3), unit(3), max_distance, walk_cosine
        logical, intent(out) :: struck
        real(c_float), intent(out) :: distance, normal(3)

        integer, parameter :: HITS = 64
        real(c_float) :: ways(HITS), normals(3, HITS)
        logical :: backs(HITS), overflow
        integer :: count, i

        struck = .false.
        distance = 0.0_c_float
        normal = 0.0_c_float
        call self%raycast_all(origin, unit, max_distance, ways, normals, backs, count, overflow=overflow)
        if (overflow) then
            struck = .true.
            distance = max_distance
            return
        end if
        do i = 1, count
            if (normals(2, i) >= walk_cosine) cycle
            struck = .true.
            distance = ways(i)
            normal = normals(:, i)
            return
        end do
    end subroutine raycast_blocking

    pure function part_of(self, triangle) result(part)
        class(triangle_mesh), intent(in) :: self
        integer, intent(in) :: triangle
        integer :: part

        part = 0
        if (.not. allocated(self%part)) return
        if (triangle < 1 .or. triangle > size(self%part)) return
        part = int(self%part(triangle))
    end function part_of

    pure function surface_of(self, part, fallback) result(surface)
        class(triangle_mesh), intent(in) :: self
        integer, intent(in) :: part, fallback
        integer :: surface

        surface = fallback
        if (.not. allocated(self%materials)) return
        if (part < 1 .or. part > size(self%materials)) return
        if (self%materials(part)%surface >= 0) surface = self%materials(part)%surface
    end function surface_of

    ! Der Rahmen um alle Dreiecke; bei einem leeren Netz liegt low über high.
    pure subroutine frame(self, low, high)
        class(triangle_mesh), intent(in) :: self
        real(c_float), intent(out) :: low(3), high(3)

        low = huge(1.0_c_float)
        high = -huge(1.0_c_float)
        if (self%node_total == 0) return
        low = self%node_low(:, 1)
        high = self%node_high(:, 1)
    end subroutine frame

    pure function ray_meets_box(origin, unit, max_distance, low, high) result(meets)
        real(c_float), intent(in) :: origin(3), unit(3), max_distance, low(3), high(3)
        logical :: meets

        real(c_float) :: enter, leave, near, far
        integer :: axis

        meets = .false.
        enter = 0.0_c_float
        leave = max_distance
        do axis = 1, 3
            if (abs(unit(axis)) < 1.0e-9_c_float) then
                if (origin(axis) < low(axis) .or. origin(axis) > high(axis)) return
                cycle
            end if
            near = (low(axis) - origin(axis)) / unit(axis)
            far = (high(axis) - origin(axis)) / unit(axis)
            enter = max(enter, min(near, far))
            leave = min(leave, max(near, far))
            if (enter > leave) return
        end do
        meets = .true.
    end function ray_meets_box

    pure function cross(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    ! Der Punkt des Dreiecks a, b, c, der p am nächsten liegt. inside: Er liegt im Inneren der Fläche, nicht auf
    ! einer Kante oder Ecke. (Nach Ericson, Real-Time Collision Detection.)
    pure subroutine closest_on_triangle(p, a, b, c, nearest, inside)
        real(c_float), intent(in) :: p(3), a(3), b(3), c(3)
        real(c_float), intent(out) :: nearest(3)
        logical, intent(out) :: inside

        real(c_float) :: ab(3), ac(3), ap(3), bp(3), cp(3), d1, d2, d3, d4, d5, d6, va, vb, vc, v, w, total

        inside = .false.
        ab = b - a
        ac = c - a
        ap = p - a
        d1 = dot_product(ab, ap)
        d2 = dot_product(ac, ap)
        if (d1 <= 0.0_c_float .and. d2 <= 0.0_c_float) then
            nearest = a
            return
        end if
        bp = p - b
        d3 = dot_product(ab, bp)
        d4 = dot_product(ac, bp)
        if (d3 >= 0.0_c_float .and. d4 <= d3) then
            nearest = b
            return
        end if
        vc = d1 * d4 - d3 * d2
        if (vc <= 0.0_c_float .and. d1 >= 0.0_c_float .and. d3 <= 0.0_c_float) then
            nearest = a + ab * (d1 / (d1 - d3))
            return
        end if
        cp = p - c
        d5 = dot_product(ab, cp)
        d6 = dot_product(ac, cp)
        if (d6 >= 0.0_c_float .and. d5 <= d6) then
            nearest = c
            return
        end if
        vb = d5 * d2 - d1 * d6
        if (vb <= 0.0_c_float .and. d2 >= 0.0_c_float .and. d6 <= 0.0_c_float) then
            nearest = a + ac * (d2 / (d2 - d6))
            return
        end if
        va = d3 * d6 - d5 * d4
        if (va <= 0.0_c_float .and. d4 - d3 >= 0.0_c_float .and. d5 - d6 >= 0.0_c_float) then
            nearest = b + (c - b) * ((d4 - d3) / ((d4 - d3) + (d5 - d6)))
            return
        end if
        total = va + vb + vc
        v = vb / total
        w = vc / total
        nearest = a + ab * v + ac * w
        inside = .true.
    end subroutine closest_on_triangle

    ! Die nächsten Punkte zwischen der Strecke s0..s1 und dem Dreieck a, b, c. Geprüft werden beide Enden der Strecke
    ! gegen die Fläche und die Strecke gegen jede Kante; durchstößt die Strecke das Dreieck, fallen beide Punkte am
    ! Durchstoßpunkt zusammen. inside wie bei closest_on_triangle.
    pure subroutine closest_segment_triangle(s0, s1, a, b, c, on_segment, on_triangle, inside)
        real(c_float), intent(in) :: s0(3), s1(3), a(3), b(3), c(3)
        real(c_float), intent(out) :: on_segment(3), on_triangle(3)
        logical, intent(out) :: inside

        real(c_float) :: best, distance, candidate(3), other(3), normal(3), side_0, side_1, t, corners(3, 3)
        logical :: interior
        integer :: edge

        ! Durchstoß: Die Enden liegen auf verschiedenen Seiten der Ebene, und der Schnittpunkt liegt im Dreieck.
        normal = cross(b - a, c - a)
        side_0 = dot_product(s0 - a, normal)
        side_1 = dot_product(s1 - a, normal)
        if (side_0 * side_1 < 0.0_c_float) then
            t = side_0 / (side_0 - side_1)
            candidate = s0 + (s1 - s0) * t
            call closest_on_triangle(candidate, a, b, c, other, interior)
            if (interior) then
                on_segment = candidate
                on_triangle = candidate
                inside = .true.
                return
            end if
        end if

        call closest_on_triangle(s0, a, b, c, on_triangle, inside)
        on_segment = s0
        best = sum((on_triangle - s0)**2)
        call closest_on_triangle(s1, a, b, c, other, interior)
        distance = sum((other - s1)**2)
        if (distance < best) then
            best = distance
            on_segment = s1
            on_triangle = other
            inside = interior
        end if
        corners(:, 1) = a
        corners(:, 2) = b
        corners(:, 3) = c
        do edge = 1, 3
            call closest_between_segments(s0, s1, corners(:, edge), corners(:, mod(edge, 3) + 1), candidate, other)
            distance = sum((other - candidate)**2)
            if (distance < best) then
                best = distance
                on_segment = candidate
                on_triangle = other
                inside = .false.
            end if
        end do
    end subroutine closest_segment_triangle

    ! Die nächsten Punkte zweier Strecken p0..p1 und q0..q1.
    pure subroutine closest_between_segments(p0, p1, q0, q1, on_p, on_q)
        real(c_float), intent(in) :: p0(3), p1(3), q0(3), q1(3)
        real(c_float), intent(out) :: on_p(3), on_q(3)

        real(c_float) :: d1(3), d2(3), r(3), a, e, f, b, c, denominator, s, t

        d1 = p1 - p0
        d2 = q1 - q0
        r = p0 - q0
        a = dot_product(d1, d1)
        e = dot_product(d2, d2)
        f = dot_product(d2, r)
        if (a <= 1.0e-12_c_float .and. e <= 1.0e-12_c_float) then
            s = 0.0_c_float
            t = 0.0_c_float
        else if (a <= 1.0e-12_c_float) then
            s = 0.0_c_float
            t = min(max(f / e, 0.0_c_float), 1.0_c_float)
        else
            c = dot_product(d1, r)
            if (e <= 1.0e-12_c_float) then
                t = 0.0_c_float
                s = min(max(-c / a, 0.0_c_float), 1.0_c_float)
            else
                b = dot_product(d1, d2)
                denominator = a * e - b * b
                s = 0.0_c_float
                if (denominator > 1.0e-12_c_float) s = min(max((b * f - c * e) / denominator, 0.0_c_float), 1.0_c_float)
                t = (b * s + f) / e
                if (t < 0.0_c_float) then
                    t = 0.0_c_float
                    s = min(max(-c / a, 0.0_c_float), 1.0_c_float)
                else if (t > 1.0_c_float) then
                    t = 1.0_c_float
                    s = min(max((b - c) / a, 0.0_c_float), 1.0_c_float)
                end if
            end if
        end if
        on_p = p0 + d1 * s
        on_q = q0 + d2 * t
    end subroutine closest_between_segments

end module collision_mesh
