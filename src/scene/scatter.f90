! Bewuchs und Kleinkram: sehr viele kleine Exemplare eines Modells (Grasbüschel, Steine, Laub), die nur gezeichnet
! werden. Sie sind keine Entities: Eine Schicht hält ihre Matrizen in Zellen, und je Bild wählt collect die Zellen
! im Blick und in Reichweite. In die Ferne dünnt jede Zelle aus (ihre Exemplare stehen in zufälliger Reihenfolge,
! gezeigt werden die ersten), bis sie bei far ganz entfällt. Reine Rechnung ohne Grafik und ohne Physik; wo die
! Exemplare stehen, bestimmt der Aufrufer (api_scatter tastet dafür den Boden ab).
module scatter
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: scatter_field, scatter_layer, instance_matrix, noise, noise_bits, cell_seed_of, density_at

    integer, parameter, public :: MAX_LAYERS = 64
    ! Bis zu diesem Anteil von far stehen alle Exemplare einer Zelle, dahinter werden es gleichmäßig weniger.
    real(c_float), parameter, public :: FULL_SHARE = 0.5_c_float
    ! Breite des Bands im Rang, über das ein Exemplar im Vertex-Shader von nichts auf volle Größe wächst
    ! (shaders/mesh.vert rechnet mit derselben Zahl).
    real(c_float), parameter :: FADE_BAND = 0.12_c_float

    type :: scatter_layer
        logical :: used = .false.
        integer :: model = 0
        real(c_float) :: far = 60.0_c_float
        ! Größe von bis, kleinster Anteil der Bodennormale nach oben, an dem noch etwas steht, und ob sich die
        ! Exemplare an den Boden schmiegen (sonst stehen sie senkrecht).
        real(c_float) :: min_scale = 0.8_c_float, max_scale = 1.2_c_float, min_up = 0.7_c_float
        logical :: align = .false.
        ! Wo wie viel steht: eine Dichtekarte über der Fläche, die gerade verteilt wird (Helligkeit eines Bildes von
        ! 0 bis 1; nicht alloziert: überall voll), und Büschel: ein Rauschen mit Flecken der Größe clump_size, das
        ! die Dichte um bis zu clump_strength (0 bis 1) ausdünnt, damit eine Wiese nicht wie gesät aussieht.
        real(c_float), allocatable :: mask(:, :)
        real(c_float) :: clump_size = 0.0_c_float
        real(c_float) :: clump_strength = 0.0_c_float
        ! Um so viel ist das Rauschen der Büschel verschoben: Zwei Schichten mit verschiedener Verschiebung haben
        ! ihre Flecken an verschiedenen Stellen (Steine häufen sich nicht dort, wo das Gras dicht steht).
        real(c_float) :: clump_shift(2) = 0.0_c_float
        ! Zum Rand der Fläche hin dünnt die Schicht über diese Strecke aus, statt an einer geraden Kante zu enden.
        real(c_float) :: feather = 0.0_c_float
        ! Wo die Art wächst: nur zwischen diesen Höhen der Welt, nur wo der Boden mindestens so steil ist (als
        ! größter Anteil der Bodennormale nach oben; 1: überall).
        real(c_float) :: low = -huge(1.0_c_float), high = huge(1.0_c_float), max_up = 1.0_c_float
        ! Aussehen: wie stark sich die Exemplare in Helligkeit und Farbton unterscheiden (0 bis 1), wie stark ihr
        ! Fuß abgedunkelt ist (0 bis 1; dort liegt in Wirklichkeit Schatten der Nachbarn) und bis in welche Höhe
        ! (für ein Exemplar der Größe 1).
        real(c_float) :: vary = 0.5_c_float, foot = 0.35_c_float, foot_height = 0.25_c_float
        ! Für das nächste Verteilen (api_scatter_fill): nur Zellen, deren Mitte im Fenster liegt (x0, z0, x1, z1;
        ! ohne Fenster alle), und mit welcher Gruppe sie angelegt werden.
        logical :: windowed = .false.
        real(c_float) :: window(4) = 0.0_c_float
        integer :: fill_group = 0
        integer :: cells = 0, stored = 0
        ! Je Zelle ihre Gruppe (0: keine): Welten legen den Bewuchs einer Kachel als Gruppe an und nehmen ihn beim
        ! Abräumen wieder heraus (remove_group).
        integer, allocatable :: cell_first(:), cell_size(:), cell_group(:)
        real(c_float), allocatable :: cell_center(:, :), cell_radius(:)
        real(c_float), allocatable :: matrices(:, :, :)
    end type scatter_layer

    type :: scatter_field
        type(scatter_layer) :: layers(MAX_LAYERS)
    contains
        procedure :: create
        procedure :: remove
        procedure :: add_cell
        procedure :: remove_group
        procedure :: collect
    end type scatter_field

contains

    ! Legt eine Schicht für das Modell mit der Nummer model an, sichtbar bis far; liefert ihre Nummer oder 0.
    function create(self, model, far) result(layer)
        class(scatter_field), intent(inout) :: self
        integer, intent(in) :: model
        real(c_float), intent(in) :: far
        integer :: layer

        integer :: i

        layer = 0
        do i = 1, MAX_LAYERS
            if (.not. self%layers(i)%used) then
                layer = i
                exit
            end if
        end do
        if (layer == 0) return
        self%layers(layer) = scatter_layer(used=.true., model=model, far=max(far, 1.0_c_float))
        allocate (self%layers(layer)%cell_first(16), self%layers(layer)%cell_size(16), self%layers(layer)%cell_group(16))
        allocate (self%layers(layer)%cell_center(3, 16), self%layers(layer)%cell_radius(16))
        allocate (self%layers(layer)%matrices(4, 4, 256))
    end function create

    subroutine remove(self, layer)
        class(scatter_field), intent(inout) :: self
        integer, intent(in) :: layer

        if (layer < 1 .or. layer > MAX_LAYERS) return
        self%layers(layer) = scatter_layer()
    end subroutine remove

    ! Hängt der Schicht eine Zelle mit diesen Exemplaren an. reach: so weit reicht ein Exemplar von seinem Ort;
    ! group: die Gruppe der Zelle (Vorgabe 0), über die remove_group sie wieder herausnimmt.
    subroutine add_cell(self, layer, matrices, reach, group)
        class(scatter_field), intent(inout) :: self
        integer, intent(in) :: layer
        real(c_float), intent(in) :: matrices(:, :, :), reach
        integer, intent(in), optional :: group

        real(c_float), allocatable :: more(:, :, :), more_center(:, :), more_radius(:)
        integer, allocatable :: more_first(:), more_size(:), more_group(:)
        real(c_float) :: center(3)
        integer :: n, i, cell

        n = size(matrices, 3)
        if (layer < 1 .or. layer > MAX_LAYERS .or. n == 0) return
        associate (l => self%layers(layer))
            if (.not. l%used) return
            if (l%cells == size(l%cell_first)) then
                allocate (more_first(2 * l%cells), more_size(2 * l%cells), more_center(3, 2 * l%cells), more_radius(2 * l%cells))
                allocate (more_group(2 * l%cells))
                more_first(:l%cells) = l%cell_first
                more_size(:l%cells) = l%cell_size
                more_group(:l%cells) = l%cell_group
                call move_alloc(more_group, l%cell_group)
                more_center(:, :l%cells) = l%cell_center
                more_radius(:l%cells) = l%cell_radius
                call move_alloc(more_first, l%cell_first)
                call move_alloc(more_size, l%cell_size)
                call move_alloc(more_center, l%cell_center)
                call move_alloc(more_radius, l%cell_radius)
            end if
            if (l%stored + n > size(l%matrices, 3)) then
                allocate (more(4, 4, max(2 * size(l%matrices, 3), l%stored + n)))
                more(:, :, :l%stored) = l%matrices(:, :, :l%stored)
                call move_alloc(more, l%matrices)
            end if
            l%cells = l%cells + 1
            cell = l%cells
            l%cell_first(cell) = l%stored
            l%cell_size(cell) = n
            l%cell_group(cell) = 0
            if (present(group)) l%cell_group(cell) = group
            l%matrices(:, :, l%stored + 1:l%stored + n) = matrices
            ! Jedes Exemplar bekommt seinen Rang in der Zelle (von 0 bis 1) in die sonst leere letzte Zeile seiner
            ! Matrix: Der Vertex-Shader lässt es danach in die Ferne weich schrumpfen, statt dass es mit einem
            ! Schlag fehlt. Gezeigt werden je Zelle die niedrigsten Ränge (collect), passend dazu.
            do i = 1, n
                l%matrices(4, 1, l%stored + i) = (real(i, c_float) - 0.5_c_float) / real(n, c_float)
            end do
            l%stored = l%stored + n
            center = sum(matrices(1:3, 4, :), dim=2) / real(n, c_float)
            l%cell_center(:, cell) = center
            l%cell_radius(cell) = 0.0_c_float
            do i = 1, n
                l%cell_radius(cell) = max(l%cell_radius(cell), norm2(matrices(1:3, 4, i) - center))
            end do
            l%cell_radius(cell) = l%cell_radius(cell) + reach
        end associate
    end subroutine add_cell

    ! Nimmt alle Zellen der Gruppe group aus der Schicht; die übrigen behalten ihre Reihenfolge und ihre Matrizen.
    subroutine remove_group(self, layer, group)
        class(scatter_field), intent(inout) :: self
        integer, intent(in) :: layer, group

        integer :: cell, kept, stored, n

        if (layer < 1 .or. layer > MAX_LAYERS) return
        associate (l => self%layers(layer))
            if (.not. l%used) return
            kept = 0
            stored = 0
            do cell = 1, l%cells
                if (l%cell_group(cell) == group) cycle
                kept = kept + 1
                n = l%cell_size(cell)
                ! Nach vorn rücken; Quelle und Ziel überlappen höchstens so, dass das Ziel vorn liegt.
                if (l%cell_first(cell) /= stored) then
                    l%matrices(:, :, stored + 1:stored + n) = l%matrices(:, :, l%cell_first(cell) + 1:l%cell_first(cell) + n)
                end if
                l%cell_first(kept) = stored
                l%cell_size(kept) = n
                l%cell_group(kept) = l%cell_group(cell)
                l%cell_center(:, kept) = l%cell_center(:, cell)
                l%cell_radius(kept) = l%cell_radius(cell)
                stored = stored + n
            end do
            l%cells = kept
            l%stored = stored
        end associate
    end subroutine remove_group

    ! Schreibt die Matrizen der Exemplare der Schicht, die in den Sichtebenen planes und in Reichweite von eye
    ! liegen, hinter die ersten used Plätze von out und zählt used weiter; listed: wie viele es wurden.
    ! Mit missed: wie viele Exemplare im Blick keinen Platz mehr in out fanden.
    subroutine collect(self, layer, planes, eye, out, used, listed, missed)
        class(scatter_field), intent(in) :: self
        integer, intent(in) :: layer
        real(c_float), intent(in) :: planes(4, 6), eye(3)
        real(c_float), intent(inout) :: out(:, :, :)
        integer, intent(inout) :: used
        integer, intent(out) :: listed
        integer, intent(out), optional :: missed

        real(c_float) :: distance, share
        integer :: cell, n, plane, wanted
        logical :: outside

        listed = 0
        if (present(missed)) missed = 0
        associate (l => self%layers(layer))
            if (.not. l%used) return
            do cell = 1, l%cells
                distance = norm2(l%cell_center(:, cell) - eye) - l%cell_radius(cell)
                if (distance >= l%far) cycle
                outside = .false.
                do plane = 1, 6
                    if (dot_product(planes(1:3, plane), l%cell_center(:, cell)) + planes(4, plane) < -l%cell_radius(cell)) then
                        outside = .true.
                        exit
                    end if
                end do
                if (outside) cycle
                share = min(1.0_c_float, (l%far - distance) / (l%far * (1.0_c_float - FULL_SHARE)))
                ! Aufgerundet: lieber eines zu viel, das der Shader ohnehin schrumpfen lässt, als eines zu wenig.
                wanted = min(ceiling(share * (1.0_c_float + FADE_BAND) * real(l%cell_size(cell), c_float)), l%cell_size(cell))
                n = min(wanted, size(out, 3) - used)
                if (present(missed)) missed = missed + max(wanted, 0) - max(n, 0)
                if (n <= 0) cycle
                out(:, :, used + 1:used + n) = l%matrices(:, :, l%cell_first(cell) + 1:l%cell_first(cell) + n)
                used = used + n
                listed = listed + n
            end do
        end associate
    end subroutine collect

    ! Anteil der vollen Dichte am Ort (x, z) der Welt, der in der Fläche bei (u, v) liegt (beide von 0 bis 1; u
    ! entlang x, v entlang z): Dichtekarte mal Büschel.
    pure function density_at(layer, u, v, x, z) result(share)
        type(scatter_layer), intent(in) :: layer
        real(c_float), intent(in) :: u, v, x, z
        real(c_float) :: share

        real(c_float) :: fx, fz, low, high, patch
        integer :: column, row, cx, cz

        share = 1.0_c_float
        if (allocated(layer%mask)) then
            column = min(max(int(u * real(size(layer%mask, 1), c_float)) + 1, 1), size(layer%mask, 1))
            row = min(max(int(v * real(size(layer%mask, 2), c_float)) + 1, 1), size(layer%mask, 2))
            share = layer%mask(column, row)
        end if
        if (layer%clump_size > 0.0_c_float .and. layer%clump_strength > 0.0_c_float) then
            ! Weich gemischtes Rauschen über einem Gitter der Fleckengröße, mit steiler Schwelle: deutliche Büschel
            ! und Lücken statt eines gleichmäßigen Schleiers.
            cx = floor((x + layer%clump_shift(1)) / layer%clump_size)
            cz = floor((z + layer%clump_shift(2)) / layer%clump_size)
            fx = (x + layer%clump_shift(1)) / layer%clump_size - real(cx, c_float)
            fz = (z + layer%clump_shift(2)) / layer%clump_size - real(cz, c_float)
            fx = fx * fx * (3.0_c_float - 2.0_c_float * fx)
            fz = fz * fz * (3.0_c_float - 2.0_c_float * fz)
            low = noise(cx, cz) + (noise(cx + 1, cz) - noise(cx, cz)) * fx
            high = noise(cx, cz + 1) + (noise(cx + 1, cz + 1) - noise(cx, cz + 1)) * fx
            patch = low + (high - low) * fz
            patch = min(max((patch - 0.35_c_float) / 0.3_c_float, 0.0_c_float), 1.0_c_float)
            share = share * (1.0_c_float - layer%clump_strength * (1.0_c_float - patch))
        end if
    end function density_at

    ! Eine Zahl von 0 bis unter 1, fest für jedes Paar aus seed und index: So steht eine Wiese bei jedem Start
    ! gleich, und jede Zelle hängt nur von ihrem eigenen Ort ab.
    pure function noise(seed, index) result(value)
        integer, intent(in) :: seed, index
        real(c_float) :: value

        value = real(noise_bits(seed, index), c_float) / 16777216.0_c_float
    end function noise

    ! Die 24 Bit, aus denen noise seine Zahl macht. Die beiden Produkte gelten modulo 2**32; gerechnet werden sie in
    ! 64 Bit und dann gekürzt (wrapped): In 32 Bit laufen sie über, und das ist in Fortran nicht definiert (der
    ! Sanitizer meldet es, und ein Compiler dürfte anders rechnen). An diesen Bits hängt jedes Bild mit Bewuchs.
    pure function noise_bits(seed, index) result(bits)
        integer, intent(in) :: seed, index
        integer :: bits

        integer(int64), parameter :: FACTOR = 73244475_int64
        integer(c_int32_t) :: h

        h = ieor(int(seed, c_int32_t), ishft(int(index, c_int32_t), 13))
        h = wrapped(int(ieor(h, ishft(h, -7)), int64) * FACTOR)
        h = wrapped(int(ieor(h, ishft(h, -11)), int64) * FACTOR)
        h = ieor(h, ishft(h, -15))
        bits = int(iand(h, 16777215_c_int32_t))
    end function noise_bits

    ! Startwert der Zufallszahlen einer Zelle (Spalte i, Zeile j) beim Verteilen mit dem Startwert seed der Schicht:
    ! seed * 7919 + i * 104729 + j * 1299721 modulo 2**32, aus demselben Grund in 64 Bit gerechnet und gekürzt
    ! (große Startwerte und weite Flächen laufen in 32 Bit über).
    ! Mit shift kommt diese Zahl dazu (für eine zweite Folge derselben Zelle).
    pure function cell_seed_of(seed, i, j, shift) result(cell_seed)
        integer, intent(in) :: seed, i, j
        integer, intent(in), optional :: shift
        integer :: cell_seed

        integer(int64) :: wide

        wide = int(seed, int64) * 7919_int64 + int(i, int64) * 104729_int64 + int(j, int64) * 1299721_int64
        if (present(shift)) wide = wide + int(shift, int64)
        cell_seed = int(wrapped(wide))
    end function cell_seed_of

    ! Die unteren 32 Bit von wide als Zahl mit Vorzeichen: was eine Rechnung in 32 Bit ergibt, die überlaufen darf.
    pure function wrapped(wide) result(narrow)
        integer(int64), intent(in) :: wide
        integer(c_int32_t) :: narrow

        integer(int64) :: low

        low = iand(wide, 4294967295_int64)
        if (low >= 2147483648_int64) low = low - 4294967296_int64
        narrow = int(low, c_int32_t)
    end function wrapped

    ! Matrix eines Exemplars am Ort position: um turn um seine Hochachse gedreht, auf size skaliert und, mit align,
    ! mit der Hochachse entlang der Bodennormale normal statt senkrecht.
    pure function instance_matrix(position, normal, turn, size, align) result(m)
        real(c_float), intent(in) :: position(3), normal(3), turn, size
        logical, intent(in) :: align
        real(c_float) :: m(4, 4)

        real(c_float) :: up(3), side(3), front(3), ahead(3)

        up = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        if (align .and. norm2(normal) > 1.0e-6_c_float) up = normal / norm2(normal)
        ahead = [sin(turn), 0.0_c_float, cos(turn)]
        side = [ahead(2) * up(3) - ahead(3) * up(2), ahead(3) * up(1) - ahead(1) * up(3), ahead(1) * up(2) - ahead(2) * up(1)]
        side = -side / norm2(side)
        front = [side(2) * up(3) - side(3) * up(2), side(3) * up(1) - side(1) * up(3), side(1) * up(2) - side(2) * up(1)]
        m = 0.0_c_float
        m(1:3, 1) = side * size
        m(1:3, 2) = up * size
        m(1:3, 3) = front * size
        m(1:3, 4) = position
        m(4, 4) = 1.0_c_float
    end function instance_matrix

end module scatter
