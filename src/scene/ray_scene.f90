! Strahlen gegen die Dreiecke einer ganzen Szene, für das Vorberechnen von Licht (light_bake.f90): alle Dreiecke in
! Weltkoordinaten und darüber ein Baum aus Quadern, der nach Oberfläche teilt (je Achse einige Fächer über die
! Schwerpunkte; die Grenze mit der kleinsten Summe aus Oberfläche mal Zahl der Dreiecke beider Seiten gewinnt).
! Gemessen gegen den Baum der Physik (collision_mesh.f90, Teilung an der Mitte): das Vier- bis Siebenfache an Strahlen
! je Sekunde.
! Reine Rechnung ohne Grafik. Nach build wird nur noch gelesen: Strahlen dürfen aus vielen Threads zugleich kommen.
module ray_scene
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    implicit none
    private

    public :: traced_scene

    ! So viele Dreiecke hält ein Blatt höchstens (tiefer als MAX_DEPTH wird nicht geteilt, dann sind es mehr).
    integer, parameter :: LEAF_SIZE = 4
    integer, parameter :: BINS = 16
    integer, parameter :: MAX_DEPTH = 60
    integer, parameter :: STACK_DEPTH = MAX_DEPTH + 4
    ! Ein Dreieck gilt um diesen Anteil über seine Kanten hinaus als getroffen: Zwischen zwei Dreiecken, die eine
    ! Kante teilen, rutscht so kein Strahl durch die Rundung.
    real(c_float), parameter :: EDGE_SLACK = 1.0e-5_c_float
    ! Ein Dreieck, dessen doppelte Fläche unter diesem Anteil am Quadrat seiner längsten Kante liegt, entfällt.
    real(c_float), parameter :: SLIVER = 1.0e-6_c_float
    real(c_float), parameter :: MISSED = huge(1.0_c_float)
    ! Abschnitte des Baus in Teilen (build_step): Quader eines Knotens, Fächer, Teilen, zuletzt Umordnen.
    integer, parameter :: REORDER_COST = 4
    integer, parameter :: PHASE_PREPARE = 5, PHASE_BOUNDS = 1, PHASE_BINS = 2, PHASE_SPLIT = 3, PHASE_REORDER = 4

    ! Stand eines Baus in Teilen: Schwerpunkte und Quader je Dreieck, die Reihenfolge, der Stapel offener Knoten
    ! (Knoten, erstes und letztes Dreieck, Tiefe) und was der oberste gerade sammelt.
    type :: build_state
        real(c_float), allocatable :: centroid(:, :), low_of(:, :), high_of(:, :)
        integer, allocatable :: order(:)
        ! Beim Umordnen: die Dreiecke in der Reihenfolge der Blätter.
        real(c_float), allocatable :: corner(:, :, :), normal(:, :), uv(:, :, :)
        integer, allocatable :: tag(:)
        integer :: item(4, STACK_DEPTH + 2) = 0
        integer :: top = 0, phase = 0, cursor = 1, used = 0, a = 0, b = 0, best_axis = 0, best_bin = 0
        real(c_float) :: low(3) = 0, high(3) = 0, center_low(3) = 0, center_high(3) = 0, best_cost = 0
        integer :: bin_count(BINS, 3) = 0
        real(c_float) :: bin_low(3, BINS, 3) = 0, bin_high(3, BINS, 3) = 0
    end type build_state

    type :: traced_scene
        ! Dreiecke, nach build in der Reihenfolge der Blätter: Ecken (Koordinate, Ecke, Dreieck), Normale der
        ! Vorderseite (Länge 1) und die Marke, die der Aufrufer beim Eintragen mitgab (etwa die Nummer einer Farbe).
        real(c_float), allocatable :: corner(:, :, :)
        real(c_float), allocatable :: normal(:, :)
        integer, allocatable :: tag(:)
        ! Texturkoordinaten der Ecken (Koordinate, Ecke, Dreieck); 0, wo beim Eintragen keine mitkamen.
        real(c_float), allocatable :: uv(:, :, :)
        integer :: count = 0
        ! Knoten des Baums: der Quader (untere Ecke in 1:3, obere in 4:6) und zwei Zahlen. Bei einem Blatt das erste
        ! Dreieck und ihre Zahl; bei einem inneren Knoten das linke Kind und 0 (das rechte folgt direkt darauf).
        real(c_float), allocatable :: bounds(:, :)
        integer, allocatable :: first(:), total(:)
        integer :: nodes = 0
        logical :: built = .false.
        type(build_state) :: work
    contains
        procedure :: add
        procedure :: reserve
        procedure :: build
        procedure :: build_start
        procedure :: build_step
        procedure :: closest
        procedure :: occluded
        procedure :: uv_at
        procedure :: frame
    end type traced_scene

contains

    ! Trägt Dreiecke ein: positions (3, Anzahl) und indices (je drei, ab 0), mit transform in die Welt gebracht, alle
    ! mit der Marke tag. Dreiecke ohne Fläche entfallen, auch Splitter, die millionenfach länger sind als breit.
    ! uvs (2, Anzahl): Texturkoordinaten zu denselben Eckpunkten, für uv_at. Danach muss build laufen.
    subroutine add(self, positions, indices, transform, tag, uvs)
        class(traced_scene), intent(inout) :: self
        real(c_float), intent(in) :: positions(:, :), transform(4, 4)
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in) :: tag
        real(c_float), intent(in), optional :: uvs(:, :)

        real(c_float), allocatable :: corner(:, :, :), normal(:, :), uv(:, :, :)
        integer, allocatable :: tags(:)
        real(c_float) :: a(3), b(3), c(3), across(3), area, longest
        integer :: triangle, needed, room

        self%built = .false.
        needed = self%count + size(indices) / 3
        room = 0
        if (allocated(self%tag)) room = size(self%tag)
        if (needed > room) then
            room = max(needed, 2 * room, 1024)
            allocate (corner(3, 3, room), normal(3, room), tags(room), uv(2, 3, room))
            if (self%count > 0) then
                uv(:, :, :self%count) = self%uv(:, :, :self%count)
                corner(:, :, :self%count) = self%corner(:, :, :self%count)
                normal(:, :self%count) = self%normal(:, :self%count)
                tags(:self%count) = self%tag(:self%count)
            end if
            call move_alloc(corner, self%corner)
            call move_alloc(normal, self%normal)
            call move_alloc(tags, self%tag)
            call move_alloc(uv, self%uv)
        end if
        do triangle = 1, size(indices) / 3
            a = matmul(transform(1:3, 1:3), positions(1:3, indices(3 * triangle - 2) + 1)) + transform(1:3, 4)
            b = matmul(transform(1:3, 1:3), positions(1:3, indices(3 * triangle - 1) + 1)) + transform(1:3, 4)
            c = matmul(transform(1:3, 1:3), positions(1:3, indices(3 * triangle) + 1)) + transform(1:3, 4)
            across = cross(b - a, c - a)
            area = norm2(across)
            ! Ohne Fläche, auch gemessen an den Kanten: Fallen zwei Ecken (fast) zusammen, ist das Kreuzprodukt nur
            ! noch Rundung, und die fällt je nach Übersetzung verschieden aus (mit zusammengezogenem Malnehmen und
            ! Addieren im Profil release kam bei den Polen einer Kapsel 1e-10 statt 1e-19 heraus, mit beliebiger
            ! Normale).
            longest = max(dot_product(b - a, b - a), dot_product(c - a, c - a), dot_product(c - b, c - b))
            if (area < 1.0e-12_c_float .or. area < SLIVER * longest) cycle
            self%count = self%count + 1
            self%corner(:, 1, self%count) = a
            self%corner(:, 2, self%count) = b
            self%corner(:, 3, self%count) = c
            self%normal(:, self%count) = across / area
            self%tag(self%count) = tag
            if (present(uvs)) then
                self%uv(:, 1, self%count) = uvs(1:2, indices(3 * triangle - 2) + 1)
                self%uv(:, 2, self%count) = uvs(1:2, indices(3 * triangle - 1) + 1)
                self%uv(:, 3, self%count) = uvs(1:2, indices(3 * triangle) + 1)
            else
                self%uv(:, :, self%count) = 0.0_c_float
            end if
        end do
    end subroutine add

    ! Hält Platz für insgesamt count Dreiecke bereit: Wer weiß, wie viele kommen, spart sich das Umkopieren beim Wachsen.
    subroutine reserve(self, count)
        class(traced_scene), intent(inout) :: self
        integer, intent(in) :: count

        real(c_float), allocatable :: corner(:, :, :), normal(:, :), uv(:, :, :)
        integer, allocatable :: tags(:)
        integer :: room

        room = 0
        if (allocated(self%tag)) room = size(self%tag)
        if (count <= room) return
        allocate (corner(3, 3, count), normal(3, count), tags(count), uv(2, 3, count))
        if (self%count > 0) then
            uv(:, :, :self%count) = self%uv(:, :, :self%count)
            corner(:, :, :self%count) = self%corner(:, :, :self%count)
            normal(:, :self%count) = self%normal(:, :self%count)
            tags(:self%count) = self%tag(:self%count)
        end if
        call move_alloc(corner, self%corner)
        call move_alloc(normal, self%normal)
        call move_alloc(tags, self%tag)
        call move_alloc(uv, self%uv)
    end subroutine reserve

    ! Baut den Baum über allem, was eingetragen ist, und ordnet die Dreiecke nach seinen Blättern (am Stück).
    subroutine build(self)
        class(traced_scene), intent(inout) :: self

        call self%build_start()
        do while (.not. self%build_step(huge(1)))
        end do
    end subroutine build

    ! Beginnt den Bau in Teilen: build_step rechnet je Aufruf ein Stück, bis der Baum steht. Das Ergebnis ist
    ! Byte für Byte das von build am Stück (dieselben Fächer, dieselbe Teilung, dieselben Nummern der Knoten), wie man
    ! die Stücke auch schneidet; bis dahin hat der Baum keine Knoten (nodes = 0), Strahlen treffen nichts.
    subroutine build_start(self)
        class(traced_scene), intent(inout) :: self

        if (allocated(self%bounds)) deallocate (self%bounds, self%first, self%total)
        allocate (self%bounds(6, 2 * self%count + 1), self%first(2 * self%count + 1), self%total(2 * self%count + 1))
        self%nodes = 0
        self%built = .false.
        self%work%used = 0
        self%work%phase = 0
        self%work%top = 0
        self%work%cursor = 1
        if (allocated(self%work%centroid)) deallocate (self%work%centroid, self%work%low_of, self%work%high_of, &
                                                       self%work%order)
        if (allocated(self%work%corner)) deallocate (self%work%corner, self%work%normal, self%work%tag, self%work%uv)
        if (self%count == 0) then
            self%built = .true.
            return
        end if
        allocate (self%work%centroid(3, self%count), self%work%low_of(3, self%count), &
                  self%work%high_of(3, self%count), self%work%order(self%count))
        self%work%phase = PHASE_PREPARE
    end subroutine build_start

    ! Ein Stück des Baus: höchstens budget Schritte; bei kleinerem Budget darf der erste Arbeitsschritt eines
    ! Dreiecks mehr kosten. Wahr, wenn der Baum danach steht; used nennt die verbrauchten Schritte.
    logical function build_step(self, budget, used) result(done)
        class(traced_scene), intent(inout) :: self
        integer, intent(in) :: budget
        integer, intent(out), optional :: used

        integer :: spent, i, axis, bin, node, first, last, depth, child, middle, held, stop_at, t
        real(c_float) :: extent, cost, side_low(3), side_high(3), right_area(BINS)
        integer :: right_count(BINS), left_count

        done = self%built
        if (present(used)) used = 0
        if (done) return
        spent = 0
        associate (w => self%work)
            do while (spent < budget)
                if (w%phase == PHASE_PREPARE) then
                    ! Schwerpunkt und Quader je Dreieck.
                    stop_at = w%cursor + min(self%count - w%cursor, max(budget - spent, 1) - 1)
                    ! Ausgeschrieben statt sum/minval/maxval mit dim: die Felder dafür legte jede Runde neu an.
                    do t = w%cursor, stop_at
                        w%order(t) = t
                        do axis = 1, 3
                            w%centroid(axis, t) = (self%corner(axis, 1, t) + self%corner(axis, 2, t) &
                                                   + self%corner(axis, 3, t)) / 3.0_c_float
                            w%low_of(axis, t) = min(self%corner(axis, 1, t), self%corner(axis, 2, t), self%corner(axis, 3, t))
                            w%high_of(axis, t) = max(self%corner(axis, 1, t), self%corner(axis, 2, t), self%corner(axis, 3, t))
                        end do
                    end do
                    spent = spent + stop_at - w%cursor + 1
                    w%cursor = stop_at + 1
                    if (w%cursor <= self%count) cycle
                    w%used = 1
                    ! Die Wurzel: Knoten 1 über alle Dreiecke.
                    w%top = 1
                    w%item(:, 1) = [1, 1, self%count, 1]
                    w%cursor = 1
                    w%phase = PHASE_BOUNDS
                    cycle
                end if
                if (w%phase == PHASE_REORDER) then
                    ! Was ein Blatt hält, liegt danach hintereinander im Speicher. Verstreutes Lesen aus vier Feldern
                    ! zählt REORDER_COST Schritte je Dreieck.
                    if (spent > 0 .and. budget - spent < REORDER_COST) exit
                    if (.not. allocated(w%corner)) allocate (w%corner(3, 3, self%count), w%normal(3, self%count), &
                                                             w%tag(self%count), w%uv(2, 3, self%count))
                    stop_at = w%cursor + min(self%count - w%cursor, max((budget - spent) / REORDER_COST, 1) - 1)
                    do t = w%cursor, stop_at
                        w%corner(:, :, t) = self%corner(:, :, w%order(t))
                        w%uv(:, :, t) = self%uv(:, :, w%order(t))
                        w%normal(:, t) = self%normal(:, w%order(t))
                        w%tag(t) = self%tag(w%order(t))
                    end do
                    spent = spent + REORDER_COST * (stop_at - w%cursor + 1)
                    w%cursor = stop_at + 1
                    if (w%cursor <= self%count) cycle
                    call move_alloc(w%corner, self%corner)
                    call move_alloc(w%normal, self%normal)
                    call move_alloc(w%tag, self%tag)
                    call move_alloc(w%uv, self%uv)
                    deallocate (w%centroid, w%low_of, w%high_of, w%order)
                    self%nodes = w%used
                    self%built = .true.
                    w%phase = 0
                    done = .true.
                    if (present(used)) used = spent
                    return
                end if
                node = w%item(1, w%top)
                first = w%item(2, w%top)
                last = w%item(3, w%top)
                depth = w%item(4, w%top)
                select case (w%phase)
                case (PHASE_BOUNDS)
                    if (w%cursor == first) then
                        w%low = huge(1.0_c_float)
                        w%high = -huge(1.0_c_float)
                        w%center_low = huge(1.0_c_float)
                        w%center_high = -huge(1.0_c_float)
                    end if
                    stop_at = w%cursor + min(last - w%cursor, max(budget - spent, 1) - 1)
                    do i = w%cursor, stop_at
                        w%low = min(w%low, w%low_of(:, w%order(i)))
                        w%high = max(w%high, w%high_of(:, w%order(i)))
                        w%center_low = min(w%center_low, w%centroid(:, w%order(i)))
                        w%center_high = max(w%center_high, w%centroid(:, w%order(i)))
                    end do
                    spent = spent + stop_at - w%cursor + 1
                    w%cursor = stop_at + 1
                    if (w%cursor <= last) cycle
                    self%bounds(1:3, node) = w%low
                    self%bounds(4:6, node) = w%high
                    self%first(node) = first
                    self%total(node) = last - first + 1
                    if (last - first + 1 <= LEAF_SIZE .or. depth >= MAX_DEPTH) then
                        call next_item()
                        cycle
                    end if
                    w%bin_count = 0
                    w%bin_low = huge(1.0_c_float)
                    w%bin_high = -huge(1.0_c_float)
                    w%cursor = first
                    w%phase = PHASE_BINS
                case (PHASE_BINS)
                    ! Alle drei Achsen in einem Durchlauf; Zahlen, Minima und Maxima hängen nicht von der Reihenfolge ab.
                    if (spent > 0 .and. budget - spent < 3) exit
                    stop_at = w%cursor + min(last - w%cursor, max((budget - spent) / 3, 1) - 1)
                    do axis = 1, 3
                        extent = w%center_high(axis) - w%center_low(axis)
                        if (extent <= 0.0_c_float) cycle
                        do i = w%cursor, stop_at
                            bin = bin_of(w%centroid(axis, w%order(i)), w%center_low(axis), extent)
                            w%bin_count(bin, axis) = w%bin_count(bin, axis) + 1
                            w%bin_low(:, bin, axis) = min(w%bin_low(:, bin, axis), w%low_of(:, w%order(i)))
                            w%bin_high(:, bin, axis) = max(w%bin_high(:, bin, axis), w%high_of(:, w%order(i)))
                        end do
                    end do
                    spent = spent + 3 * (stop_at - w%cursor + 1)
                    w%cursor = stop_at + 1
                    if (w%cursor <= last) cycle
                    ! Die Grenze mit der kleinsten Summe aus Oberfläche mal Zahl der Dreiecke beider Seiten.
                    w%best_cost = huge(1.0_c_float)
                    w%best_axis = 0
                    w%best_bin = 0
                    do axis = 1, 3
                        extent = w%center_high(axis) - w%center_low(axis)
                        if (extent <= 0.0_c_float) cycle
                        ! Von rechts: Oberfläche und Zahl der Fächer bin bis BINS.
                        side_low = huge(1.0_c_float)
                        side_high = -huge(1.0_c_float)
                        left_count = 0
                        do bin = BINS, 2, -1
                            side_low = min(side_low, w%bin_low(:, bin, axis))
                            side_high = max(side_high, w%bin_high(:, bin, axis))
                            left_count = left_count + w%bin_count(bin, axis)
                            right_count(bin) = left_count
                            right_area(bin) = half_area(side_low, side_high)
                        end do
                        side_low = huge(1.0_c_float)
                        side_high = -huge(1.0_c_float)
                        left_count = 0
                        do bin = 1, BINS - 1
                            side_low = min(side_low, w%bin_low(:, bin, axis))
                            side_high = max(side_high, w%bin_high(:, bin, axis))
                            left_count = left_count + w%bin_count(bin, axis)
                            if (left_count == 0) cycle
                            if (right_count(bin + 1) == 0) cycle
                            cost = real(left_count, c_float) * half_area(side_low, side_high) &
                                   + real(right_count(bin + 1), c_float) * right_area(bin + 1)
                            if (cost < w%best_cost) then
                                w%best_cost = cost
                                w%best_axis = axis
                                w%best_bin = bin
                            end if
                        end do
                    end do
                    w%a = first
                    w%b = last
                    w%phase = PHASE_SPLIT
                case (PHASE_SPLIT)
                    if (w%best_axis > 0) then
                        extent = w%center_high(w%best_axis) - w%center_low(w%best_axis)
                        do while (w%a <= w%b .and. spent < budget)
                            if (bin_of(w%centroid(w%best_axis, w%order(w%a)), w%center_low(w%best_axis), extent) &
                                <= w%best_bin) then
                                w%a = w%a + 1
                            else
                                held = w%order(w%a)
                                w%order(w%a) = w%order(w%b)
                                w%order(w%b) = held
                                w%b = w%b - 1
                            end if
                            spent = spent + 1
                        end do
                        if (w%a <= w%b) cycle
                    end if
                    ! Liegen alle Schwerpunkte aufeinander, teilt die Mitte der Liste.
                    middle = (first + last) / 2
                    if (w%best_axis > 0) then
                        if (w%a - 1 >= first .and. w%a - 1 < last) middle = w%a - 1
                    end if
                    child = w%used + 1
                    w%used = w%used + 2
                    self%first(node) = child
                    self%total(node) = 0
                    ! Erst das linke Kind ganz, dann das rechte: dieselben Nummern wie beim Bau in einem Zug.
                    w%item(:, w%top) = [child + 1, middle + 1, last, depth + 1]
                    w%top = w%top + 1
                    w%item(:, w%top) = [child, first, middle, depth + 1]
                    w%cursor = first
                    w%phase = PHASE_BOUNDS
                end select
            end do
        end associate
        if (present(used)) used = spent

    contains

        ! Der nächste offene Knoten vom Stapel, oder das Umordnen, wenn keiner mehr offen ist.
        subroutine next_item()
            self%work%top = self%work%top - 1
            if (self%work%top == 0) then
                self%work%phase = PHASE_REORDER
                self%work%cursor = 1
                return
            end if
            self%work%cursor = self%work%item(2, self%work%top)
            self%work%phase = PHASE_BOUNDS
        end subroutine next_item

    end function build_step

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

    ! Der Quader um alle Dreiecke; ohne Dreiecke liegt low über high.
    pure subroutine frame(self, low, high)
        class(traced_scene), intent(in) :: self
        real(c_float), intent(out) :: low(3), high(3)

        low = huge(1.0_c_float)
        high = -huge(1.0_c_float)
        if (self%nodes == 0) return
        low = self%bounds(1:3, 1)
        high = self%bounds(4:6, 1)
    end subroutine frame

    ! Schickt einen Strahl von origin in Richtung direction (Länge 1), höchstens max_distance weit. hit: Er trifft
    ! ein Dreieck; distance ist der Weg dorthin, normal dessen Normale, dem Strahl zugewandt, triangle seine Nummer
    ! (für tag). back: Er hat es von hinten getroffen; auch Rückseiten halten Strahlen auf.
    pure subroutine closest(self, origin, direction, max_distance, hit, distance, normal, triangle, back)
        class(traced_scene), intent(in) :: self
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        logical, intent(out) :: hit, back
        real(c_float), intent(out) :: distance, normal(3)
        integer, intent(out) :: triangle

        real(c_float) :: inverse(3), reach(STACK_DEPTH), enter, enter_left, enter_right, t
        integer :: stack(STACK_DEPTH), top, node, i, left

        hit = .false.
        back = .false.
        distance = max_distance
        normal = 0.0_c_float
        triangle = 0
        if (self%nodes == 0) return
        inverse = inverse_of(direction)
        top = 1
        stack(1) = 1
        reach(1) = entry(origin, inverse, distance, self%bounds(:, 1))
        do while (top > 0)
            node = stack(top)
            enter = reach(top)
            top = top - 1
            ! Ein Ast, der erst hinter dem bisher nächsten Treffer beginnt, entfällt.
            if (enter > distance) cycle
            if (self%total(node) == 0) then
                left = self%first(node)
                enter_left = entry(origin, inverse, distance, self%bounds(:, left))
                enter_right = entry(origin, inverse, distance, self%bounds(:, left + 1))
                ! Das fernere Kind zuerst auf den Stapel: Das nähere kommt dann als Nächstes dran.
                if (enter_left <= enter_right) then
                    if (enter_right < MISSED) then
                        top = top + 1
                        stack(top) = left + 1
                        reach(top) = enter_right
                    end if
                    if (enter_left < MISSED) then
                        top = top + 1
                        stack(top) = left
                        reach(top) = enter_left
                    end if
                else
                    if (enter_left < MISSED) then
                        top = top + 1
                        stack(top) = left
                        reach(top) = enter_left
                    end if
                    if (enter_right < MISSED) then
                        top = top + 1
                        stack(top) = left + 1
                        reach(top) = enter_right
                    end if
                end if
                cycle
            end if
            do i = self%first(node), self%first(node) + self%total(node) - 1
                t = meet(self%corner(:, :, i), origin, direction, distance)
                if (t < 0.0_c_float) cycle
                hit = .true.
                distance = t
                triangle = i
            end do
        end do
        if (.not. hit) return
        normal = self%normal(:, triangle)
        back = dot_product(normal, direction) > 0.0_c_float
        if (back) normal = -normal
    end subroutine closest

    ! Die Texturkoordinate an der Stelle, an der der Strahl von origin in Richtung direction die Ebene des Dreiecks
    ! triangle trifft (nach closest: an seinem Treffer).
    pure function uv_at(self, triangle, origin, direction) result(uv)
        class(traced_scene), intent(in) :: self
        integer, intent(in) :: triangle
        real(c_float), intent(in) :: origin(3), direction(3)
        real(c_float) :: uv(2)

        real(c_float) :: edge_1(3), edge_2(3), p(3), s(3), det, u, v

        uv = self%uv(:, 1, triangle)
        edge_1 = self%corner(:, 2, triangle) - self%corner(:, 1, triangle)
        edge_2 = self%corner(:, 3, triangle) - self%corner(:, 1, triangle)
        p = cross(direction, edge_2)
        det = dot_product(edge_1, p)
        if (abs(det) < 1.0e-12_c_float) return
        s = origin - self%corner(:, 1, triangle)
        u = dot_product(s, p) / det
        v = dot_product(direction, cross(s, edge_1)) / det
        uv = uv + u * (self%uv(:, 2, triangle) - uv) + v * (self%uv(:, 3, triangle) - uv)
    end function uv_at

    ! Ob zwischen origin und max_distance in Richtung direction (Länge 1) irgendetwas steht: für Schattenstrahlen,
    ! steigt beim ersten Treffer aus.
    pure function occluded(self, origin, direction, max_distance) result(blocked)
        class(traced_scene), intent(in) :: self
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        logical :: blocked

        real(c_float) :: inverse(3)
        integer :: stack(STACK_DEPTH), top, node, i

        blocked = .false.
        if (self%nodes == 0) return
        inverse = inverse_of(direction)
        top = 1
        stack(1) = 1
        do while (top > 0)
            node = stack(top)
            top = top - 1
            if (entry(origin, inverse, max_distance, self%bounds(:, node)) >= MISSED) cycle
            if (self%total(node) == 0) then
                stack(top + 1) = self%first(node)
                stack(top + 2) = self%first(node) + 1
                top = top + 2
                cycle
            end if
            do i = self%first(node), self%first(node) + self%total(node) - 1
                if (meet(self%corner(:, :, i), origin, direction, max_distance) >= 0.0_c_float) then
                    blocked = .true.
                    return
                end if
            end do
        end do
    end function occluded

    ! 1 durch die Richtung; eine Null wird zu einer winzigen Zahl, damit der Quadertest ohne Sonderfall auskommt.
    pure function inverse_of(direction) result(inverse)
        real(c_float), intent(in) :: direction(3)
        real(c_float) :: inverse(3)

        inverse = 1.0_c_float / merge(direction, sign(1.0e-20_c_float, direction), abs(direction) > 1.0e-20_c_float)
    end function inverse_of

    ! Wo der Strahl in den Quader eintritt; MISSED, wenn er ihn bis limit nicht trifft.
    pure function entry(origin, inverse, limit, bounds) result(enter)
        real(c_float), intent(in) :: origin(3), inverse(3), limit, bounds(6)
        real(c_float) :: enter

        real(c_float) :: near(3), far(3), leave

        near = (bounds(1:3) - origin) * inverse
        far = (bounds(4:6) - origin) * inverse
        enter = max(0.0_c_float, maxval(min(near, far)))
        leave = min(limit, minval(max(near, far)))
        if (enter > leave) enter = MISSED
    end function entry

    ! Abstand, in dem der Strahl das Dreieck trifft (Möller und Trumbore), oder -1.
    pure function meet(corner, origin, direction, limit) result(t)
        real(c_float), intent(in) :: corner(3, 3), origin(3), direction(3), limit
        real(c_float) :: t

        real(c_float) :: edge_1(3), edge_2(3), p(3), q(3), s(3), det, u, v

        t = -1.0_c_float
        edge_1 = corner(:, 2) - corner(:, 1)
        edge_2 = corner(:, 3) - corner(:, 1)
        p = cross(direction, edge_2)
        det = dot_product(edge_1, p)
        if (abs(det) < 1.0e-12_c_float) return
        s = origin - corner(:, 1)
        u = dot_product(s, p) / det
        if (u < -EDGE_SLACK .or. u > 1.0_c_float + EDGE_SLACK) return
        q = cross(s, edge_1)
        v = dot_product(direction, q) / det
        if (v < -EDGE_SLACK .or. u + v > 1.0_c_float + EDGE_SLACK) return
        t = dot_product(edge_2, q) / det
        if (t < 0.0_c_float .or. t > limit) t = -1.0_c_float
    end function meet

    pure function cross(a, b) result(c)
        real(c_float), intent(in) :: a(3), b(3)
        real(c_float) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

end module ray_scene
