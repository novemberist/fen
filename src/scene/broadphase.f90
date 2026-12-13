! Sucht unter vielen Kugeln alle Paare, die sich überlappen.
! Bei wenigen Kugeln wird jede gegen jede geprüft. Bei vielen ordnet ein Gitter die Kugeln in Zellen von der Größe
! des größten Durchmessers ein; überlappen können dann nur Kugeln in derselben oder einer benachbarten Zelle, und
! die Arbeit wächst mit der Zahl der Kugeln statt mit ihrem Quadrat.
module broadphase
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: parallel, only: chunk_count, chunk_range
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: sphere_contacts, all_pairs_contacts, grid_contacts, ray_grid

    ! Dasselbe Streugitter wie bei der Paarsuche, dauerhaft für Strahlen. Nummern sind Ränge in der linearen
    ! Prüfreihenfolge, keine Plätze: Auch doppelte Einträge (schlafende bewegliche Körper) bleiben erhalten.
    type :: ray_grid
        integer, allocatable :: cell(:, :), first(:), order(:), large(:), seen(:)
        integer :: table_size = 0, large_count = 0, stamp = 0
        real(real64) :: width = 1.0_real64, span = 0.0_real64
        logical :: valid = .false.
    contains
        procedure :: build => build_ray_grid
        procedure :: query => query_ray_grid
    end type ray_grid

    ! Ab dieser Zahl von Kugeln lohnt das Gitter.
    integer, parameter :: GRID_THRESHOLD = 512
    ! Unter so vielen Kugeln lohnt ein weiterer Thread für die Suche nicht.
    integer, parameter :: SPHERES_PER_THREAD = 1024

    ! Paare, die ein Stück der Suche gefunden hat.
    type :: pair_list
        integer, allocatable :: first(:), second(:)
        integer(int64) :: total = 0_int64
    end type pair_list

contains

    ! Jeder Mittelpunkt belegt eine Zelle. Formen mit Radius über width/4 bleiben in large und zählen bei jedem
    ! Strahl; so macht ein ganzes Level-Netz die Zellen der kleinen Körper nicht riesig. centers und radii müssen
    ! die Formen unabhängig von ihrer Drehung umschließen. Die Paarsuche hat ihr eigenes Gitter.
    subroutine build_ray_grid(self, centers, radii)
        class(ray_grid), intent(out) :: self
        real(c_float), contiguous, intent(in) :: centers(:, :), radii(:)

        integer, allocatable :: next(:)
        integer :: n, i, b

        n = size(radii)
        if (n == 0) return
        if (size(centers, 1) /= 3 .or. size(centers, 2) /= n) return
        if (n > huge(n) / 4) return
        if (.not. all(ieee_is_finite(centers)) .or. .not. all(ieee_is_finite(radii))) return
        if (any(radii < 0.0_c_float)) return
        ! Viermal der mittlere Durchmesser, mit begrenztem Einfluss einzelner großer Netze.
        self%width = max(1.0_real64, 8.0_real64 * sum(real(min(radii, 16.0_c_float), real64)) / n)
        ! Große Formen sind bei jedem Strahl Kandidat (large); ihr Mittelpunkt bestimmt weder eine Zelle noch die
        ! Rundungsschranke. So schaltet ein Fangboden weit unter der Welt die Grobphase nicht ab.
        self%span = 0.0_real64
        do i = 1, n
            if (radii(i) > 0.25_real64 * self%width) cycle
            self%span = max(self%span, maxval(abs(real(centers(:, i), real64))))
        end do
        if (self%span / self%width > real(huge(n) - 4, real64)) return
        self%table_size = 2**(bit_size(n) - leadz(2 * n - 1))
        allocate (self%cell(3, n), self%order(n), self%large(n), self%seen(n))
        allocate (self%first(0:self%table_size), next(0:self%table_size - 1))
        self%seen = 0
        self%first = 0
        do i = 1, n
            ! Große Formen liegen in keiner Zelle; ihre Zellnummer wird nie gelesen und dürfte nicht passen.
            if (radii(i) > 0.25_real64 * self%width) then
                self%cell(:, i) = 0
                self%large_count = self%large_count + 1
                self%large(self%large_count) = i
                cycle
            end if
            self%cell(:, i) = floor(real(centers(:, i), real64) / self%width)
            b = bucket_of(self%cell(1, i), self%cell(2, i), self%cell(3, i), self%table_size)
            self%first(b + 1) = self%first(b + 1) + 1
        end do
        do b = 1, self%table_size
            self%first(b) = self%first(b) + self%first(b - 1)
        end do
        next = self%first(:self%table_size - 1)
        do i = 1, n
            if (radii(i) > 0.25_real64 * self%width) cycle
            b = bucket_of(self%cell(1, i), self%cell(2, i), self%cell(3, i), self%table_size)
            next(b) = next(b) + 1
            self%order(next(b)) = i
        end do
        self%valid = .true.
    end subroutine build_ray_grid

    ! Kandidaten entlang des Strahls, danach in der linearen Prüfreihenfolge. Abtasten mit Abstand höchstens width/2
    ! samt Nachbarn deckt den ganzen Strahl ab: Zum nächsten Abtastpunkt sind es höchstens width/4, die Form reicht
    ! höchstens width/4; die Rundungsunsicherheit bestimmt zusätzliche Nachbarzellen (halo). In doppelter Genauigkeit;
    ! die eigentlichen Treffer rechnen unverändert in c_float. Bei zu langer Suche oder großer Rundungsunsicherheit
    ! bedeutet usable=.false. ausdrücklich: linearer Weg, niemals eine abgeschnittene Kandidatenliste.
    subroutine query_ray_grid(self, origin, unit, distance, ranks, count, usable)
        class(ray_grid), intent(inout) :: self
        real(c_float), intent(in) :: origin(3), unit(3), distance
        integer, contiguous, intent(out) :: ranks(:)
        integer, intent(out) :: count
        logical, intent(out) :: usable

        real(real64) :: length, uncertainty, point(3)
        integer :: samples, sample, around(3), previous(3), halo, dx, dy, dz, b, k, rank, i

        count = 0
        usable = .false.
        if (.not. self%valid) return
        if (size(ranks) < size(self%seen)) return
        if (.not. all(ieee_is_finite(origin)) .or. .not. all(ieee_is_finite(unit))) return
        if (.not. ieee_is_finite(distance) .or. distance < 0.0_c_float) return
        length = real(distance, real64) * norm2(real(unit, real64))
        ! Die Subtraktion von Quadraten in ray_sphere/ray_capsule kann scheinbare Treffer neben der Form liefern.
        ! Großzügige Schranke dafür; wenn sie nicht in die Nachbarzellen passt, wird nicht ausgesiebt.
        uncertainty = 16.0_real64 * sqrt(real(epsilon(1.0_c_float), real64)) * &
                      (maxval(abs(real(origin, real64))) + self%span + length + 1.0_real64)
        if (uncertainty / self%width > 3.0_real64) return
        halo = max(1, ceiling(0.5_real64 + uncertainty / self%width))
        if (length / self%width > min(4096.0_real64, real(size(self%seen), real64) / 4.0_real64)) return
        samples = max(1, ceiling(2.0_real64 * length / self%width))
        if (self%stamp == huge(self%stamp)) then
            self%seen = 0
            self%stamp = 0
        end if
        self%stamp = self%stamp + 1
        do i = 1, self%large_count
            call note(self%large(i))
        end do
        previous = huge(1)
        do sample = 0, samples
            point = real(origin, real64) + real(unit, real64) * (real(distance, real64) * sample / samples)
            if (maxval(abs(point)) / self%width > real(huge(sample) - 8, real64)) return
            around = floor(point / self%width)
            if (all(around == previous)) cycle
            previous = around
            do dz = -halo, halo
                do dy = -halo, halo
                    do dx = -halo, halo
                        b = bucket_of(around(1) + dx, around(2) + dy, around(3) + dz, self%table_size)
                        do k = self%first(b) + 1, self%first(b + 1)
                            rank = self%order(k)
                            if (self%cell(1, rank) /= around(1) + dx .or. self%cell(2, rank) /= around(2) + dy &
                                .or. self%cell(3, rank) /= around(3) + dz) cycle
                            call note(rank)
                        end do
                    end do
                end do
            end do
        end do
        call sort_ranks(ranks(:count))
        usable = .true.

    contains

        subroutine note(which)
            integer, intent(in) :: which

            if (self%seen(which) == self%stamp) return
            self%seen(which) = self%stamp
            count = count + 1
            ranks(count) = which
        end subroutine note
    end subroutine query_ray_grid

    ! Nur Kandidaten sortieren, kein Durchgang über alle Körper nach der Suche.
    pure recursive subroutine sort_ranks(ranks)
        integer, intent(inout) :: ranks(:)

        integer :: low, high, pivot, swap

        if (size(ranks) < 2) return
        pivot = ranks((size(ranks) + 1) / 2)
        low = 1
        high = size(ranks)
        do while (low <= high)
            do while (ranks(low) < pivot)
                low = low + 1
            end do
            do while (ranks(high) > pivot)
                high = high - 1
            end do
            if (low <= high) then
                swap = ranks(low)
                ranks(low) = ranks(high)
                ranks(high) = swap
                low = low + 1
                high = high - 1
            end if
        end do
        call sort_ranks(ranks(:high))
        call sort_ranks(ranks(low:))
    end subroutine sort_ranks

    ! Kugeln mit Mittelpunkt (x, y, z) und Radius r; id nennt zu jeder Kugel eine Nummer, aufsteigend geordnet.
    ! first und second bekommen die Nummern der überlappenden Paare, die kleinere zuerst; count ihre Zahl.
    ! Passen nicht alle Paare in die Arrays, fehlen welche.
    subroutine sphere_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
        real(c_float), contiguous, intent(in) :: x(:), y(:), z(:), r(:)
        integer, contiguous, intent(in) :: id(:)
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow
        character(len=*), intent(in), optional :: limit_name

        if (present(overflow)) overflow = .false.
        if (size(x) < GRID_THRESHOLD) then
            call all_pairs_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
        else
            call grid_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
        end if
    end subroutine sphere_contacts

    ! Paare, die von den Kugeln low..high aus gefunden werden (Stellen in den Arrays, die kleinere zuerst).
    pure subroutine search_range(low, high, x, y, z, r, cell_x, cell_y, cell_z, start, sorted, table_size, room, found)
        integer, intent(in) :: low, high, table_size, room
        real(c_float), contiguous, intent(in) :: x(:), y(:), z(:), r(:)
        integer, intent(in) :: cell_x(:), cell_y(:), cell_z(:), start(0:), sorted(:)
        type(pair_list), intent(out) :: found

        integer, allocatable :: larger(:)
        integer :: i, j, k, b, dx, dy, dz, kept, capacity

        capacity = min(room, 4 * (high - low + 1) + 16)
        allocate (found%first(capacity), found%second(capacity))
        kept = 0
        found%total = 0_int64
        do i = low, high
            do dz = -1, 1
                do dy = -1, 1
                    do dx = -1, 1
                        b = bucket_of(cell_x(i) + dx, cell_y(i) + dy, cell_z(i) + dz, table_size)
                        do k = start(b) + 1, start(b + 1)
                            j = sorted(k)
                            ! Jedes Paar nur einmal, von der Kugel mit der kleineren Stelle aus.
                            if (j <= i) cycle
                            ! Auf einem Tabellenplatz können mehrere Zellen liegen; nur die gemeinte zählt, sonst
                            ! käme ein Paar über zwei Nachbarzellen doppelt.
                            if (cell_x(j) /= cell_x(i) + dx .or. cell_y(j) /= cell_y(i) + dy &
                                .or. cell_z(j) /= cell_z(i) + dz) cycle
                            if ((x(j) - x(i))**2 + (y(j) - y(i))**2 + (z(j) - z(i))**2 >= (r(j) + r(i))**2) cycle
                            found%total = found%total + 1_int64
                            ! Aus keinem Abschnitt kann später mehr als die ganze Ausgabe übernommen werden.
                            if (kept == room) cycle
                            if (kept == capacity) then
                                capacity = kept + min(kept, room - kept)
                                allocate (larger(capacity))
                                larger(:kept) = found%first
                                call move_alloc(larger, found%first)
                                allocate (larger(capacity))
                                larger(:kept) = found%second
                                call move_alloc(larger, found%second)
                            end if
                            kept = kept + 1
                            found%first(kept) = i
                            found%second(kept) = j
                        end do
                    end do
                end do
            end do
        end do
    end subroutine search_range

    ! Jede Kugel gegen alle folgenden. Die Paare kommen nach der ersten, dann nach der zweiten Nummer geordnet.
    ! Nicht pure: meldet eine Kürzung über limit_miss (cut_pairs); nur seriell rufen.
    subroutine all_pairs_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
        real(c_float), contiguous, intent(in) :: x(:), y(:), z(:), r(:)
        integer, contiguous, intent(in) :: id(:)
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow
        character(len=*), intent(in), optional :: limit_name

        logical :: hit(size(x))
        integer :: i, j, m, room
        integer(int64) :: missed

        if (present(overflow)) overflow = .false.
        m = size(x)
        room = min(size(first), size(second))
        missed = 0_int64
        count = 0
        do i = 1, m - 1
            ! Als ganze Array-Anweisung, damit der Compiler vektorisiert.
            hit(i + 1:m) = (x(i + 1:m) - x(i))**2 + (y(i + 1:m) - y(i))**2 + (z(i + 1:m) - z(i))**2 &
                           < (r(i + 1:m) + r(i))**2
            if (.not. any(hit(i + 1:m))) cycle
            do j = i + 1, m
                if (.not. hit(j)) cycle
                if (count == room) then
                    missed = missed + 1_int64
                    cycle
                end if
                count = count + 1
                first(count) = int(id(i), c_int32_t)
                second(count) = int(id(j), c_int32_t)
            end do
        end do
        if (present(overflow)) overflow = missed > 0_int64
        call cut_pairs(missed, room, limit_name)
    end subroutine all_pairs_contacts

    ! Über ein Gitter mit Streutabelle. Die Reihenfolge der Paare ist nicht festgelegt.
    subroutine grid_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
        real(c_float), contiguous, intent(in) :: x(:), y(:), z(:), r(:)
        integer, contiguous, intent(in) :: id(:)
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow
        character(len=*), intent(in), optional :: limit_name

        integer :: cell_x(size(x)), cell_y(size(x)), cell_z(size(x)), bucket(size(x)), sorted(size(x))
        integer, allocatable :: start(:), next(:)
        real(c_float) :: inverse_cell, cell_point(3)
        type(pair_list), allocatable :: found(:)
        integer :: m, table_size, i, k, b, chunks, chunk, low, high, room
        integer(int64) :: missed

        if (present(overflow)) overflow = .false.
        m = size(x)
        room = min(size(first), size(second))
        count = 0
        if (m < 2) return

        ! Zellen so groß wie der größte Durchmesser: Überlappen können nur Nachbarn.
        inverse_cell = 1.0_c_float / max(2.0_c_float * maxval(r), tiny(1.0_c_float))
        ! floor und die Nachbaraddition müssen in den Zelltyp passen, auch bei beliebig großen Orten.
        ! Die c_float-Produkte bleiben; nur sonst undefinierte Ganzzahlumwandlungen fallen zurück.
        do i = 1, m
            cell_point = [x(i), y(i), z(i)] * inverse_cell
            if (.not. all(ieee_is_finite(cell_point))) then
                call all_pairs_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
                return
            end if
            if (maxval(abs(real(cell_point, real64))) > real(huge(i) - 2, real64)) then
                call all_pairs_contacts(x, y, z, r, id, first, second, count, overflow, limit_name)
                return
            end if
        end do
        ! Tabelle mit mindestens doppelt so vielen Plätzen wie Kugeln, eine Zweierpotenz für die Maske.
        table_size = 2**(bit_size(m) - leadz(2 * m - 1))
        allocate (start(0:table_size), next(0:table_size - 1))

        do concurrent (i = 1:m)
            cell_x(i) = floor(x(i) * inverse_cell)
            cell_y(i) = floor(y(i) * inverse_cell)
            cell_z(i) = floor(z(i) * inverse_cell)
            bucket(i) = bucket_of(cell_x(i), cell_y(i), cell_z(i), table_size)
        end do

        ! Kugeln nach Tabellenplatz ordnen (Zählen, Anfänge bilden, einsortieren).
        start = 0
        do i = 1, m
            start(bucket(i) + 1) = start(bucket(i) + 1) + 1
        end do
        do b = 1, table_size
            start(b) = start(b) + start(b - 1)
        end do
        next = start(0:table_size - 1)
        do i = 1, m
            next(bucket(i)) = next(bucket(i)) + 1
            sorted(next(bucket(i))) = i
        end do

        ! Die Suche von jeder Kugel aus ist unabhängig von den anderen und läuft in Stücken auf mehreren Kernen. Jedes
        ! Stück sammelt seine Paare für sich; hintereinandergehängt ergeben sie dieselbe Liste wie ein einzelner
        ! Durchgang, gleich wie viele Stücke es sind.
        chunks = chunk_count(m, SPHERES_PER_THREAD)
        allocate (found(chunks))
        !$omp parallel do schedule(static) private(low, high) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(m, chunks, chunk, low, high)
            call search_range(low, high, x, y, z, r, cell_x, cell_y, cell_z, start, sorted, table_size, room, found(chunk))
        end do
        missed = 0_int64
        do chunk = 1, chunks
            k = int(min(found(chunk)%total, int(room - count, int64)))
            missed = missed + found(chunk)%total - k
            do i = 1, k
                first(count + i) = int(id(found(chunk)%first(i)), c_int32_t)
                second(count + i) = int(id(found(chunk)%second(i)), c_int32_t)
            end do
            count = count + k
        end do
        if (present(overflow)) overflow = missed > 0_int64
        call cut_pairs(missed, room, limit_name)
    end subroutine grid_contacts

    ! Aufrufer nennen ihren Vorrat, damit Entity-Berührungen und Körperpaare getrennte Grenzen bleiben.
    subroutine cut_pairs(count, room, name)
        integer(int64), intent(in) :: count
        integer, intent(in) :: room
        character(len=*), intent(in), optional :: name
        integer(int64) :: remaining
        integer :: portion

        remaining = count
        do while (remaining > 0_int64)
            portion = int(min(remaining, int(huge(portion), int64)))
            if (present(name)) then
                call limit_miss(name, portion, room)
            else
                call limit_miss("Kandidatenpaare", portion, room)
            end if
            remaining = remaining - portion
        end do
    end subroutine cut_pairs

    ! Platz einer Zelle in der Streutabelle (0 bis table_size - 1; table_size ist eine Zweierpotenz).
    pure elemental function bucket_of(cx, cy, cz, table_size) result(b)
        integer, intent(in) :: cx, cy, cz, table_size
        integer :: b

        integer(int64) :: mixed

        ! Zellnummern sind 32 Bit, Faktoren kleiner als 2**27: Jedes 64-Bit-Produkt hat Betrag < 2**58.
        ! ieor/shiftr/iand addieren keine Zahlen.
        mixed = ieor(ieor(int(cx, int64) * 73856093_int64, int(cy, int64) * 19349663_int64), &
                     int(cz, int64) * 83492791_int64)
        mixed = ieor(mixed, shiftr(mixed, 15))
        b = int(iand(mixed, int(table_size - 1, int64)))
    end function bucket_of

end module broadphase
