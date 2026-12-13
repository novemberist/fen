! Variable TrueType-Schriften: eine Instanz entlang der Achsen (etwa Gewicht `wght`) aus den Tabellen fvar (Achsen und
! benannte Instanzen), avar (Umbiegen der Achsen), gvar (Verschiebungen der Punkte je Zeichen) und HVAR (Verschiebung
! der Vorschübe). Reine Rechnung über den Bytes der Datei, die truetype.f90 hält; dieses Modul kennt keinen Umriss, es
! liefert nur Verschiebungen zu Punkten, die der Aufrufer nennt.
!
! Verfahren nach der OpenType-Spezifikation (Abschnitte „OpenType Font Variations Overview“, fvar, avar, gvar, HVAR,
! „Item Variation Store“): Nutzerwerte werden auf -1..1 gebracht, auf F2Dot14 gerundet, durch avar gebogen und wieder
! gerundet. Jede Tupelvariation trägt einen Gipfel (eigener oder gemeinsamer) und unter Umständen einen
! Zwischenbereich; ihr Gewicht ist das Produkt der Gewichte je Achse. Nennt eine Variation nicht alle Punkte, werden
! die fehlenden je Kontur aus den beiden nächsten genannten Nachbarn ergänzt (IUP, interpolate untouched points).
! Die vier Phantompunkte (links, rechts, oben, unten) folgen den Punkten des Umrisses; HVAR geht, wo vorhanden, für
! den Vorschub vor.
!
! Jede Zahl der Datei gilt als fremd: Gelesen wird nur innerhalb der Datei (außerhalb 0), jede Liste ist durch die
! Zahl der Punkte und das Ende ihrer Daten begrenzt, eine Variation, deren Daten nicht stimmen, bleibt ohne Wirkung.
! Ohne gesetzte Achsen (alle Koordinaten 0) ändert dieses Modul nichts; truetype.f90 fragt es dann gar nicht.
module truetype_variation
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    implicit none
    private

    public :: font_variation, variation_read, variation_set, glyph_deltas, advance_delta, axis_index

    ! So viele Achsen liest das Modul höchstens (Schriften haben selten mehr als fünf); darüber gilt die Schrift als
    ! nicht variabel. So viele Punkte darf eine Liste in gvar nennen (das Format kann 32.767).
    integer, parameter :: MAX_AXES = 64, MAX_LISTED = 32767

    type :: font_variation
        integer :: axis_count = 0
        character(len=4), allocatable :: tags(:)
        real(real64), allocatable :: axis_min(:), axis_default(:), axis_max(:)
        ! Benannte Instanzen (fvar): Nutzerwerte je Achse und Instanz, dazu die Nummer ihres Namens in der Tabelle name.
        integer :: instance_count = 0
        real(real64), allocatable :: instances(:, :)
        integer, allocatable :: instance_names(:)
        ! Gewählte Lage, normiert (-1..1, F2Dot14, nach avar). Aktiv, sobald eine Koordinate nicht 0 ist.
        real(real64), allocatable :: coords(:)
        logical :: active = .false.
        integer :: avar = -1, gvar = -1, hvar = -1
        ! gvar: gemeinsame Gipfel, Zahl der Zeichen, Lage der Daten, lange Verweise.
        integer :: shared_tuples = -1, shared_count = 0, gvar_glyphs = 0, gvar_data = -1
        logical :: gvar_long = .false.
        ! HVAR: Item Variation Store, Zuordnung der Vorschübe, Gewicht jeder Region für die gewählte Lage.
        integer :: store = -1, advance_map = -1, region_list = -1, region_count = 0
        real(real64), allocatable :: region_scalars(:)
    end type font_variation

contains

    ! Liest Achsen und Instanzen aus fvar und merkt sich die übrigen Tabellen (Lage in bytes, -1: fehlt). Ohne fvar
    ! oder mit unlesbarer fvar bleibt axis_count 0.
    subroutine variation_read(self, bytes, fvar, avar, gvar, hvar)
        type(font_variation), intent(out) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: fvar, avar, gvar, hvar

        integer :: axes_at, axis_count, axis_size, instance_count, instance_size, i, at, k, store_offset, map_offset

        if (fvar < 0) return
        if (u16(bytes, fvar) /= 1) return
        axes_at = fvar + u16(bytes, fvar + 4)
        axis_count = u16(bytes, fvar + 8)
        axis_size = u16(bytes, fvar + 10)
        instance_count = u16(bytes, fvar + 12)
        instance_size = u16(bytes, fvar + 14)
        if (axis_count < 1 .or. axis_count > MAX_AXES .or. axis_size < 20) return
        if (axes_at + axis_count * axis_size > size(bytes)) return
        allocate (self%tags(axis_count), self%axis_min(axis_count), self%axis_default(axis_count), &
                  self%axis_max(axis_count), self%coords(axis_count))
        do i = 1, axis_count
            at = axes_at + (i - 1) * axis_size
            do k = 1, 4
                self%tags(i)(k:k) = achar(iand(u8(bytes, at + k - 1), 127))
            end do
            self%axis_min(i) = fixed1616(bytes, at + 4)
            self%axis_default(i) = fixed1616(bytes, at + 8)
            self%axis_max(i) = fixed1616(bytes, at + 12)
            ! Eine Achse, deren Grenzen nicht um die Vorgabe liegen, bleibt fest auf der Vorgabe.
            if (.not. (self%axis_min(i) <= self%axis_default(i) .and. self%axis_default(i) <= self%axis_max(i))) then
                self%axis_min(i) = self%axis_default(i)
                self%axis_max(i) = self%axis_default(i)
            end if
        end do
        self%axis_count = axis_count
        self%coords = 0.0_real64
        ! Instanzen: Name (2), Merkmale (2), je Achse ein Wert; die Größe des Eintrags steht in der Tabelle.
        if (instance_size >= 4 + 4 * axis_count) then
            at = axes_at + axis_count * axis_size
            instance_count = min(instance_count, max(0, (size(bytes) - at) / instance_size))
            allocate (self%instances(axis_count, instance_count), self%instance_names(instance_count))
            do i = 1, instance_count
                self%instance_names(i) = u16(bytes, at)
                do k = 1, axis_count
                    self%instances(k, i) = fixed1616(bytes, at + 4 + 4 * (k - 1))
                end do
                at = at + instance_size
            end do
            self%instance_count = instance_count
        else
            allocate (self%instances(axis_count, 0), self%instance_names(0))
        end if
        ! avar nur, wenn es dieselben Achsen nennt (Fassung 1; die Zusätze der Fassung 2 bleiben unbeachtet).
        if (avar >= 0) then
            if (u16(bytes, avar) >= 1 .and. u16(bytes, avar + 6) == axis_count) self%avar = avar
        end if
        if (gvar >= 0) then
            if (u16(bytes, gvar) == 1 .and. u16(bytes, gvar + 4) == axis_count) then
                ! Verweise aus einer Datei: 32 Bit mit Vorzeichen, und die Addition zum Tabellenanfang darf nicht
                ! überlaufen (0x7FFFFFFF ergäbe sonst eine negative Stelle).
                if (u32(bytes, gvar + 8) >= 0 .and. u32(bytes, gvar + 16) >= 0 .and. &
                    u32(bytes, gvar + 8) <= huge(0) - gvar .and. u32(bytes, gvar + 16) <= huge(0) - gvar) then
                    self%gvar = gvar
                    self%shared_count = u16(bytes, gvar + 6)
                    self%shared_tuples = gvar + u32(bytes, gvar + 8)
                    self%gvar_glyphs = u16(bytes, gvar + 12)
                    self%gvar_long = iand(u16(bytes, gvar + 14), 1) /= 0
                    self%gvar_data = gvar + u32(bytes, gvar + 16)
                end if
            end if
        end if
        if (hvar >= 0) then
            store_offset = u32(bytes, hvar + 4)
            map_offset = u32(bytes, hvar + 8)
            if (u16(bytes, hvar) == 1 .and. store_offset > 0) then
                self%store = hvar + store_offset
                if (u16(bytes, self%store) == 1 .and. u32(bytes, self%store + 2) > 0) then
                    self%region_list = self%store + u32(bytes, self%store + 2)
                    if (u16(bytes, self%region_list) == axis_count) then
                        self%hvar = hvar
                        self%region_count = u16(bytes, self%region_list + 2)
                        if (map_offset > 0) self%advance_map = hvar + map_offset
                    end if
                end if
            end if
        end if
        allocate (self%region_scalars(max(self%region_count, 0)))
        self%region_scalars = 0.0_real64
    end subroutine variation_read

    ! Nummer der Achse mit dem Kennzeichen tag (1..axis_count), 0 wenn es sie nicht gibt.
    pure integer function axis_index(self, tag) result(index)
        type(font_variation), intent(in) :: self
        character(len=4), intent(in) :: tag

        integer :: i

        index = 0
        do i = 1, self%axis_count
            if (self%tags(i) == tag) then
                index = i
                return
            end if
        end do
    end function axis_index

    ! Setzt die Lage aus Nutzerwerten (eine Zahl je Achse, in ihren eigenen Einheiten, etwa 700 für wght): geklemmt
    ! auf die Grenzen der Achse, normiert, auf F2Dot14 gerundet, durch avar gebogen. Danach das Gewicht jeder Region
    ! des HVAR-Speichers. Eine Lage, die überall die Vorgabe ist, macht die Variation unwirksam.
    subroutine variation_set(self, bytes, user)
        type(font_variation), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        real(real64), intent(in) :: user(:)

        integer :: i, k, at
        real(real64) :: value, normal
        real(real64), allocatable :: peak(:), lower(:), upper(:)

        self%active = .false.
        if (self%axis_count == 0) return
        at = self%avar + 8
        do i = 1, self%axis_count
            value = self%axis_default(i)
            if (i <= size(user)) then
                if (abs(user(i)) <= huge(user(i))) value = min(max(user(i), self%axis_min(i)), self%axis_max(i))
            end if
            normal = 0.0_real64
            if (value < self%axis_default(i)) then
                normal = (value - self%axis_default(i)) / (self%axis_default(i) - self%axis_min(i))
            else if (value > self%axis_default(i)) then
                normal = (value - self%axis_default(i)) / (self%axis_max(i) - self%axis_default(i))
            end if
            normal = f2dot14(min(max(normal, -1.0_real64), 1.0_real64))
            if (self%avar >= 0) then
                normal = f2dot14(segment_map(bytes, at + 2, u16(bytes, at), normal))
                at = at + 2 + 4 * u16(bytes, at)
            end if
            self%coords(i) = normal
        end do
        self%active = any(self%coords /= 0.0_real64)
        ! Gewichte der Regionen (HVAR): je Region und Achse Anfang, Gipfel, Ende als F2Dot14.
        if (self%hvar >= 0) then
            allocate (peak(self%axis_count), lower(self%axis_count), upper(self%axis_count))
            do k = 1, self%region_count
                at = self%region_list + 4 + 6 * self%axis_count * (k - 1)
                do i = 1, self%axis_count
                    lower(i) = f2dot14_at(bytes, at + 6 * (i - 1))
                    peak(i) = f2dot14_at(bytes, at + 6 * (i - 1) + 2)
                    upper(i) = f2dot14_at(bytes, at + 6 * (i - 1) + 4)
                end do
                self%region_scalars(k) = support_scalar(self%coords, peak, lower, upper)
            end do
        end if
    end subroutine variation_set

    ! Verschiebung des Vorschubs von glyph aus HVAR in Einheiten der Schrift (nicht gerundet); 0 ohne HVAR.
    pure real(real64) function advance_delta(self, bytes, glyph) result(delta)
        type(font_variation), intent(in) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: glyph

        integer :: outer, inner, map_format, entry_format, map_count, entry_size, inner_bits, data, entry, i, index

        delta = 0.0_real64
        if (.not. self%active .or. self%hvar < 0 .or. glyph < 0) return
        outer = 0
        inner = glyph
        if (self%advance_map >= 0) then
            map_format = u8(bytes, self%advance_map)
            entry_format = u8(bytes, self%advance_map + 1)
            if (map_format == 0) then
                map_count = u16(bytes, self%advance_map + 2)
                data = self%advance_map + 4
            else if (map_format == 1) then
                map_count = u32(bytes, self%advance_map + 2)
                data = self%advance_map + 6
            else
                return
            end if
            if (map_count <= 0) return
            entry_size = iand(shiftr(entry_format, 4), 3) + 1
            inner_bits = iand(entry_format, 15) + 1
            index = min(glyph, map_count - 1)
            entry = 0
            do i = 0, entry_size - 1
                entry = ior(shiftl(entry, 8), u8(bytes, data + entry_size * index + i))
            end do
            outer = shiftr(entry, inner_bits)
            inner = iand(entry, shiftl(1, inner_bits) - 1)
        end if
        delta = store_delta(self, bytes, outer, inner)
    end function advance_delta

    ! Summe der Verschiebungen eines Eintrags (outer, inner) im Item Variation Store, gewichtet je Region.
    pure real(real64) function store_delta(self, bytes, outer, inner) result(delta)
        type(font_variation), intent(in) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: outer, inner

        integer :: data, item_count, word_count, region_indices, row_size, row, k, region, at
        integer(int64) :: row64
        logical :: long_words

        delta = 0.0_real64
        if (outer < 0 .or. outer >= u16(bytes, self%store + 6)) return
        if (u32(bytes, self%store + 8 + 4 * outer) <= 0) return
        data = self%store + u32(bytes, self%store + 8 + 4 * outer)
        item_count = u16(bytes, data)
        word_count = iand(u16(bytes, data + 2), 32767)
        long_words = iand(u16(bytes, data + 2), 32768) /= 0
        region_indices = u16(bytes, data + 4)
        if (inner < 0 .or. inner >= item_count) return
        word_count = min(word_count, region_indices)
        if (long_words) then
            row_size = 4 * word_count + 2 * (region_indices - word_count)
        else
            row_size = 2 * word_count + (region_indices - word_count)
        end if
        ! Zeile in 64 Bit rechnen: inner * row_size kann über 2 hoch 31 liegen (bis 65.535 mal 262.140) und
        ! zeigte sonst auf eine falsche, womöglich negative Stelle.
        row64 = int(data, int64) + 6_int64 + 2_int64 * region_indices + int(inner, int64) * row_size
        if (row64 < 0_int64 .or. row64 > int(huge(0), int64) - 4_int64 * region_indices) return
        row = int(row64)
        at = row
        do k = 1, region_indices
            region = u16(bytes, data + 6 + 2 * (k - 1)) + 1
            if (k <= word_count) then
                if (long_words) then
                    if (region <= self%region_count) delta = delta + self%region_scalars(region) * real(u32(bytes, at), real64)
                    at = at + 4
                else
                    if (region <= self%region_count) delta = delta + self%region_scalars(region) * real(s16(bytes, at), real64)
                    at = at + 2
                end if
            else
                if (long_words) then
                    if (region <= self%region_count) delta = delta + self%region_scalars(region) * real(s16(bytes, at), real64)
                    at = at + 2
                else
                    if (region <= self%region_count) delta = delta + self%region_scalars(region) * real(s8(bytes, at), real64)
                    at = at + 1
                end if
            end if
        end do
    end function store_delta

    ! Verschiebungen der Punkte von glyph für die gewählte Lage. base sind die Punkte des Zeichens in Einheiten der
    ! Schrift ohne Variation (Spalten x, y), die letzten vier die Phantompunkte; ends nennt je Kontur die Nummer ihres
    ! letzten Punkts (bei zusammengesetzten Zeichen ist jeder Teil eine eigene „Kontur“ aus einem Punkt, seinem
    ! Versatz). deltas bekommt je Punkt die Summe aller gewichteten Variationen; touched sagt, ob überhaupt eine
    ! Variation wirkte.
    subroutine glyph_deltas(self, bytes, glyph, base, ends, deltas, touched)
        type(font_variation), intent(in) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: glyph
        real(real64), intent(in) :: base(:, :)
        integer, intent(in) :: ends(:)
        real(real64), intent(out) :: deltas(:, :)
        logical, intent(out) :: touched

        integer, parameter :: SHARED_POINTS = 32768, COUNT_MASK = 4095
        integer, parameter :: EMBEDDED_PEAK = 32768, INTERMEDIATE = 16384, PRIVATE_POINTS = 8192
        integer :: start, finish, tuple_word, tuple_count, header, serial, t, data_size, tuple_index, axis_count
        integer :: tuple_end, at, n, listed, i, shared_listed
        integer, allocatable :: common_points(:), points(:)
        logical :: shared_all, all_points, ok
        real(real64) :: scalar
        real(real64), allocatable :: peak(:), lower(:), upper(:), dx(:), dy(:), tuple_dx(:), tuple_dy(:)
        logical, allocatable :: hit(:)

        deltas = 0.0_real64
        touched = .false.
        n = size(base, 2)
        if (.not. self%active .or. self%gvar < 0 .or. n < 4) return
        if (glyph < 0 .or. glyph >= self%gvar_glyphs) return
        if (self%gvar_long) then
            start = u32(bytes, self%gvar + 20 + 4 * glyph)
            finish = u32(bytes, self%gvar + 20 + 4 * glyph + 4)
        else
            start = 2 * u16(bytes, self%gvar + 20 + 2 * glyph)
            finish = 2 * u16(bytes, self%gvar + 20 + 2 * glyph + 2)
        end if
        if (start < 0 .or. finish < 0) return
        if (finish - start < 4) return
        start = self%gvar_data + start
        finish = self%gvar_data + finish
        if (start < 0 .or. finish > size(bytes)) return
        axis_count = self%axis_count
        allocate (peak(axis_count), lower(axis_count), upper(axis_count))
        allocate (tuple_dx(n), tuple_dy(n), hit(n))
        tuple_word = u16(bytes, start)
        tuple_count = iand(tuple_word, COUNT_MASK)
        serial = start + u16(bytes, start + 2)
        header = start + 4
        shared_all = .true.
        shared_listed = 0
        allocate (common_points(0))
        if (iand(tuple_word, SHARED_POINTS) /= 0) then
            call read_points(bytes, serial, finish, shared_all, common_points, shared_listed, ok)
            if (.not. ok) return
        end if
        do t = 1, tuple_count
            if (header + 4 > finish) return
            data_size = u16(bytes, header)
            tuple_index = u16(bytes, header + 2)
            header = header + 4
            ok = .true.
            if (iand(tuple_index, EMBEDDED_PEAK) /= 0) then
                do i = 1, axis_count
                    peak(i) = f2dot14_at(bytes, header + 2 * (i - 1))
                end do
                header = header + 2 * axis_count
            else
                if (iand(tuple_index, COUNT_MASK) >= self%shared_count) ok = .false.
                at = self%shared_tuples + 2 * axis_count * iand(tuple_index, COUNT_MASK)
                do i = 1, axis_count
                    peak(i) = f2dot14_at(bytes, at + 2 * (i - 1))
                end do
            end if
            if (iand(tuple_index, INTERMEDIATE) /= 0) then
                do i = 1, axis_count
                    lower(i) = f2dot14_at(bytes, header + 2 * (i - 1))
                    upper(i) = f2dot14_at(bytes, header + 2 * axis_count + 2 * (i - 1))
                end do
                header = header + 4 * axis_count
            else
                lower = min(peak, 0.0_real64)
                upper = max(peak, 0.0_real64)
            end if
            tuple_end = serial + data_size
            at = serial
            serial = tuple_end
            if (.not. ok) cycle
            if (tuple_end > finish) return
            scalar = support_scalar(self%coords, peak, lower, upper)
            if (scalar == 0.0_real64) cycle
            ! Punkte der Variation: eigene Liste oder die gemeinsame.
            if (iand(tuple_index, PRIVATE_POINTS) /= 0) then
                call read_points(bytes, at, tuple_end, all_points, points, listed, ok)
                if (.not. ok) cycle
            else
                all_points = shared_all
                listed = shared_listed
                points = common_points
            end if
            if (all_points) listed = n
            allocate (dx(listed), dy(listed))
            call read_deltas(bytes, at, tuple_end, dx, ok)
            if (ok) call read_deltas(bytes, at, tuple_end, dy, ok)
            if (ok) then
                touched = .true.
                if (all_points) then
                    deltas(1, :) = deltas(1, :) + scalar * dx
                    deltas(2, :) = deltas(2, :) + scalar * dy
                else
                    tuple_dx = 0.0_real64
                    tuple_dy = 0.0_real64
                    hit = .false.
                    do i = 1, listed
                        if (points(i) >= 0 .and. points(i) < n) then
                            tuple_dx(points(i) + 1) = dx(i)
                            tuple_dy(points(i) + 1) = dy(i)
                            hit(points(i) + 1) = .true.
                        end if
                    end do
                    call interpolate_untouched(base, ends, hit, tuple_dx, tuple_dy)
                    deltas(1, :) = deltas(1, :) + scalar * tuple_dx
                    deltas(2, :) = deltas(2, :) + scalar * tuple_dy
                end if
            end if
            deallocate (dx, dy)
        end do
    end subroutine glyph_deltas

    ! IUP: Punkte einer Kontur ohne eigene Verschiebung bekommen sie je Achse aus den beiden nächsten genannten
    ! Nachbarn (vorwärts und rückwärts, ringsum): zwischen deren Koordinaten linear, außerhalb die des näheren.
    ! Eine Kontur ohne genannten Punkt bleibt unverschoben. Die Phantompunkte sind je eine eigene Kontur.
    pure subroutine interpolate_untouched(base, ends, hit, dx, dy)
        real(real64), intent(in) :: base(:, :)
        integer, intent(in) :: ends(:)
        logical, intent(in) :: hit(:)
        real(real64), intent(inout) :: dx(:), dy(:)

        integer :: contour, first, last, i, previous, next, n, contours, k

        n = size(base, 2)
        contours = size(ends)
        first = 1
        do contour = 1, contours + 4
            if (contour <= contours) then
                last = min(ends(contour), n - 4)
            else
                last = n - 4 + (contour - contours)
            end if
            if (last < first) cycle
            if (.not. any(hit(first:last))) then
                dx(first:last) = 0.0_real64
                dy(first:last) = 0.0_real64
            else if (.not. all(hit(first:last))) then
                do i = first, last
                    if (hit(i)) cycle
                    ! Nächster genannter Punkt davor und danach, ringsum in der Kontur.
                    previous = i
                    do k = 1, last - first + 1
                        previous = previous - 1
                        if (previous < first) previous = last
                        if (hit(previous)) exit
                    end do
                    next = i
                    do k = 1, last - first + 1
                        next = next + 1
                        if (next > last) next = first
                        if (hit(next)) exit
                    end do
                    dx(i) = segment_delta(base(1, i), base(1, previous), dx(previous), base(1, next), dx(next))
                    dy(i) = segment_delta(base(2, i), base(2, previous), dy(previous), base(2, next), dy(next))
                end do
            end if
            first = last + 1
        end do
    end subroutine interpolate_untouched

    ! Verschiebung einer Koordinate x zwischen den Bezugspunkten (x1, d1) und (x2, d2), wie in der Spezifikation:
    ! gleiche Bezugskoordinaten mit verschiedenen Verschiebungen ergeben 0.
    pure real(real64) function segment_delta(x, x1_in, d1_in, x2_in, d2_in) result(delta)
        real(real64), intent(in) :: x, x1_in, d1_in, x2_in, d2_in

        real(real64) :: x1, x2, d1, d2, scale

        x1 = x1_in
        x2 = x2_in
        d1 = d1_in
        d2 = d2_in
        if (x1 == x2) then
            delta = merge(d1, 0.0_real64, d1 == d2)
            return
        end if
        if (x1 > x2) then
            x1 = x2_in
            x2 = x1_in
            d1 = d2_in
            d2 = d1_in
        end if
        if (x <= x1) then
            delta = d1
        else if (x >= x2) then
            delta = d2
        else
            scale = (d2 - d1) / (x2 - x1)
            delta = d1 + (x - x1) * scale
        end if
    end function segment_delta

    ! Gewicht einer Variation mit Gipfel peak und Bereich lower..upper an der Lage coords (normiert): Produkt der
    ! Gewichte je Achse; eine Achse mit Gipfel 0 oder ungültigem Bereich zählt nicht.
    pure real(real64) function support_scalar(coords, peak, lower, upper) result(scalar)
        real(real64), intent(in) :: coords(:), peak(:), lower(:), upper(:)

        integer :: i
        real(real64) :: c

        scalar = 1.0_real64
        do i = 1, size(coords)
            if (peak(i) == 0.0_real64) cycle
            c = coords(i)
            if (c == peak(i)) cycle
            if (lower(i) > peak(i) .or. peak(i) > upper(i)) cycle
            if (lower(i) < 0.0_real64 .and. upper(i) > 0.0_real64) cycle
            if (c <= lower(i) .or. c >= upper(i)) then
                scalar = 0.0_real64
                return
            end if
            if (c < peak(i)) then
                scalar = scalar * (c - lower(i)) / (peak(i) - lower(i))
            else
                scalar = scalar * (upper(i) - c) / (upper(i) - peak(i))
            end if
        end do
    end function support_scalar

    ! Gepackte Punktnummern ab at (rückt at weiter): Zahl 0 heißt alle Punkte; sonst Läufe von Zuwächsen in Bytes
    ! oder Wörtern. ok ist falsch, wenn die Daten vor finish enden.
    subroutine read_points(bytes, at, finish, all_points, points, listed, ok)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(inout) :: at
        integer, intent(in) :: finish
        logical, intent(out) :: all_points
        integer, allocatable, intent(inout) :: points(:)
        integer, intent(out) :: listed
        logical, intent(out) :: ok

        integer :: count, control, run, k, value

        ok = .false.
        all_points = .false.
        listed = 0
        if (allocated(points)) deallocate (points)
        if (at >= finish) return
        count = u8(bytes, at)
        at = at + 1
        if (iand(count, 128) /= 0) then
            if (at >= finish) return
            count = ior(shiftl(iand(count, 127), 8), u8(bytes, at))
            at = at + 1
        end if
        if (count == 0) then
            all_points = .true.
            allocate (points(0))
            ok = .true.
            return
        end if
        count = min(count, MAX_LISTED)
        allocate (points(count))
        value = 0
        do while (listed < count)
            if (at >= finish) return
            control = u8(bytes, at)
            at = at + 1
            run = iand(control, 127) + 1
            do k = 1, run
                if (listed >= count) exit
                if (iand(control, 128) /= 0) then
                    if (at + 2 > finish) return
                    value = value + u16(bytes, at)
                    at = at + 2
                else
                    if (at >= finish) return
                    value = value + u8(bytes, at)
                    at = at + 1
                end if
                listed = listed + 1
                points(listed) = value
            end do
        end do
        ok = .true.
    end subroutine read_points

    ! Gepackte Verschiebungen ab at, so viele, wie values Plätze hat: Läufe von Nullen, Bytes, Wörtern oder (nach der
    ! neueren Fassung der Spezifikation) 32-Bit-Zahlen.
    subroutine read_deltas(bytes, at, finish, values, ok)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(inout) :: at
        integer, intent(in) :: finish
        real(real64), intent(out) :: values(:)
        logical, intent(out) :: ok

        integer :: control, run, k, filled, kind

        ok = .false.
        values = 0.0_real64
        filled = 0
        do while (filled < size(values))
            if (at >= finish) return
            control = u8(bytes, at)
            at = at + 1
            run = iand(control, 63) + 1
            kind = iand(control, 192)
            do k = 1, run
                if (filled >= size(values)) exit
                filled = filled + 1
                select case (kind)
                case (128)
                    values(filled) = 0.0_real64
                case (64)
                    if (at + 2 > finish) return
                    values(filled) = real(s16(bytes, at), real64)
                    at = at + 2
                case (192)
                    if (at + 4 > finish) return
                    values(filled) = real(u32(bytes, at), real64)
                    at = at + 4
                case default
                    if (at >= finish) return
                    values(filled) = real(s8(bytes, at), real64)
                    at = at + 1
                end select
            end do
        end do
        ok = .true.
    end subroutine read_deltas

    ! Biegung einer normierten Koordinate durch die Abschnittsliste von avar (count Paare von F2Dot14 ab at).
    pure real(real64) function segment_map(bytes, at, count, value) result(mapped)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at, count
        real(real64), intent(in) :: value

        integer :: i
        real(real64) :: from_low, to_low, from_high, to_high

        mapped = value
        if (count <= 0) return
        from_low = f2dot14_at(bytes, at)
        to_low = f2dot14_at(bytes, at + 2)
        if (count == 1 .or. value <= from_low) then
            mapped = value - from_low + to_low
            return
        end if
        do i = 2, count
            from_high = f2dot14_at(bytes, at + 4 * (i - 1))
            to_high = f2dot14_at(bytes, at + 4 * (i - 1) + 2)
            if (value == from_high) then
                mapped = to_high
                return
            end if
            if (value < from_high) then
                if (from_high > from_low) then
                    mapped = to_low + (to_high - to_low) * (value - from_low) / (from_high - from_low)
                else
                    mapped = to_high
                end if
                return
            end if
            from_low = from_high
            to_low = to_high
        end do
        mapped = value - from_low + to_low
    end function segment_map

    pure real(real64) function f2dot14(value) result(rounded)
        real(real64), intent(in) :: value

        rounded = real(nint(value * 16384.0_real64), real64) / 16384.0_real64
    end function f2dot14

    ! --- Zahlen aus der Datei (höchstwertiges Byte voran, at ab 0, außerhalb 0), wie in truetype.f90. ---

    pure integer function u8(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = 0
        if (at >= 0 .and. at < size(bytes)) value = iand(int(bytes(at + 1)), 255)
    end function u8

    pure integer function s8(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = 0
        if (at >= 0 .and. at < size(bytes)) value = int(bytes(at + 1))
    end function s8

    pure integer function u16(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = 256 * u8(bytes, at) + u8(bytes, at + 1)
    end function u16

    pure integer function s16(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = u16(bytes, at)
        if (value >= 32768) value = value - 65536
    end function s16

    ! 32 Bit mit Vorzeichen (Verweise ab 2 hoch 31 kommen negativ an und gelten als ungültig).
    pure integer function u32(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = ior(shiftl(u16(bytes, at), 16), u16(bytes, at + 2))
    end function u32

    pure real(real64) function fixed1616(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = real(u32(bytes, at), real64) / 65536.0_real64
    end function fixed1616

    pure real(real64) function f2dot14_at(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = real(s16(bytes, at), real64) / 16384.0_real64
    end function f2dot14_at

end module truetype_variation
