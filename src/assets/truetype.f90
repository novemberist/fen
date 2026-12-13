! TrueType-Schriften lesen und Zeichen als Bild rechnen, ohne fremde Bibliothek. Reine Rechnung ohne Grafik: Die
! Datei wird als Bytes gehalten, daraus kommen je Zeichen der Umriss (Geraden und quadratische Bögen, auch aus
! zusammengesetzten Zeichen wie Umlauten), die Maße und das Bild in beliebiger Größe mit geglätteten Kanten.
!
! Was gelesen wird: Schriften mit TrueType-Umrissen (.ttf; Tabellen head, maxp, hhea, hmtx, loca, glyf, cmap in den
! Formaten 4 und 12, aus alten Dateien auch 0 und 6, bei Mac Roman nur die Zeichen, die mit ASCII übereinstimmen;
! kern im Format 0; Unterschneidung der Paare aus GPOS und wählbare einzelne Ersetzungen aus GSUB, etwa tnum, in
! opentype_layout.f90). Was nicht: OpenType mit PostScript-Umrissen (.otf, Tabelle CFF), Sammlungen (.ttc),
! Hinting (kleine Schrift ist deshalb etwas weicher als vom System gewohnt), Ligaturen und alles, was Zeichen je nach
! Nachbarn umformt.
!
! Das Bild eines Zeichens entsteht über die Fläche: Jede Kante des Umrisses trägt in jeden Bildpunkt, den sie
! durchläuft, ein, wie viel Fläche rechts von ihr liegt (mit Vorzeichen nach ihrer Richtung); die laufende Summe
! entlang der Zeile ist dann die Deckung jedes Bildpunkts, exakt für Geraden.
!
! Schriftdateien kommen vom Nutzer und aus alten Spielen, auch kaputte: Jede Zahl aus der Datei gilt als fremd.
! Gelesen wird nur innerhalb der Datei (außerhalb liest sich 0), Lagen werden ohne Überlauf geprüft, Schleifen
! laufen über begrenzte Zahlen, ein zusammengesetztes Zeichen hat ein festes Budget an Teilen und Punkten, und das
! Bild eines Zeichens reicht höchstens MAX_LINES Zeilenhöhen von der Schreibstelle weg (was darüber hinausragt,
! wird abgeschnitten).
module truetype
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use :: files, only: read_binary_file
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: runtime_limits, only: limit_miss
    use :: truetype_variation, only: font_variation, variation_read, variation_set, glyph_deltas, advance_delta, &
                                     axis_index
    use :: opentype_layout, only: font_layout, layout_read, pair_adjustment, layout_select, layout_substitute
    implicit none
    private

    public :: font_file
    integer(int64), parameter :: FONT_FILE_LIMIT = 64_int64 * 1024 * 1024

    ! Tiefer schachteln sich zusammengesetzte Zeichen nicht; eine kaputte Datei soll nicht endlos laufen.
    integer, parameter :: MAX_NESTING = 8
    ! So weit (in Bildpunkten) darf eine Folge von Geraden höchstens von einem Bogen abweichen.
    real(c_float), parameter :: FLATNESS = 0.05_c_float
    integer, parameter :: MAX_SEGMENTS = 24
    ! So viele Teile (einfache Zeichen und Verweise) darf ein zusammengesetztes Zeichen insgesamt haben, und so viele
    ! Punkte sein Umriss: Ein Zeichen, das sich selbst mehrfach enthält, wüchse sonst mit jeder Stufe um ein Vielfaches.
    integer, parameter :: MAX_PARTS = 256, MAX_POINTS = 65536
    ! So viele Zeilenhöhen reicht das Bild eines Zeichens höchstens nach jeder Seite, und nie mehr Bildpunkte als
    ! MAX_REACH (auch nicht bei riesiger Schrift).
    real(c_float), parameter :: MAX_LINES = 8.0_c_float, MAX_REACH = 2048.0_c_float
    ! Größter Betrag einer Koordinate im Umriss; die Schritte von Punkt zu Punkt summieren sich sonst über.
    integer, parameter :: MAX_COORDINATE = 16777216

    type :: font_file
        private
        integer(c_int8_t), allocatable :: bytes(:)
        integer :: glyf = -1, loca = -1, hmtx = -1, kern_pairs = -1, map = -1
        integer :: map_format = 0, kern_count = 0
        ! Die Zuordnung gilt für Mac Roman, nicht für Unicode: Nur die Zeichen unter 128 stimmen überein.
        logical :: ascii_only = .false.
        integer :: long_metrics = 0
        logical :: long_offsets = .false.
        logical, public :: ready = .false.
        integer, public :: glyph_count = 0
        ! Maße der Schrift in ihren eigenen Einheiten: Einheiten je Geviert, Höhe über und Tiefe unter der
        ! Grundlinie (descent ist negativ), zusätzlicher Abstand zwischen Zeilen.
        integer, public :: units_per_em = 1000
        integer, public :: ascent = 800, descent = -200, line_gap = 0
        ! Bezugshöhen aus der Tabelle OS/2 in Einheiten der Schrift (0: nicht angegeben). Das Hinting kleiner
        ! Schriften richtet Überhänge runder Zeichen an x-Höhe und Versalhöhe aus; ohne Angabe nimmt es die Oberkante
        ! der Zeichen x und H aus dem Umriss selbst.
        integer, public :: x_height = 0, cap_height = 0
        ! Variable Schrift: Achsen, Instanzen und die gewählte Lage (truetype_variation.f90). Ohne gewählte Lage ist
        ! varied falsch, und Umrisse und Vorschübe sind die der Vorgabeinstanz.
        type(font_variation), public :: variation
        logical, public :: varied = .false.
        integer, allocatable :: varied_advances(:)
        ! Unterschneidung und Ersetzungen aus GPOS/GSUB (opentype_layout.f90). Woher die Paare kommen:
        ! 0 keine, 1 Tabelle kern, 2 GPOS (hat eine Schrift beide, gilt GPOS wie bei HarfBuzz).
        type(font_layout) :: layout
        integer, public :: kerning_source = 0
    contains
        procedure :: load
        procedure :: load_bytes
        procedure :: glyph_of
        procedure :: advance_of
        procedure :: kerning
        procedure :: outline
        procedure :: render
        procedure :: set_variation
        procedure :: set_features
    end type font_file

contains

    ! Liest die Datei path. error nennt die Ursache, wenn es nicht geht (leer bei Erfolg).
    subroutine load(self, path, error)
        class(font_file), intent(inout) :: self
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error

        integer(c_int8_t), allocatable :: bytes(:)

        self%ready = .false.
        if (.not. read_binary_file(path, bytes, FONT_FILE_LIMIT)) then
            error = "Datei nicht lesbar"
            return
        end if
        call self%load_bytes(bytes, error)
    end subroutine load

    ! Übernimmt den Inhalt einer Schriftdatei.
    subroutine load_bytes(self, bytes, error)
        class(font_file), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=:), allocatable, intent(out) :: error

        integer :: tables, i, record, head, maxp, hhea, cmap, kern, cff, offset, length, version, os2, os2_length
        integer :: fvar, avar, gvar, hvar, gpos, gsub
        character(len=4) :: tag

        error = ""
        self%ready = .false.
        self%bytes = bytes
        if (size(bytes) < 12) then
            error = "Datei zu kurz"
            return
        end if
        tag = tag_at(self, 0)
        version = u32(self, 0)
        if (tag == "ttcf") then
            error = "Sammlungen mehrerer Schriften (.ttc) werden nicht gelesen"
            return
        else if (tag == "OTTO") then
            error = "OpenType mit PostScript-Umrissen (.otf) wird nicht gelesen, nur TrueType-Umrisse"
            return
        else if (version /= 65536 .and. tag /= "true") then
            error = "keine TrueType-Datei"
            return
        end if
        head = -1; maxp = -1; hhea = -1; cmap = -1; kern = -1; cff = -1; os2 = -1; os2_length = 0
        fvar = -1; avar = -1; gvar = -1; hvar = -1; gpos = -1; gsub = -1
        self%varied = .false.
        if (allocated(self%varied_advances)) deallocate (self%varied_advances)
        self%glyf = -1; self%loca = -1; self%hmtx = -1
        tables = u16(self, 4)
        do i = 0, tables - 1
            record = 12 + 16 * i
            if (record + 16 > size(bytes)) exit
            offset = u32(self, record + 8)
            length = u32(self, record + 12)
            if (offset < 0 .or. length < 0) cycle
            if (offset > size(bytes) - length) cycle
            select case (tag_at(self, record))
            case ("head"); head = offset
            case ("maxp"); maxp = offset
            case ("hhea"); hhea = offset
            case ("hmtx"); self%hmtx = offset
            case ("loca"); self%loca = offset
            case ("glyf"); self%glyf = offset
            case ("cmap"); cmap = offset
            case ("kern"); kern = offset
            case ("CFF "); cff = offset
            case ("fvar"); fvar = offset
            case ("avar"); avar = offset
            case ("gvar"); gvar = offset
            case ("HVAR"); hvar = offset
            case ("GPOS"); gpos = offset
            case ("GSUB"); gsub = offset
            case ("OS/2")
                os2 = offset
                os2_length = length
            end select
        end do
        if (min(head, maxp, hhea, self%hmtx, self%loca, self%glyf, cmap) < 0) then
            error = "eine nötige Tabelle fehlt"
            if (cff >= 0) error = "keine TrueType-Umrisse in der Datei (PostScript)"
            return
        end if
        self%units_per_em = max(u16(self, head + 18), 1)
        self%long_offsets = s16(self, head + 50) /= 0
        self%glyph_count = u16(self, maxp + 4)
        self%ascent = s16(self, hhea + 4)
        self%descent = s16(self, hhea + 6)
        self%line_gap = s16(self, hhea + 8)
        self%long_metrics = max(u16(self, hhea + 34), 1)
        if (self%ascent - self%descent <= 0) then
            self%ascent = nint(0.8 * self%units_per_em)
            self%descent = -nint(0.2 * self%units_per_em)
        end if
        call read_height_zones(self, os2, os2_length)
        call choose_map(self, cmap)
        if (self%map < 0) then
            error = "keine lesbare Zuordnung von Zeichen (cmap in Format 0, 4, 6 oder 12)"
            return
        end if
        call find_kerning(self, kern)
        call layout_read(self%layout, self%bytes, gpos, gsub)
        self%kerning_source = 0
        if (self%kern_count > 0) self%kerning_source = 1
        if (self%layout%pair_count > 0) self%kerning_source = 2
        call variation_read(self%variation, self%bytes, fvar, avar, gvar, hvar)
        self%ready = .true.
    end subroutine load_bytes

    ! Liest x-Höhe und Versalhöhe aus der Tabelle OS/2 (ab Fassung 2, Felder sxHeight und sCapHeight bei 86 und 88).
    ! Fehlt die Tabelle oder die Fassung, bleiben beide 0; das Hinting nimmt dann die Oberkante von x und H aus dem
    ! Umriss. Jede Zahl der Datei gilt als fremd: nur endliche, positive Werte im Bereich der Schrift zählen.
    subroutine read_height_zones(self, os2, length)
        type(font_file), intent(inout) :: self
        integer, intent(in) :: os2, length

        integer :: limit

        self%x_height = 0
        self%cap_height = 0
        if (os2 < 0) return
        if (length < 90) return
        if (os2 + 90 > size(self%bytes)) return
        if (u16(self, os2) < 2) return
        limit = 4 * self%units_per_em
        if (s16(self, os2 + 86) > 0) self%x_height = min(s16(self, os2 + 86), limit)
        if (s16(self, os2 + 88) > 0) self%cap_height = min(s16(self, os2 + 88), limit)
    end subroutine read_height_zones

    ! Sucht in der Tabelle cmap die Zuordnung für Unicode: am liebsten die volle (Format 12), sonst die für die
    ! ersten 65.536 Zeichen (Format 4), sonst die einfachen Tabellen alter Dateien (Format 6 für einen Bereich,
    ! Format 0 für 256 Zeichen). Hat eine Datei nur eine Zuordnung für Mac Roman, gilt sie für ASCII.
    subroutine choose_map(self, cmap)
        type(font_file), intent(inout) :: self
        integer, intent(in) :: cmap

        integer, parameter :: FORMATS(4) = [0, 6, 4, 12]
        integer :: count, i, platform, encoding, offset, sub, format, rank, best
        logical :: unicode, mac_roman

        self%map = -1
        self%ascii_only = .false.
        best = 0
        count = u16(self, cmap + 2)
        do i = 0, count - 1
            platform = u16(self, cmap + 4 + 8 * i)
            encoding = u16(self, cmap + 6 + 8 * i)
            offset = u32(self, cmap + 8 + 8 * i)
            if (offset < 0 .or. offset > size(self%bytes) - cmap - 16) cycle
            sub = cmap + offset
            format = u16(self, sub)
            ! Unicode steht unter Plattform 0 oder unter Plattform 3 mit Kodierung 1 oder 10; Mac Roman unter
            ! Plattform 1 mit Kodierung 0.
            unicode = platform == 0 .or. (platform == 3 .and. (encoding == 1 .or. encoding == 10))
            mac_roman = platform == 1 .and. encoding == 0
            if (.not. (unicode .or. mac_roman) .or. .not. any(FORMATS == format)) cycle
            if (mac_roman .and. format /= 0 .and. format /= 6) cycle
            rank = findloc(FORMATS, format, dim=1) + merge(4, 0, unicode)
            if (rank > best) then
                best = rank
                self%map = sub
                self%map_format = format
                self%ascii_only = .not. unicode
            end if
        end do
    end subroutine choose_map

    ! Sucht in der Tabelle kern die erste waagerechte Liste von Paaren (Format 0).
    subroutine find_kerning(self, kern)
        type(font_file), intent(inout) :: self
        integer, intent(in) :: kern

        integer :: tables, i, sub, coverage

        self%kern_pairs = -1
        self%kern_count = 0
        if (kern < 0) return
        if (u16(self, kern) /= 0) return
        tables = u16(self, kern + 2)
        sub = kern + 4
        do i = 1, tables
            if (sub + 14 > size(self%bytes)) return
            coverage = u16(self, sub + 4)
            if (iand(coverage, 1) == 1 .and. shiftr(coverage, 8) == 0 .and. iand(coverage, 6) == 0) then
                self%kern_count = u16(self, sub + 6)
                self%kern_pairs = sub + 14
                if (self%kern_pairs + 6 * self%kern_count > size(self%bytes)) self%kern_count = 0
                return
            end if
            sub = sub + max(u16(self, sub + 2), 6)
        end do
    end subroutine find_kerning

    ! Nummer des Zeichens mit der Unicode-Nummer code in dieser Schrift; 0, wenn sie es nicht hat (unter 0 liegt in
    ! jeder Schrift das Ersatzzeichen).
    pure function glyph_of(self, code) result(glyph)
        class(font_file), intent(in) :: self
        integer, intent(in) :: code
        integer :: glyph

        glyph = mapped_glyph(self, code)
        if (glyph == 0 .or. self%layout%single_count == 0) return
        glyph = layout_substitute(self%layout, self%bytes, glyph)
        if (glyph < 0 .or. glyph >= self%glyph_count) glyph = 0
    end function glyph_of

    ! Wählt einzelne Ersetzungen aus GSUB (etwa "tnum" für Ziffern gleicher Breite, "cv05" für das l mit Fuß); von da
    ! an liefert glyph_of das ersetzte Zeichen, und Vorschub, Umriss und Unterschneidung folgen ihm. Eine leere Liste
    ! schaltet ab. error nennt Merkmale, die die Schrift nicht als einzelne Ersetzung führt (die übrigen gelten).
    subroutine set_features(self, tags, error)
        class(font_file), intent(inout) :: self
        character(len=4), intent(in) :: tags(:)
        character(len=:), allocatable, intent(out) :: error

        character(len=:), allocatable :: missing

        error = ""
        call layout_select(self%layout, self%bytes, tags, missing)
        if (len(missing) > 0) error = "Merkmal ohne einzelne Ersetzung in der Schrift: " // missing
    end subroutine set_features

    ! Zeichen zur Unicode-Nummer allein aus cmap, ohne Ersetzungen.
    pure function mapped_glyph(self, code) result(glyph)
        class(font_file), intent(in) :: self
        integer, intent(in) :: code
        integer :: glyph

        integer :: segments, low, high, middle, ends, starts, deltas, ranges, first, offset, groups, at

        glyph = 0
        if (.not. self%ready .or. code < 0) return
        if (self%ascii_only .and. code > 127) return
        if (self%map_format == 0) then
            if (code > 255) return
            glyph = u8(self, self%map + 6 + code)
        else if (self%map_format == 6) then
            first = u16(self, self%map + 6)
            if (code < first .or. code >= first + u16(self, self%map + 8)) return
            glyph = u16(self, self%map + 10 + 2 * (code - first))
        else if (self%map_format == 4) then
            if (code > 65535) return
            segments = u16(self, self%map + 6) / 2
            ends = self%map + 14
            starts = ends + 2 * segments + 2
            deltas = starts + 2 * segments
            ranges = deltas + 2 * segments
            if (ranges + 2 * segments > size(self%bytes)) return
            ! Der erste Abschnitt, dessen Ende nicht vor dem Zeichen liegt.
            low = 0
            high = segments - 1
            do while (low < high)
                middle = (low + high) / 2
                if (u16(self, ends + 2 * middle) < code) then
                    low = middle + 1
                else
                    high = middle
                end if
            end do
            if (low >= segments) return
            first = u16(self, starts + 2 * low)
            if (first > code .or. u16(self, ends + 2 * low) < code) return
            offset = u16(self, ranges + 2 * low)
            if (offset == 0) then
                glyph = iand(code + u16(self, deltas + 2 * low), 65535)
            else
                at = ranges + 2 * low + offset + 2 * (code - first)
                if (at + 2 > size(self%bytes)) return
                glyph = u16(self, at)
                if (glyph /= 0) glyph = iand(glyph + u16(self, deltas + 2 * low), 65535)
            end if
        else if (self%map_format == 12) then
            groups = u32(self, self%map + 12)
            if (groups < 0 .or. groups > (size(self%bytes) - self%map - 16) / 12) return
            low = 0
            high = groups - 1
            do while (low <= high)
                middle = (low + high) / 2
                at = self%map + 16 + 12 * middle
                if (code < u32(self, at)) then
                    high = middle - 1
                else if (code > u32(self, at + 4)) then
                    low = middle + 1
                else
                    ! Die Nummer des ersten Zeichens der Gruppe kann aus einer kaputten Datei beliebig groß sein.
                    if (u32(self, at + 8) >= 0 .and. u32(self, at + 8) < self%glyph_count) &
                        glyph = u32(self, at + 8) + code - u32(self, at)
                    exit
                end if
            end do
        end if
        if (glyph < 0 .or. glyph >= self%glyph_count) glyph = 0
    end function mapped_glyph

    ! Um so viel rückt die Schreibstelle nach dem Zeichen glyph vor, in Einheiten der Schrift.
    pure function advance_of(self, glyph) result(advance)
        class(font_file), intent(in) :: self
        integer, intent(in) :: glyph
        integer :: advance

        advance = 0
        if (.not. self%ready .or. glyph < 0 .or. glyph >= self%glyph_count) return
        if (self%varied) then
            advance = self%varied_advances(glyph + 1)
            return
        end if
        advance = u16(self, self%hmtx + 4 * min(glyph, self%long_metrics - 1))
    end function advance_of

    ! Vorschub und linker Rand aus hmtx, ohne Variation (Grundlage der Phantompunkte).
    pure integer function raw_advance(self, glyph) result(advance)
        type(font_file), intent(in) :: self
        integer, intent(in) :: glyph

        advance = u16(self, self%hmtx + 4 * min(glyph, self%long_metrics - 1))
    end function raw_advance

    pure integer function left_bearing(self, glyph) result(bearing)
        type(font_file), intent(in) :: self
        integer, intent(in) :: glyph

        if (glyph < self%long_metrics) then
            bearing = s16(self, self%hmtx + 4 * glyph + 2)
        else
            bearing = s16(self, self%hmtx + 4 * self%long_metrics + 2 * (glyph - self%long_metrics))
        end if
    end function left_bearing

    ! Wählt die Instanz einer variablen Schrift. tags nennt Achsen (etwa "wght", "opsz"), values ihre Werte in
    ! Einheiten der Achse (wght 700); nicht genannte Achsen bleiben auf der Vorgabe, Werte außerhalb der Grenzen
    ! werden geklemmt (clamped sagt, ob das geschah). error nennt eine Achse, die es nicht gibt, oder eine Schrift ohne
    ! Achsen; dann bleibt die Vorgabeinstanz. Danach liefern outline, render und advance_of die Instanz; eine Lage auf
    ! der Vorgabe (alle Achsen auf ihrer Vorgabe) ändert nichts. Die Vorschübe kommen aus HVAR, ohne HVAR (oder mit
    ! use_phantoms, für Prüfungen) aus den Phantompunkten von gvar; sie werden hier für alle Zeichen einmal gerechnet
    ! und auf ganze Einheiten gerundet, wie bei FreeType und HarfBuzz.
    subroutine set_variation(self, tags, values, error, clamped, use_phantoms)
        class(font_file), intent(inout) :: self
        character(len=4), intent(in) :: tags(:)
        real(real64), intent(in) :: values(:)
        character(len=:), allocatable, intent(out) :: error
        logical, intent(out), optional :: clamped
        logical, intent(in), optional :: use_phantoms

        real(real64), allocatable :: user(:)
        real(c_float), allocatable :: points(:, :)
        logical, allocatable :: on_curve(:)
        integer, allocatable :: ends(:)
        real(real64) :: shift(2), advance
        integer :: i, k, glyph
        logical :: phantoms

        error = ""
        if (present(clamped)) clamped = .false.
        self%varied = .false.
        if (allocated(self%varied_advances)) deallocate (self%varied_advances)
        if (.not. self%ready) then
            error = "Schrift nicht geladen"
            return
        end if
        if (self%variation%axis_count == 0) then
            if (size(tags) > 0) error = "keine variable Schrift (Tabelle fvar fehlt oder ist nicht lesbar)"
            return
        end if
        user = self%variation%axis_default
        do i = 1, min(size(tags), size(values))
            k = axis_index(self%variation, tags(i))
            if (k == 0) then
                error = "Achse '"//tags(i)//"' gibt es in der Schrift nicht (Achsen:"
                do k = 1, self%variation%axis_count
                    error = error//" "//self%variation%tags(k)
                end do
                error = error//")"
                return
            end if
            if (.not. abs(values(i)) <= huge(values(i))) then
                error = "Wert der Achse '"//tags(i)//"' ist keine endliche Zahl"
                return
            end if
            if (present(clamped)) then
                if (values(i) < self%variation%axis_min(k) .or. values(i) > self%variation%axis_max(k)) clamped = .true.
            end if
            user(k) = values(i)
        end do
        call variation_set(self%variation, self%bytes, user)
        if (.not. self%variation%active) return
        phantoms = self%variation%hvar < 0
        if (present(use_phantoms)) phantoms = phantoms .or. use_phantoms
        allocate (self%varied_advances(self%glyph_count))
        self%varied = .true.
        do glyph = 0, self%glyph_count - 1
            if (phantoms) then
                call self%outline(glyph, points, on_curve, ends, shift)
                advance = real(raw_advance(self, glyph), real64) + shift(2) - shift(1)
            else
                advance = real(raw_advance(self, glyph), real64) + advance_delta(self%variation, self%bytes, glyph)
            end if
            ! Eine kaputte Tabelle kann beliebig große Verschiebungen liefern; der Vorschub bleibt in 16 Bit.
            self%varied_advances(glyph + 1) = nint(min(max(advance, 0.0_real64), 65535.0_real64))
        end do
    end subroutine set_variation

    ! Unterschneidung: Um so viel rückt right näher an left (negativ) oder weiter weg, in Einheiten der Schrift.
    ! Aus GPOS (Merkmal kern, opentype_layout.f90), wenn die Schrift dort Paare führt, sonst aus der Tabelle kern.
    ! Bei variablen Schriften gilt der Wert der Vorgabeinstanz.
    pure function kerning(self, left, right) result(shift)
        class(font_file), intent(in) :: self
        integer, intent(in) :: left, right
        integer :: shift

        integer :: low, high, middle, at, pair, wanted

        shift = 0
        if (self%kerning_source == 2) then
            shift = pair_adjustment(self%layout, self%bytes, left, right)
            return
        end if
        if (self%kern_count == 0) return
        ! Beide Nummern haben 16 Bit; als ein Paar verglichen, ohne dass das Vorzeichen stört.
        wanted = ior(shiftl(left, 16), right)
        low = 0
        high = self%kern_count - 1
        do while (low <= high)
            middle = (low + high) / 2
            at = self%kern_pairs + 6 * middle
            pair = u32(self, at)
            if (unsigned_less(pair, wanted)) then
                low = middle + 1
            else if (pair == wanted) then
                shift = s16(self, at + 4)
                return
            else
                high = middle - 1
            end if
        end do
    end function kerning

    ! Umriss des Zeichens glyph in Einheiten der Schrift (y nach oben): Punkte (x, y), ob sie auf der Kurve liegen
    ! (sonst sind es Leitpunkte quadratischer Bögen), und je geschlossenem Zug die Nummer seines letzten Punkts.
    ! Die Enden steigen streng, das letzte ist die Zahl der Punkte. Ein Zeichen ohne Umriss (Leerzeichen) hat keine
    ! Punkte; ebenso ein Teil, der sich nicht stimmig lesen lässt.
    ! Mit gewählter Lage (set_variation) ist es der Umriss dieser Instanz; phantom_shift nennt dann, wie weit die
    ! Phantompunkte links und rechts (Schreibstelle und Vorschub) gewandert sind, in Einheiten der Schrift (der
    ! Umriss ist schon um die linke Wanderung zurückgeschoben, wie bei FreeType und fontTools).
    subroutine outline(self, glyph, points, on_curve, ends, phantom_shift)
        class(font_file), intent(in) :: self
        integer, intent(in) :: glyph
        real(c_float), allocatable, intent(out) :: points(:, :)
        logical, allocatable, intent(out) :: on_curve(:)
        integer, allocatable, intent(out) :: ends(:)
        real(real64), intent(out), optional :: phantom_shift(2)

        real(c_float), parameter :: UNCHANGED(2, 3) = reshape([1.0, 0.0, 0.0, 1.0, 0.0, 0.0], [2, 3])
        real(c_float), allocatable :: kept_points(:, :)
        logical, allocatable :: kept_on(:)
        integer, allocatable :: kept_ends(:)
        integer :: point_count, end_count, budget
        real(real64) :: phantom(2)

        allocate (points(2, 64), on_curve(64), ends(8))
        point_count = 0
        end_count = 0
        budget = MAX_PARTS
        phantom = 0.0_real64
        if (self%ready) call gather(self, glyph, UNCHANGED, 0, budget, points, on_curve, ends, point_count, end_count, &
                                    phantom)
        if (present(phantom_shift)) phantom_shift = phantom
        ! Auf die gefüllte Länge kürzen, über neue Felder: Die Zuweisung eines Ausschnitts an das eigene Feld (mit
        ! Neuanlegen) meldete der UB-Sanitizer als Überlauf in gfortrans Rechnung der Größe.
        allocate (kept_points(2, point_count), kept_on(point_count), kept_ends(end_count))
        kept_points = points(:, :point_count)
        kept_on = on_curve(:point_count)
        kept_ends = ends(:end_count)
        call move_alloc(kept_points, points)
        call move_alloc(kept_on, on_curve)
        call move_alloc(kept_ends, ends)
    end subroutine outline

    ! Hängt den Umriss von glyph an, durch placement gebracht (Spalten: Bild von x, Bild von y, Versatz). budget zählt
    ! die Teile, die noch gelesen werden dürfen.
    ! Mit gewählter Lage verschiebt gvar die Punkte vor dem Unterbringen (einfache Zeichen) und die Versätze der Teile
    ! (zusammengesetzte); phantom bekommt auf der obersten Stufe die Wanderung der Phantompunkte links und rechts.
    recursive subroutine gather(self, glyph, placement, depth, budget, points, on_curve, ends, point_count, end_count, &
                                phantom)
        type(font_file), intent(in) :: self
        integer, intent(in) :: glyph, depth
        real(c_float), intent(in) :: placement(2, 3)
        integer, intent(inout) :: budget
        real(c_float), allocatable, intent(inout) :: points(:, :)
        logical, allocatable, intent(inout) :: on_curve(:)
        integer, allocatable, intent(inout) :: ends(:)
        integer, intent(inout) :: point_count, end_count
        real(real64), intent(inout) :: phantom(2)

        integer, parameter :: ON = 1, X_SHORT = 2, Y_SHORT = 4, REPEATS = 8, X_SAME = 16, Y_SAME = 32
        integer, parameter :: WORDS = 1, OFFSETS = 2, ONE_SCALE = 8, MORE = 32, TWO_SCALES = 64, MATRIX = 128
        integer :: start, finish, contours, at, count, i, flag, repeat, value, first_point, flags, child
        integer :: base, child_start, anchors(2), parent_point, child_point
        integer, allocatable :: point_flags(:), contour_ends(:)
        real(c_float) :: own(2, 3), combined(2, 3), shift(2), offset(2)
        ! Teile eines zusammengesetzten Zeichens, erst alle gelesen, dann (mit Variation verschoben) gesammelt.
        integer :: part_count, part
        integer :: part_child(MAX_PARTS), part_flags(MAX_PARTS), part_anchors(2, MAX_PARTS)
        real(c_float) :: part_own(2, 3, MAX_PARTS)
        real(real64), allocatable :: plain(:, :), moves(:, :)
        logical :: moved, truncated

        if (glyph < 0 .or. glyph >= self%glyph_count) return
        if (depth > MAX_NESTING) then
            call limit_miss("Glyphenverschachtelung", 1, MAX_NESTING)
            return
        end if
        if (budget <= 0) then
            call limit_miss("Glyphenteile", 1, MAX_PARTS)
            return
        end if
        budget = budget - 1
        if (self%long_offsets) then
            start = u32(self, self%loca + 4 * glyph)
            finish = u32(self, self%loca + 4 * glyph + 4)
        else
            start = 2 * u16(self, self%loca + 2 * glyph)
            finish = 2 * u16(self, self%loca + 2 * glyph + 2)
        end if
        ! Gleicher Anfang und Ende: ein Zeichen ohne Umriss. (Fortran wertet .or. nicht verkürzt aus; deshalb erst
        ! das Vorzeichen, dann die Differenz.)
        if (start < 0 .or. finish < 0) return
        if (finish - start < 10 .or. finish > size(self%bytes) - self%glyf) then
            ! Ohne Umriss (Leerzeichen) können sich mit Variation trotzdem die Phantompunkte bewegen (Vorschub).
            if (self%varied .and. depth == 0) then
                allocate (plain(2, 4), moves(2, 4))
                plain = 0.0_real64
                plain(1, 1) = real(-left_bearing(self, glyph), real64)
                plain(1, 2) = plain(1, 1) + real(raw_advance(self, glyph), real64)
                call glyph_deltas(self%variation, self%bytes, glyph, plain, [integer ::], moves, moved)
                if (moved) phantom = moves(1, 1:2)
            end if
            return
        end if
        at = self%glyf + start
        contours = s16(self, at)
        at = at + 10

        if (contours >= 0) then
            if (contours == 0) return
            ! Erst prüfen, dann anhängen: Ein Zug, der vor seinem Vorgänger endet, macht das ganze Zeichen unbrauchbar.
            allocate (contour_ends(contours))
            do i = 1, contours
                contour_ends(i) = u16(self, at + 2 * (i - 1)) + 1
            end do
            if (contour_ends(1) < 1) return
            do i = 2, contours
                if (contour_ends(i) <= contour_ends(i - 1)) return
            end do
            count = contour_ends(contours)
            if (point_count + count > MAX_POINTS) then
                call limit_miss("Glyphenpunkte", 1, MAX_POINTS)
                return
            end if
            at = at + 2 * contours
            ! Die Anweisungen fürs Hinting überspringen.
            at = at + 2 + u16(self, at)
            allocate (point_flags(count))
            i = 0
            do while (i < count)
                if (at >= size(self%bytes)) return
                flag = u8(self, at)
                at = at + 1
                repeat = 0
                if (iand(flag, REPEATS) /= 0) then
                    repeat = u8(self, at)
                    at = at + 1
                end if
                point_flags(i + 1:min(i + 1 + repeat, count)) = flag
                i = i + 1 + repeat
            end do
            call make_room(point_count + count, end_count + contours)
            ends(end_count + 1:end_count + contours) = point_count + contour_ends
            end_count = end_count + contours
            first_point = point_count
            ! Erst alle x, dann alle y, jeweils als Schritt vom vorigen Punkt.
            value = 0
            do i = 1, count
                if (iand(point_flags(i), X_SHORT) /= 0) then
                    value = value + merge(u8(self, at), -u8(self, at), iand(point_flags(i), X_SAME) /= 0)
                    at = at + 1
                else if (iand(point_flags(i), X_SAME) == 0) then
                    value = value + s16(self, at)
                    at = at + 2
                end if
                if (value > MAX_COORDINATE .or. value < -MAX_COORDINATE) &
                    call limit_miss("Glyphenkoordinaten", 1, MAX_COORDINATE)
                value = max(min(value, MAX_COORDINATE), -MAX_COORDINATE)
                points(1, first_point + i) = real(value, c_float)
                on_curve(first_point + i) = iand(point_flags(i), ON) /= 0
            end do
            value = 0
            do i = 1, count
                if (iand(point_flags(i), Y_SHORT) /= 0) then
                    value = value + merge(u8(self, at), -u8(self, at), iand(point_flags(i), Y_SAME) /= 0)
                    at = at + 1
                else if (iand(point_flags(i), Y_SAME) == 0) then
                    value = value + s16(self, at)
                    at = at + 2
                end if
                if (value > MAX_COORDINATE .or. value < -MAX_COORDINATE) &
                    call limit_miss("Glyphenkoordinaten", 1, MAX_COORDINATE)
                value = max(min(value, MAX_COORDINATE), -MAX_COORDINATE)
                points(2, first_point + i) = real(value, c_float)
            end do
            if (self%varied) then
                ! Punkte der Instanz: Vorgabe plus Verschiebungen aus gvar; die vier Phantompunkte liegen dahinter.
                allocate (plain(2, count + 4), moves(2, count + 4))
                plain(:, :count) = real(points(:, first_point + 1:first_point + count), real64)
                plain(:, count + 1) = [real(s16(self, self%glyf + start + 2) - left_bearing(self, glyph), real64), 0.0_real64]
                plain(:, count + 2) = [plain(1, count + 1) + real(raw_advance(self, glyph), real64), 0.0_real64]
                plain(:, count + 3:count + 4) = 0.0_real64
                call glyph_deltas(self%variation, self%bytes, glyph, plain, contour_ends, moves, moved)
                if (moved) then
                    if (depth == 0) then
                        phantom = [moves(1, count + 1), moves(1, count + 2)]
                        moves(1, :) = moves(1, :) - phantom(1)
                    end if
                    ! Verschiebungen aus einer kaputten Tabelle können riesig sein: dieselbe Grenze wie für Punkte.
                    points(:, first_point + 1:first_point + count) = real(min(max(plain(:, :count) + moves(:, :count), &
                        -real(MAX_COORDINATE, real64)), real(MAX_COORDINATE, real64)), c_float)
                end if
            end if
            do i = first_point + 1, first_point + count
                points(:, i) = placement(:, 1) * points(1, i) + placement(:, 2) * points(2, i) + placement(:, 3)
            end do
            point_count = point_count + count
        else
            ! Zusammengesetzt: andere Zeichen, jedes verschoben und unter Umständen gestreckt (ä aus a und Punkten).
            ! Verschoben wird um einen Versatz oder so, dass ein Punkt des Teils auf einem Punkt des bisher
            ! Zusammengesetzten liegt (Punktnummern statt Versatz, in alten Schriften für Akzente üblich). Erst werden
            ! alle Teile gelesen (mit Variation verschiebt gvar ihre Versätze, je Teil ein „Punkt“), dann gesammelt.
            base = point_count
            part_count = 0
            truncated = .false.
            do
                if (at + 4 > size(self%bytes)) then
                    truncated = .true.
                    exit
                end if
                if (part_count >= MAX_PARTS) then
                    call limit_miss("Glyphenteile", 1, MAX_PARTS)
                    exit
                end if
                flags = u16(self, at)
                child = u16(self, at + 2)
                at = at + 4
                shift = 0.0_c_float
                anchors = -1
                if (iand(flags, WORDS) /= 0) then
                    if (iand(flags, OFFSETS) /= 0) then
                        shift = real([s16(self, at), s16(self, at + 2)], c_float)
                    else
                        anchors = [u16(self, at), u16(self, at + 2)]
                    end if
                    at = at + 4
                else
                    if (iand(flags, OFFSETS) /= 0) then
                        shift = real([s8(self, at), s8(self, at + 1)], c_float)
                    else
                        anchors = [u8(self, at), u8(self, at + 1)]
                    end if
                    at = at + 2
                end if
                own = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float, shift(1), shift(2)], [2, 3])
                if (iand(flags, ONE_SCALE) /= 0) then
                    own(1, 1) = fixed(self, at)
                    own(2, 2) = own(1, 1)
                    at = at + 2
                else if (iand(flags, TWO_SCALES) /= 0) then
                    own(1, 1) = fixed(self, at)
                    own(2, 2) = fixed(self, at + 2)
                    at = at + 4
                else if (iand(flags, MATRIX) /= 0) then
                    own(:, 1) = [fixed(self, at), fixed(self, at + 2)]
                    own(:, 2) = [fixed(self, at + 4), fixed(self, at + 6)]
                    at = at + 8
                end if
                part_count = part_count + 1
                part_flags(part_count) = flags
                part_child(part_count) = child
                part_anchors(:, part_count) = anchors
                part_own(:, :, part_count) = own
                if (iand(flags, MORE) == 0) exit
            end do
            if (self%varied .and. part_count > 0) then
                ! Je Teil sein Versatz als Punkt (Teile mit Punktnummern bleiben, wo die Nummern sie hinlegen), dahinter
                ! die vier Phantompunkte; jeder Teil ist für die Ergänzung fehlender Verschiebungen eine eigene Kontur.
                allocate (plain(2, part_count + 4), moves(2, part_count + 4))
                do part = 1, part_count
                    plain(:, part) = real(part_own(:, 3, part), real64)
                end do
                plain(:, part_count + 1) = [real(s16(self, self%glyf + start + 2) - left_bearing(self, glyph), real64), &
                                           0.0_real64]
                plain(:, part_count + 2) = [plain(1, part_count + 1) + real(raw_advance(self, glyph), real64), 0.0_real64]
                plain(:, part_count + 3:part_count + 4) = 0.0_real64
                call glyph_deltas(self%variation, self%bytes, glyph, plain, [(part, part = 1, part_count)], moves, moved)
                if (moved) then
                    do part = 1, part_count
                        if (part_anchors(1, part) < 0) part_own(:, 3, part) = real(min(max(plain(:, part) + &
                            moves(:, part), -real(MAX_COORDINATE, real64)), real(MAX_COORDINATE, real64)), c_float)
                    end do
                    if (depth == 0) phantom = min(max([moves(1, part_count + 1), moves(1, part_count + 2)], &
                                                     -real(MAX_COORDINATE, real64)), real(MAX_COORDINATE, real64))
                end if
            end if
            do part = 1, part_count
                if (budget <= 0) then
                    call limit_miss("Glyphenteile", 1, MAX_PARTS)
                    return
                end if
                own = part_own(:, :, part)
                anchors = part_anchors(:, part)
                child = part_child(part)
                combined(:, 1) = placement(:, 1) * own(1, 1) + placement(:, 2) * own(2, 1)
                combined(:, 2) = placement(:, 1) * own(1, 2) + placement(:, 2) * own(2, 2)
                combined(:, 3) = placement(:, 1) * own(1, 3) + placement(:, 2) * own(2, 3) + placement(:, 3)
                child_start = point_count
                call gather(self, child, combined, depth + 1, budget, points, on_curve, ends, point_count, end_count, &
                            phantom)
                if (anchors(1) >= 0) then
                    ! Beide Punkte liegen schon im Raum des Ganzen; der Teil rückt um ihren Abstand. Nummern, die es
                    ! nicht gibt, lassen ihn, wo er ist.
                    parent_point = base + anchors(1) + 1
                    child_point = child_start + anchors(2) + 1
                    if (parent_point <= child_start .and. child_point <= point_count) then
                        offset = points(:, parent_point) - points(:, child_point)
                        do i = child_start + 1, point_count
                            points(:, i) = points(:, i) + offset
                        end do
                    end if
                end if
            end do
            if (truncated) return
            ! Oberste Stufe mit Variation: der ganze Umriss rückt um die Wanderung des linken Phantompunkts zurück.
            if (depth == 0 .and. phantom(1) /= 0.0_real64) then
                do i = 1, point_count
                    points(1, i) = real(real(points(1, i), real64) - phantom(1), c_float)
                end do
            end if
        end if

    contains

        subroutine make_room(wanted_points, wanted_ends)
            integer, intent(in) :: wanted_points, wanted_ends

            real(c_float), allocatable :: more_points(:, :)
            logical, allocatable :: more_on(:)
            integer, allocatable :: more_ends(:)

            if (wanted_points > size(on_curve)) then
                allocate (more_points(2, 2 * wanted_points), more_on(2 * wanted_points))
                more_points(:, :point_count) = points(:, :point_count)
                more_on(:point_count) = on_curve(:point_count)
                call move_alloc(more_points, points)
                call move_alloc(more_on, on_curve)
            end if
            if (wanted_ends > size(ends)) then
                allocate (more_ends(2 * wanted_ends))
                more_ends(:end_count) = ends(:end_count)
                call move_alloc(more_ends, ends)
            end if
        end subroutine make_room

    end subroutine gather

    ! Bild des Zeichens glyph bei pixels_per_unit Bildpunkten je Einheit der Schrift: coverage (Spalte, Zeile, oberste
    ! Zeile zuerst) mit der Deckung jedes Bildpunkts von 0 bis 1. left ist der Abstand des linken Bildrands von der
    ! Schreibstelle nach rechts, top der des oberen Bildrands von der Grundlinie nach oben, beides in Bildpunkten.
    ! Ein Zeichen ohne Umriss ergibt ein Bild ohne Ausdehnung. Das Bild reicht höchstens MAX_LINES Zeilenhöhen (und
    ! MAX_REACH Bildpunkte) von der Schreibstelle weg; was eine kaputte Schrift weiter hinaus zeichnet, fällt weg.
    subroutine render(self, glyph, pixels_per_unit, coverage, left, top)
        class(font_file), intent(in) :: self
        integer, intent(in) :: glyph
        real(c_float), intent(in) :: pixels_per_unit
        real(c_float), allocatable, intent(out) :: coverage(:, :)
        integer, intent(out) :: left, top

        real(c_float), allocatable :: points(:, :), area(:)
        logical, allocatable :: on_curve(:)
        integer, allocatable :: ends(:)
        real(c_float) :: start(2), current(2), control(2), point(2), middle(2), total, reach, low(2), high(2)
        integer :: width, height, contour, first, last, i, count
        logical :: pending

        left = 0
        top = 0
        call self%outline(glyph, points, on_curve, ends)
        reach = min(MAX_LINES * real(self%ascent - self%descent, c_float) * pixels_per_unit, MAX_REACH)
        if (size(ends) == 0 .or. size(on_curve) == 0 .or. .not. (reach > 0.0_c_float)) then
            allocate (coverage(0, 0))
            return
        end if
        ! In Bildpunkte, y nach unten, mit einem Bildpunkt Rand ringsum; die Grenzen erst als Gleitkommazahl
        ! beschnitten, damit nichts Riesiges in eine ganze Zahl muss.
        points = points * pixels_per_unit
        low = max(minval(points, dim=2), -reach)
        high = min(maxval(points, dim=2), reach)
        if (any(low > high)) then
            allocate (coverage(0, 0))
            return
        end if
        left = floor(low(1)) - 1
        top = ceiling(high(2)) + 1
        width = ceiling(high(1)) - left + 2
        height = top - floor(low(2)) + 2
        points(1, :) = points(1, :) - real(left, c_float)
        points(2, :) = real(top, c_float) - points(2, :)
        ! Zwei Plätze mehr: Eine Kante am rechten Rand der letzten Zeile schreibt einen Bildpunkt weiter.
        allocate (area(width * height + 2))
        area = 0.0_c_float

        first = 1
        do contour = 1, size(ends)
            last = ends(contour)
            count = last - first + 1
            if (count >= 2 .and. last <= size(on_curve)) then
                ! Beginn auf der Kurve: ein Punkt dort, sonst die Mitte zwischen zwei Leitpunkten.
                if (on_curve(first)) then
                    start = points(:, first)
                else if (on_curve(last)) then
                    start = points(:, last)
                else
                    start = 0.5_c_float * (points(:, first) + points(:, last))
                end if
                current = start
                pending = .false.
                do i = first, last
                    point = points(:, i)
                    if (on_curve(i)) then
                        if (pending) then
                            call add_curve(current, control, point)
                        else
                            call add_line(current, point)
                        end if
                        current = point
                        pending = .false.
                    else
                        ! Zwei Leitpunkte hintereinander: Dazwischen liegt ein gedachter Punkt auf der Kurve.
                        if (pending) then
                            middle = 0.5_c_float * (control + point)
                            call add_curve(current, control, middle)
                            current = middle
                        end if
                        control = point
                        pending = .true.
                    end if
                end do
                if (pending) then
                    call add_curve(current, control, start)
                else
                    call add_line(current, start)
                end if
            end if
            first = last + 1
        end do

        allocate (coverage(width, height))
        total = 0.0_c_float
        do i = 1, width * height
            total = total + area(i)
            ! Die Summe geht über viele Beiträge; was davon als Rest bleibt, ist keine Deckung.
            coverage(modulo(i - 1, width) + 1, (i - 1) / width + 1) = merge(min(abs(total), 1.0_c_float), 0.0_c_float, &
                                                                             abs(total) > 1.0e-4_c_float)
        end do

    contains

        ! Ein quadratischer Bogen als Folge von Geraden, so viele, dass sie höchstens FLATNESS abweichen.
        subroutine add_curve(from, lead, to)
            real(c_float), intent(in) :: from(2), lead(2), to(2)

            real(c_float) :: before(2), next(2), t
            integer :: pieces, piece

            if (ceiling(sqrt(0.25_c_float * norm2(from - 2.0_c_float * lead + to) / FLATNESS)) > MAX_SEGMENTS) &
                call limit_miss("Glyphen-Kurvenstücke", 1, MAX_SEGMENTS)
            pieces = min(MAX_SEGMENTS, max(1, ceiling(sqrt(0.25_c_float * norm2(from - 2.0_c_float * lead + to) / FLATNESS))))
            before = from
            do piece = 1, pieces
                t = real(piece, c_float) / real(pieces, c_float)
                next = (1.0_c_float - t)**2 * from + 2.0_c_float * t * (1.0_c_float - t) * lead + t**2 * to
                call add_line(before, next)
                before = next
            end do
        end subroutine add_curve

        ! Trägt die Kante von a nach b ein: je Zeile, die sie durchläuft, in jeden berührten Bildpunkt die Änderung
        ! der Deckung, die sie dort bewirkt. Was über oder unter dem Bild liegt, fällt weg; was links davon liegt, zählt
        ! in der ersten Spalte, was rechts liegt, im Platz hinter der letzten (beides stimmt für die Summe der Zeile).
        subroutine add_line(a, b)
            real(c_float), intent(in) :: a(2), b(2)

            real(c_float) :: upper(2), lower(2), way, slope, x, next_x, dy, d, x0, x1, x0_floor, within, share
            real(c_float) :: first_part, last_part, second_part, before_last, from_y, to_y
            integer :: row, row_start, x0_cell, x1_cell, cell

            if (a(2) == b(2)) return
            if (a(2) < b(2)) then
                way = 1.0_c_float
                upper = a
                lower = b
            else
                way = -1.0_c_float
                upper = b
                lower = a
            end if
            if (lower(2) <= 0.0_c_float .or. upper(2) >= real(height, c_float)) return
            slope = (lower(1) - upper(1)) / (lower(2) - upper(2))
            do row = floor(max(upper(2), 0.0_c_float)), ceiling(min(lower(2), real(height, c_float))) - 1
                row_start = row * width + 1
                from_y = max(real(row, c_float), upper(2))
                to_y = min(real(row + 1, c_float), lower(2))
                dy = to_y - from_y
                x = upper(1) + slope * (from_y - upper(2))
                next_x = upper(1) + slope * (to_y - upper(2))
                d = dy * way
                x0 = min(max(min(x, next_x), 0.0_c_float), real(width, c_float))
                x1 = min(max(x, next_x, 0.0_c_float), real(width, c_float))
                x0_floor = real(floor(x0), c_float)
                x0_cell = int(x0_floor)
                x1_cell = ceiling(x1)
                if (x1_cell <= x0_cell + 1) then
                    ! Die Kante bleibt in einem Bildpunkt: Fläche links und rechts ihrer Mitte.
                    within = 0.5_c_float * (x0 + x1) - x0_floor
                    area(row_start + x0_cell) = area(row_start + x0_cell) + d - d * within
                    area(row_start + x0_cell + 1) = area(row_start + x0_cell + 1) + d * within
                else
                    share = 1.0_c_float / (x1 - x0)
                    first_part = 0.5_c_float * share * (1.0_c_float - (x0 - x0_floor))**2
                    last_part = 0.5_c_float * share * (x1 - real(x1_cell, c_float) + 1.0_c_float)**2
                    area(row_start + x0_cell) = area(row_start + x0_cell) + d * first_part
                    if (x1_cell == x0_cell + 2) then
                        area(row_start + x0_cell + 1) = area(row_start + x0_cell + 1) + d * (1.0_c_float - first_part - last_part)
                    else
                        second_part = share * (1.5_c_float - (x0 - x0_floor))
                        area(row_start + x0_cell + 1) = area(row_start + x0_cell + 1) + d * (second_part - first_part)
                        do cell = x0_cell + 2, x1_cell - 2
                            area(row_start + cell) = area(row_start + cell) + d * share
                        end do
                        before_last = second_part + real(x1_cell - x0_cell - 3, c_float) * share
                        area(row_start + x1_cell - 1) = area(row_start + x1_cell - 1) + d * (1.0_c_float - before_last - last_part)
                    end if
                    area(row_start + x1_cell) = area(row_start + x1_cell) + d * last_part
                end if
            end do
        end subroutine add_line

    end subroutine render

    ! --- Zahlen aus der Datei: alles steht mit dem höchstwertigen Byte voran; at zählt ab 0. Außerhalb der Datei 0. ---

    pure function u8(self, at) result(value)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        integer :: value

        value = 0
        if (at >= 0 .and. at < size(self%bytes)) value = iand(int(self%bytes(at + 1)), 255)
    end function u8

    pure function s8(self, at) result(value)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        integer :: value

        value = 0
        if (at >= 0 .and. at < size(self%bytes)) value = int(self%bytes(at + 1))
    end function s8

    pure function u16(self, at) result(value)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        integer :: value

        value = 256 * u8(self, at) + u8(self, at + 1)
    end function u16

    pure function s16(self, at) result(value)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        integer :: value

        value = u16(self, at)
        if (value >= 32768) value = value - 65536
    end function s16

    ! 32 Bit; Werte ab 2 hoch 31 kommen negativ an und gelten den Aufrufern als ungültig.
    pure function u32(self, at) result(value)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        integer :: value

        value = ior(shiftl(u16(self, at), 16), u16(self, at + 2))
    end function u32

    ! Festkommazahl mit 14 Stellen hinter dem Komma.
    pure function fixed(self, at) result(value)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        real(c_float) :: value

        value = real(s16(self, at), c_float) / 16384.0_c_float
    end function fixed

    pure function tag_at(self, at) result(tag)
        class(font_file), intent(in) :: self
        integer, intent(in) :: at
        character(len=4) :: tag

        integer :: i

        do i = 1, 4
            tag(i:i) = achar(iand(u8(self, at + i - 1), 127))
        end do
    end function tag_at

    ! Vergleich zweier 32-Bit-Zahlen ohne Vorzeichen.
    pure function unsigned_less(a, b) result(less)
        integer, intent(in) :: a, b
        logical :: less

        less = ieor(a, -huge(0) - 1) < ieor(b, -huge(0) - 1)
    end function unsigned_less

end module truetype
