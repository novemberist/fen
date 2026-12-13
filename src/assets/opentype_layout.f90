! OpenType-Layout aus GPOS und GSUB: Unterschneidung der Paare (GPOS LookupType 2, Format 1 und 2, auch hinter
! Extension Typ 9) für das Merkmal kern und einzelne Ersetzungen (GSUB LookupType 1, auch hinter Extension Typ 7)
! für wählbare Merkmale wie tnum (Ziffern gleicher Breite) und cv05 (l mit Fuß).
!
! Reine Rechnung über den Bytes, die font_file hält (wie truetype_variation.f90): Beim Laden merkt sich das Modul nur
! die Lage der Teiltabellen; Paare und Ersetzungen werden bei jeder Frage in der Datei nachgeschlagen (Abdeckung und
! Klassen per binärer Suche). Ausgeklappt wären die Klassenpaare von Inter einige Millionen Einträge.
!
! Regeln wie HarfBuzz: Die Lookups eines Merkmals laufen in der Reihenfolge der Lookup-Liste, jeder höchstens einmal
! (Adwaita nennt im Skript DFLT dieselben Lookups zweimal). In einem Lookup gilt die erste Teiltabelle, deren
! Abdeckung das linke Zeichen nennt; Format 1 nur, wenn das rechte Zeichen in seiner Liste steht, Format 2 immer
! (auch mit Wert 0). Die XAdvance-Werte mehrerer Lookups addieren sich. Gesucht wird das Merkmal in der Vorgabe-
! Sprache des Skripts latn, sonst DFLT. Nicht gelesen: Geräte- und Variationstabellen (bei variablen Schriften
! schwankt die Unterschneidung über die Achsen; hier gilt die Vorgabeinstanz), Wert 2 des Paars, Markenfilter und
! jede Abhängigkeit von mehr als zwei Nachbarn.
!
! Jede Zahl der Datei gilt als fremd: außerhalb der Datei liest sich 0, Listen sind durch ihre 16-Bit-Zahl
! begrenzt, höchstens MAX_SUBTABLES Teiltabellen je Tabelle werden gemerkt.
module opentype_layout
    use, intrinsic :: iso_c_binding, only: c_int8_t
    implicit none
    private

    public :: font_layout, layout_read, pair_adjustment, layout_select, layout_substitute

    ! So viele Teiltabellen merkt sich das Modul je Merkmal höchstens (Inter: 7 für kern); weitere bleiben still weg.
    integer, parameter :: MAX_SUBTABLES = 4096
    integer, parameter :: PAIR_TYPE = 2, PAIR_EXTENSION = 9, SINGLE_TYPE = 1, SINGLE_EXTENSION = 7

    type :: font_layout
        integer :: gpos = -1, gsub = -1
        ! Teiltabellen der Paare (Lage in der Datei) und die Nummer ihres Lookups, in Lookup-Reihenfolge.
        integer :: pair_count = 0
        integer, allocatable :: pair_tables(:), pair_lookups(:)
        ! Gewählte einzelne Ersetzungen (layout_select), ebenso.
        integer :: single_count = 0
        integer, allocatable :: single_tables(:), single_lookups(:)
    end type font_layout

contains

    ! Merkt sich die Teiltabellen der Paare des Merkmals kern. gpos und gsub sind die Lagen der Tabellen (-1: fehlt).
    subroutine layout_read(self, bytes, gpos, gsub)
        type(font_layout), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: gpos, gsub

        character(len=4), parameter :: KERN(1) = ["kern"]

        self%gpos = gpos
        self%gsub = gsub
        call collect(bytes, gpos, KERN, PAIR_TYPE, PAIR_EXTENSION, self%pair_count, self%pair_tables, self%pair_lookups)
        self%single_count = 0
        if (allocated(self%single_tables)) deallocate (self%single_tables, self%single_lookups)
    end subroutine layout_read

    ! Wählt die einzelnen Ersetzungen der Merkmale tags (etwa "tnum", "cv05"); eine leere Liste schaltet sie ab.
    ! missing nennt die Merkmale, die die Schrift nicht als einzelne Ersetzung führt (leer: alle gefunden).
    subroutine layout_select(self, bytes, tags, missing)
        type(font_layout), intent(inout) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=4), intent(in) :: tags(:)
        character(len=:), allocatable, intent(out) :: missing

        integer :: i, count
        integer, allocatable :: tables(:), lookups(:)

        missing = ""
        do i = 1, size(tags)
            call collect(bytes, self%gsub, tags(i:i), SINGLE_TYPE, SINGLE_EXTENSION, count, tables, lookups)
            if (count == 0) then
                if (len(missing) > 0) missing = missing // ", "
                missing = missing // trim(tags(i))
            end if
        end do
        call collect(bytes, self%gsub, tags, SINGLE_TYPE, SINGLE_EXTENSION, self%single_count, self%single_tables, &
                     self%single_lookups)
    end subroutine layout_select

    ! Unterschneidung des Paars (left, right) aus GPOS in Einheiten der Schrift: der XAdvance des linken Zeichens.
    pure integer function pair_adjustment(self, bytes, left, right) result(shift)
        type(font_layout), intent(in) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: left, right

        integer :: i, done, table, index, value
        logical :: applied

        shift = 0
        done = -1
        do i = 1, self%pair_count
            if (self%pair_lookups(i) == done) cycle
            table = self%pair_tables(i)
            index = coverage_index(bytes, table + u16(bytes, table + 2), left)
            if (index < 0) cycle
            call pair_in_table(bytes, table, index, left, right, applied, value)
            if (applied) then
                shift = shift + value
                done = self%pair_lookups(i)
            end if
        end do
    end function pair_adjustment

    ! Zeichen nach den gewählten einzelnen Ersetzungen (layout_select); ohne Wahl unverändert.
    pure integer function layout_substitute(self, bytes, glyph) result(result_glyph)
        type(font_layout), intent(in) :: self
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: glyph

        integer :: i, done, table, index, format

        result_glyph = glyph
        done = -1
        do i = 1, self%single_count
            if (self%single_lookups(i) == done) cycle
            table = self%single_tables(i)
            format = u16(bytes, table)
            if (format /= 1 .and. format /= 2) cycle
            index = coverage_index(bytes, table + u16(bytes, table + 2), result_glyph)
            if (index < 0) cycle
            if (format == 1) then
                result_glyph = modulo(result_glyph + s16(bytes, table + 4), 65536)
            else
                if (index >= u16(bytes, table + 4)) cycle
                result_glyph = u16(bytes, table + 6 + 2 * index)
            end if
            done = self%single_lookups(i)
        end do
    end function layout_substitute

    ! --- Paare ---

    ! Wert des Paars in einer Teiltabelle (Format 1 oder 2), deren Abdeckung left an der Stelle index nennt.
    pure subroutine pair_in_table(bytes, table, index, left, right, applied, value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: table, index, left, right
        logical, intent(out) :: applied
        integer, intent(out) :: value

        integer :: format, format1, format2, size1, size2, pair_set, count, record, low, high, middle, second
        integer :: class1, class2, class1_count, class2_count

        applied = .false.
        value = 0
        format = u16(bytes, table)
        format1 = u16(bytes, table + 4)
        format2 = u16(bytes, table + 6)
        size1 = value_size(format1)
        size2 = value_size(format2)
        if (format == 1) then
            if (index >= u16(bytes, table + 8)) return
            pair_set = table + u16(bytes, table + 10 + 2 * index)
            count = u16(bytes, pair_set)
            record = 2 + size1 + size2
            low = 0
            high = count - 1
            do while (low <= high)
                middle = (low + high) / 2
                second = u16(bytes, pair_set + 2 + record * middle)
                if (second < right) then
                    low = middle + 1
                else if (second > right) then
                    high = middle - 1
                else
                    applied = .true.
                    value = x_advance(bytes, pair_set + 4 + record * middle, format1)
                    return
                end if
            end do
        else if (format == 2) then
            class1 = class_of(bytes, table + u16(bytes, table + 8), left)
            class2 = class_of(bytes, table + u16(bytes, table + 10), right)
            class1_count = u16(bytes, table + 12)
            class2_count = u16(bytes, table + 14)
            if (class1 >= class1_count .or. class2 >= class2_count) return
            applied = .true.
            value = x_advance(bytes, table + 16 + (class1 * class2_count + class2) * (size1 + size2), format1)
        end if
    end subroutine pair_in_table

    ! Größe eines ValueRecord in Bytes: zwei je gesetztem Bit der unteren acht.
    pure integer function value_size(format) result(bytes_needed)
        integer, intent(in) :: format

        bytes_needed = 2 * popcnt(iand(format, 255))
    end function value_size

    ! XAdvance (Bit 2) eines ValueRecord an der Stelle at; 0, wenn das Format ihn nicht führt.
    pure integer function x_advance(bytes, at, format) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at, format

        value = 0
        if (iand(format, 4) == 0) return
        value = s16(bytes, at + 2 * popcnt(iand(format, 3)))
    end function x_advance

    ! --- Abdeckung und Klassen ---

    ! Stelle von glyph in der Abdeckung (Format 1: Liste, Format 2: Bereiche); -1, wenn sie es nicht nennt.
    pure integer function coverage_index(bytes, coverage, glyph) result(index)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: coverage, glyph

        integer :: format, count, low, high, middle, first, last, at

        index = -1
        format = u16(bytes, coverage)
        count = u16(bytes, coverage + 2)
        low = 0
        high = count - 1
        if (format == 1) then
            do while (low <= high)
                middle = (low + high) / 2
                first = u16(bytes, coverage + 4 + 2 * middle)
                if (first < glyph) then
                    low = middle + 1
                else if (first > glyph) then
                    high = middle - 1
                else
                    index = middle
                    return
                end if
            end do
        else if (format == 2) then
            do while (low <= high)
                middle = (low + high) / 2
                at = coverage + 4 + 6 * middle
                first = u16(bytes, at)
                last = u16(bytes, at + 2)
                if (last < glyph) then
                    low = middle + 1
                else if (first > glyph) then
                    high = middle - 1
                else
                    index = u16(bytes, at + 4) + glyph - first
                    return
                end if
            end do
        end if
    end function coverage_index

    ! Klasse von glyph in einer ClassDef (Format 1: Reihe ab einem Zeichen, Format 2: Bereiche); sonst 0.
    pure integer function class_of(bytes, classes, glyph) result(class)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: classes, glyph

        integer :: format, first, count, low, high, middle, at

        class = 0
        format = u16(bytes, classes)
        if (format == 1) then
            first = u16(bytes, classes + 2)
            count = u16(bytes, classes + 4)
            if (glyph >= first .and. glyph < first + count) class = u16(bytes, classes + 6 + 2 * (glyph - first))
        else if (format == 2) then
            count = u16(bytes, classes + 2)
            low = 0
            high = count - 1
            do while (low <= high)
                middle = (low + high) / 2
                at = classes + 4 + 6 * middle
                if (u16(bytes, at + 2) < glyph) then
                    low = middle + 1
                else if (u16(bytes, at) > glyph) then
                    high = middle - 1
                else
                    class = u16(bytes, at + 4)
                    return
                end if
            end do
        end if
    end function class_of

    ! --- Merkmale und Lookups ---

    ! Sammelt die Teiltabellen der Art kind (direkt oder hinter Extension extension) aus allen Lookups der Merkmale
    ! tags in der Vorgabesprache von latn, sonst DFLT; nach Nummer des Lookups, jeder einmal.
    subroutine collect(bytes, table, tags, kind, extension, count, tables, lookups)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: table, kind, extension
        character(len=4), intent(in) :: tags(:)
        integer, intent(out) :: count
        integer, allocatable, intent(inout) :: tables(:), lookups(:)

        integer :: lookup_list, lookup_count, lookup, i, sub_count, s, sub, kind_here
        logical, allocatable :: wanted(:)

        count = 0
        if (allocated(tables)) deallocate (tables)
        if (allocated(lookups)) deallocate (lookups)
        allocate (tables(0), lookups(0))
        if (table < 0) return
        if (u16(bytes, table) /= 1) return
        lookup_list = table + u16(bytes, table + 8)
        lookup_count = u16(bytes, lookup_list)
        allocate (wanted(0:max(lookup_count - 1, 0)))
        wanted = .false.
        call mark_lookups(bytes, table, tags, lookup_count, wanted)
        if (.not. any(wanted)) return
        deallocate (tables, lookups)
        allocate (tables(64), lookups(64))
        do i = 0, lookup_count - 1
            if (.not. wanted(i)) cycle
            lookup = lookup_list + u16(bytes, lookup_list + 2 + 2 * i)
            kind_here = u16(bytes, lookup)
            if (kind_here /= kind .and. kind_here /= extension) cycle
            sub_count = u16(bytes, lookup + 4)
            do s = 0, sub_count - 1
                sub = lookup + u16(bytes, lookup + 6 + 2 * s)
                if (kind_here == extension) then
                    if (u16(bytes, sub) /= 1) cycle
                    if (u16(bytes, sub + 2) /= kind) cycle
                    if (u32(bytes, sub + 4) <= 0) cycle
                    if (u32(bytes, sub + 4) >= size(bytes) - sub) cycle
                    sub = sub + u32(bytes, sub + 4)
                end if
                if (count == MAX_SUBTABLES) exit
                if (count == size(tables)) then
                    tables = [tables, tables]
                    lookups = [lookups, lookups]
                end if
                count = count + 1
                tables(count) = sub
                lookups(count) = i
            end do
        end do
        tables = tables(:count)
        lookups = lookups(:count)
    end subroutine collect

    ! Kreuzt in wanted die Lookups der Merkmale tags an (Vorgabesprache von latn, sonst DFLT).
    subroutine mark_lookups(bytes, table, tags, lookup_count, wanted)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: table, lookup_count
        character(len=4), intent(in) :: tags(:)
        logical, intent(inout) :: wanted(0:)

        integer :: script_list, feature_list, script, lang, count, i, f, feature, feature_index, n, k, index

        script_list = table + u16(bytes, table + 4)
        feature_list = table + u16(bytes, table + 6)
        script = find_script(bytes, script_list, "latn")
        if (script < 0) script = find_script(bytes, script_list, "DFLT")
        if (script < 0) return
        if (u16(bytes, script) == 0) return
        lang = script + u16(bytes, script)
        count = u16(bytes, lang + 4)
        do i = 0, count - 1
            feature_index = u16(bytes, lang + 6 + 2 * i)
            if (feature_index >= u16(bytes, feature_list)) cycle
            f = feature_list + 2 + 6 * feature_index
            if (.not. any(tags == tag_at(bytes, f))) cycle
            feature = feature_list + u16(bytes, f + 4)
            n = u16(bytes, feature + 2)
            do k = 0, n - 1
                index = u16(bytes, feature + 4 + 2 * k)
                if (index < lookup_count) wanted(index) = .true.
            end do
        end do
    end subroutine mark_lookups

    ! Lage der Skripttabelle mit dem Kennzeichen tag; -1, wenn die Liste es nicht führt.
    pure integer function find_script(bytes, script_list, tag) result(script)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: script_list
        character(len=4), intent(in) :: tag

        integer :: i

        script = -1
        do i = 0, u16(bytes, script_list) - 1
            if (tag_at(bytes, script_list + 2 + 6 * i) == tag) then
                script = script_list + u16(bytes, script_list + 6 + 6 * i)
                return
            end if
        end do
    end function find_script

    ! --- Zahlen aus der Datei (höchstwertiges Byte voran, at ab 0, außerhalb 0), wie in truetype.f90. ---

    pure integer function u8(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = 0
        if (at >= 0 .and. at < size(bytes)) value = iand(int(bytes(at + 1)), 255)
    end function u8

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

    pure function tag_at(bytes, at) result(tag)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at
        character(len=4) :: tag

        integer :: i

        do i = 1, 4
            tag(i:i) = achar(u8(bytes, at + i - 1))
        end do
    end function tag_at

end module opentype_layout
