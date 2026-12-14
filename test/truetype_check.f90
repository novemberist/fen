! Area: gui
! Modultest für truetype an der eingecheckten Schrift Liberation Sans: Zuordnung der Zeichen, Maße, Umrisse (auch
! zusammengesetzter Zeichen) und das gerechnete Bild, geprüft an Zeichen, deren Fläche sich abschätzen lässt.
program truetype_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use :: files, only: read_binary_file
    use :: truetype
    implicit none

    character(len=*), parameter :: FONT = "assets/fonts/LiberationSans-Regular.ttf"
    type(font_file) :: sans, broken
    character(len=:), allocatable :: error
    real(c_float), allocatable :: points(:, :), image(:, :), larger(:, :)
    logical, allocatable :: on_curve(:)
    integer, allocatable :: ends(:)
    real(c_float) :: scale, ink, expected
    integer :: failures, left, top, plain_ends, column
    integer(c_int8_t) :: junk(64)
    integer(c_int8_t), allocatable :: original(:), bytes(:)

    failures = 0
    call sans%load(FONT, error)
    call check("die Schrift lässt sich lesen", sans%ready .and. len(error) == 0)
    if (.not. sans%ready) then
        print '(2a)', "truetype_check: ", error
        error stop 1
    end if
    call check("Maße der Schrift", sans%units_per_em == 2048 .and. sans%ascent > 1500 .and. sans%descent < -300 &
               .and. sans%glyph_count > 2000)
    call check("Zeichen finden: A, a, ä, Euro haben verschiedene Nummern", sans%glyph_of(65) > 0 &
               .and. sans%glyph_of(97) > 0 .and. sans%glyph_of(228) > 0 .and. sans%glyph_of(8364) > 0 &
               .and. sans%glyph_of(65) /= sans%glyph_of(97) .and. sans%glyph_of(228) /= sans%glyph_of(97))
    call check("was die Schrift nicht hat, ist das Ersatzzeichen 0", sans%glyph_of(983000) == 0 .and. sans%glyph_of(-5) == 0)
    ! Bekannte Breiten dieser Schrift (wie Arial): Leerzeichen 569, A 1366, i 455, M 1706.
    call check("Vorschub von Leerzeichen, A, i und M", sans%advance_of(sans%glyph_of(32)) == 569 &
               .and. sans%advance_of(sans%glyph_of(65)) == 1366 .and. sans%advance_of(sans%glyph_of(105)) == 455 &
               .and. sans%advance_of(sans%glyph_of(77)) == 1706)
    call check("Unterschneidung: A und V rücken zusammen, H und H nicht", &
               sans%kerning(sans%glyph_of(65), sans%glyph_of(86)) < -50 .and. sans%kerning(sans%glyph_of(72), sans%glyph_of(72)) == 0)

    call sans%outline(sans%glyph_of(32), points, on_curve, ends)
    call check("das Leerzeichen hat keinen Umriss", size(ends) == 0 .and. size(on_curve) == 0)
    call sans%outline(sans%glyph_of(79), points, on_curve, ends)
    call check("das O hat zwei Züge und Bögen", size(ends) == 2 .and. any(.not. on_curve) .and. ends(2) == size(on_curve))
    call sans%outline(sans%glyph_of(97), points, on_curve, ends)
    plain_ends = size(ends)
    call sans%outline(sans%glyph_of(228), points, on_curve, ends)
    call check("das ä ist das a mit zwei Punkten darüber", size(ends) == plain_ends + 2 &
               .and. maxval(points(2, :)) > 1300.0_c_float)

    ! Das große I ist ein Rechteck: 1409 hoch, Balken von 191 bis 382. Bei 40 Bildpunkten je Geviert.
    scale = 40.0_c_float / 2048.0_c_float
    call sans%render(sans%glyph_of(73), scale, image, left, top)
    ink = sum(image)
    expected = 1409.0_c_float * 191.0_c_float * scale**2
    call check("das Bild des I hat die Fläche seines Rechtecks", abs(ink - expected) < 0.01_c_float * expected)
    call check("Deckung zwischen 0 und 1, voll in der Mitte, leer am Rand", minval(image) >= 0.0_c_float &
               .and. maxval(image) <= 1.0_c_float .and. maxval(image) > 0.999_c_float &
               .and. all(image(:, 1) == 0.0_c_float) .and. all(image(1, :) == 0.0_c_float) &
               .and. all(image(:, size(image, 2)) == 0.0_c_float) .and. all(image(size(image, 1), :) == 0.0_c_float))
    call check("das Bild sitzt, wo der Umriss liegt", left <= floor(191.0 * scale) .and. left >= floor(191.0 * scale) - 1 &
               .and. top >= ceiling(1409.0 * scale) .and. top <= ceiling(1409.0 * scale) + 1)
    ! Doppelte Größe, vierfache Fläche.
    call sans%render(sans%glyph_of(73), 2.0_c_float * scale, larger, left, top)
    call check("doppelt so groß gerechnet: die vierfache Fläche", abs(sum(larger) - 4.0_c_float * ink) < 0.02_c_float * 4.0_c_float * ink)

    ! Das O ist ein Ring: innen leer, links und rechts gleich viel Farbe.
    call sans%render(sans%glyph_of(79), 3.0_c_float * scale, image, left, top)
    column = size(image, 1) / 2
    call check("das O ist innen leer und am Ring gedeckt", image(column, size(image, 2) / 2) == 0.0_c_float &
               .and. maxval(image(column, :6)) > 0.99_c_float .and. maxval(image(:8, size(image, 2) / 2)) > 0.99_c_float)
    call check("und nahezu spiegelgleich", abs(sum(image(:column, :)) - sum(image(size(image, 1) - column + 1:, :))) &
               < 0.03_c_float * sum(image))
    call sans%render(sans%glyph_of(32), scale, image, left, top)
    call check("das Leerzeichen ergibt ein Bild ohne Ausdehnung", size(image) == 0)

    ! Kaputtes und Fremdes wird abgelehnt statt gelesen.
    junk = 7_c_int8_t
    call broken%load_bytes(junk, error)
    call check("Unsinn ist keine Schrift", .not. broken%ready .and. len(error) > 0)
    junk(1:4) = int([iachar("O"), iachar("T"), iachar("T"), iachar("O")], c_int8_t)
    call broken%load_bytes(junk, error)
    call check("PostScript-Umrisse werden beim Namen genannt", .not. broken%ready .and. index(error, "PostScript") > 0)
    call broken%load("assets/fonts/does_not_exist.ttf", error)
    call check("eine fehlende Datei auch", .not. broken%ready .and. len(error) > 0)

    ! Alte Schriftdateien: Zuordnungen in den Formaten 0 und 6 und Teile, die über Punktnummern sitzen. Geprüft an
    ! Kopien der Liberation Sans, deren Tabelle cmap ersetzt oder deren ä umgeschrieben ist.
    if (.not. read_binary_file(FONT, original)) error stop 1
    call check_old_maps()
    call check_anchored_parts()

    if (failures > 0) then
        print '(a, i0, a)', "truetype_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "truetype_check: alle Prüfungen bestanden"

contains

    ! Ersetzt die Zuordnung durch eine einzige in Format 0 (256 Zeichen, Nummern bis 255) oder 6 (ein Bereich) und
    ! vergleicht mit dem, was die Schrift selbst zuordnet.
    subroutine check_old_maps()
        type(font_file) :: old
        integer :: table(0:255), code, wide
        integer :: entry(128)

        ! Format 0 unter Unicode: alle 256 Zeichen, soweit ihre Nummer in ein Byte passt.
        do code = 0, 255
            table(code) = sans%glyph_of(code)
            if (table(code) > 255) table(code) = 0
        end do
        wide = 0
        do code = 255, 160, -1
            if (table(code) > 0) wide = code
        end do
        call replace_map(0, 3, 1, 0, table)
        call old%load_bytes(bytes, error)
        call check("cmap Format 0 unter Unicode wird gelesen", old%ready .and. wide > 0)
        if (old%ready) call check("und ordnet wie die Schrift zu, auch über 127", old%glyph_of(65) == sans%glyph_of(65) &
                                  .and. old%glyph_of(wide) == sans%glyph_of(wide) .and. old%glyph_of(256) == 0)
        ! Dasselbe als Mac Roman: Über 127 weichen Mac Roman und Unicode ab, deshalb gilt es nur für ASCII.
        call replace_map(0, 1, 0, 0, table)
        call old%load_bytes(bytes, error)
        call check("cmap Format 0 unter Mac Roman gilt nur für ASCII", old%ready)
        if (old%ready) call check("A wie in der Schrift, Zeichen über 127 fehlen", &
                                  old%glyph_of(65) == sans%glyph_of(65) .and. old%glyph_of(wide) == 0)
        ! Format 6: Latin Extended-A, U+0100 bis U+017F.
        do code = 1, 128
            entry(code) = sans%glyph_of(255 + code)
        end do
        call replace_map(6, 3, 1, 256, entry)
        call old%load_bytes(bytes, error)
        call check("cmap Format 6 wird gelesen", old%ready)
        if (old%ready) call check("und ordnet seinen Bereich zu wie die Schrift (č, ř, ž), nichts außerhalb", &
                                  old%glyph_of(269) == sans%glyph_of(269) .and. old%glyph_of(345) == sans%glyph_of(345) &
                                  .and. old%glyph_of(382) == sans%glyph_of(382) .and. sans%glyph_of(269) > 0 &
                                  .and. old%glyph_of(65) == 0 .and. old%glyph_of(384) == 0)
    end subroutine check_old_maps

    ! Hängt eine neue Tabelle cmap mit genau einer Zuordnung an eine Kopie der Schrift an und lässt das Verzeichnis
    ! darauf zeigen. first ist bei Format 6 das erste Zeichen.
    subroutine replace_map(format, platform, encoding, first, glyphs)
        integer, intent(in) :: format, platform, encoding, first, glyphs(:)

        integer :: at, length, i

        if (format == 0) then
            length = 6 + 256
        else
            length = 10 + 2 * size(glyphs)
        end if
        bytes = [original, [(0_c_int8_t, i = 1, 12 + length + 4)]]
        ! Tabellen beginnen auf einer durch vier teilbaren Stelle.
        at = 4 * ((size(original) + 3) / 4)
        call put32(directory_entry("cmap") + 8, at)
        call put32(directory_entry("cmap") + 12, 12 + length)
        call put16(at, 0)
        call put16(at + 2, 1)
        call put16(at + 4, platform)
        call put16(at + 6, encoding)
        call put32(at + 8, 12)
        at = at + 12
        call put16(at, format)
        call put16(at + 2, length)
        call put16(at + 4, 0)
        if (format == 0) then
            do i = 1, 256
                call put8(at + 5 + i, glyphs(i))
            end do
        else
            call put16(at + 6, first)
            call put16(at + 8, size(glyphs))
            do i = 1, size(glyphs)
                call put16(at + 8 + 2 * i, glyphs(i))
            end do
        end if
    end subroutine replace_map

    ! Das ä der Liberation Sans ist aus zwei Teilen zusammengesetzt, beide über einen Versatz. In einer Kopie sitzt
    ! der zweite Teil stattdessen so, dass einer seiner Punkte auf einem Punkt des ersten liegt.
    subroutine check_anchored_parts()
        type(font_file) :: changed
        real(c_float), allocatable :: before(:, :), first_part(:, :)
        integer :: glyf, loca, at, flags, child, parent_point, child_point, first_count, record, i
        integer, parameter :: WORDS = 1, OFFSETS = 2

        bytes = original
        glyf = u32(directory_entry("glyf") + 8)
        loca = u32(directory_entry("loca") + 8)
        call sans%outline(sans%glyph_of(228), before, on_curve, ends)
        ! Lange Lagen in loca (head sagt es; diese Schrift hat sie).
        at = glyf + u32(loca + 4 * sans%glyph_of(228))
        call check("das ä ist zusammengesetzt", s16(at) < 0)
        if (s16(at) >= 0) return
        ! Erster Teil: seine Zahl an Punkten; dann zum Eintrag des zweiten.
        at = at + 10
        flags = u16(at)
        child = u16(at + 2)
        call sans%outline(child, first_part, on_curve, ends)
        first_count = size(first_part, 2)
        at = at + 4 + merge(4, 2, iand(flags, WORDS) /= 0)
        if (iand(flags, 8) /= 0) at = at + 2
        if (iand(flags, 64) /= 0) at = at + 4
        if (iand(flags, 128) /= 0) at = at + 8
        record = at
        flags = u16(record)
        parent_point = 3
        child_point = 1
        call put16(record, iand(flags, not(OFFSETS)))
        if (iand(flags, WORDS) /= 0) then
            call put16(record + 4, parent_point)
            call put16(record + 6, child_point)
        else
            call put8(record + 4, parent_point)
            call put8(record + 5, child_point)
        end if
        call changed%load_bytes(bytes, error)
        call changed%outline(changed%glyph_of(228), points, on_curve, ends)
        call check("Teil über Punktnummern: so viele Punkte wie vorher", size(points, 2) == size(before, 2))
        if (size(points, 2) /= size(before, 2)) return
        call check("der erste Teil bleibt, wo er war", all(points(:, :first_count) == before(:, :first_count)))
        call check("der Punkt des zweiten Teils liegt auf dem des ersten", &
                   all(abs(points(:, first_count + child_point + 1) - points(:, parent_point + 1)) < 1.0e-3_c_float))
        call check("und der zweite Teil ist nur verschoben", all([(all(abs(points(:, i) - before(:, i) &
                   - (points(:, first_count + 1) - before(:, first_count + 1))) < 1.0e-3_c_float), &
                   i = first_count + 1, size(points, 2))]))
        ! Eine Punktnummer, die es nicht gibt, lässt den Teil ohne Verschiebung.
        if (iand(flags, WORDS) /= 0) then
            call put16(record + 4, 999)
        else
            call put8(record + 4, 250)
        end if
        call changed%load_bytes(bytes, error)
        call changed%outline(changed%glyph_of(228), points, on_curve, ends)
        call check("eine fehlende Punktnummer verschiebt nichts", size(points, 2) == size(before, 2))
    end subroutine check_anchored_parts

    ! Lage des Eintrags für tag im Verzeichnis der Tabellen von bytes.
    integer function directory_entry(tag)
        character(len=4), intent(in) :: tag

        integer :: i

        directory_entry = -1
        do i = 0, u16(4) - 1
            if (transfer(bytes(13 + 16 * i:16 + 16 * i), tag) == tag) directory_entry = 12 + 16 * i
        end do
    end function directory_entry

    integer function u16(at)
        integer, intent(in) :: at

        u16 = 256 * iand(int(bytes(at + 1)), 255) + iand(int(bytes(at + 2)), 255)
    end function u16

    integer function s16(at)
        integer, intent(in) :: at

        s16 = u16(at)
        if (s16 >= 32768) s16 = s16 - 65536
    end function s16

    integer function u32(at)
        integer, intent(in) :: at

        u32 = ior(shiftl(u16(at), 16), u16(at + 2))
    end function u32

    subroutine put8(at, value)
        integer, intent(in) :: at, value

        bytes(at + 1) = int(merge(iand(value, 255) - 256, iand(value, 255), iand(value, 255) > 127), c_int8_t)
    end subroutine put8

    subroutine put16(at, value)
        integer, intent(in) :: at, value

        call put8(at, shiftr(value, 8))
        call put8(at + 1, value)
    end subroutine put16

    subroutine put32(at, value)
        integer, intent(in) :: at, value

        call put16(at, shiftr(value, 16))
        call put16(at + 2, value)
    end subroutine put32

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program truetype_check
