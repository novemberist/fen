! Area: gui
! Modultest für Text und font_atlas: Umwandlung von UTF-8, Anordnung der Zeichen in der eingebauten Schrift und in einer
! TrueType-Schrift (auch über Latin-1 hinaus) als Exemplare der Zeichenliste (emit_text in ui_shapes.f90) und das Packen
! der Zeichen in einen Atlas (ohne GPU).
program text_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_loc, c_ptr
    use :: font_atlas, only: bake_face
    use :: text_overlay, only: face_width, glyph_index, type_face, utf8_to_codes, utf8_to_latin1
    use :: truetype, only: font_file
    use :: ui_shapes, only: ui_batch, ui_pen, emit_text, AT_GEOMETRY, AT_SOURCE, AT_FILL
    implicit none

    integer, parameter :: REPLACEMENT = 65533
    type(type_face) :: none(0)
    type(ui_batch) :: batch
    integer, target :: fake_texture
    type(c_ptr) :: font_texture
    integer :: failures

    failures = 0
    font_texture = c_loc(fake_texture)

    call check("UTF-8: ASCII und Latin-1", all(utf8_to_codes("Aä ß") == [65, 228, 32, 223]))
    call check("UTF-8: Tschechisch (zwei Bytes über Latin-1)", all(utf8_to_codes("Příliš") == [80, 345, 237, 108, 105, 353]))
    call check("UTF-8: drei und vier Bytes", all(utf8_to_codes("€" // achar(240) // achar(159) // achar(152) // achar(128)) &
               == [8364, 128512]))
    call check("UTF-8: einzelnes Folgebyte wird zum Ersatzzeichen", all(utf8_to_codes("a" // achar(128) // "b") &
               == [97, REPLACEMENT, 98]))
    call check("UTF-8: zu lang kodiert (C0 AF) ist ungültig, je Byte ein Ersatzzeichen", &
               all(utf8_to_codes(achar(192) // achar(175)) == [REPLACEMENT, REPLACEMENT]))
    call check("UTF-8: Ersatzwerte (ED A0 80) sind ungültig", &
               all(utf8_to_codes(achar(237) // achar(160) // achar(128)) == [REPLACEMENT, REPLACEMENT, REPLACEMENT]))
    call check("UTF-8: über U+10FFFF (F4 90 80 80) ist ungültig", &
               all(utf8_to_codes(achar(244) // achar(144) // achar(128) // achar(128) // "x") == &
                   [REPLACEMENT, REPLACEMENT, REPLACEMENT, REPLACEMENT, 120]))
    call check("UTF-8: abgebrochene Folge wird ein Ersatzzeichen, das nächste Zeichen bleibt", &
               all(utf8_to_codes(achar(226) // achar(130) // "z") == [REPLACEMENT, 122]))
    call check("UTF-8: abgeschnitten am Ende", all(utf8_to_codes("a" // achar(197)) == [97, REPLACEMENT]))
    call check("UTF-8: leerer Text", size(utf8_to_codes("")) == 0)

    call check("ASCII bleibt", all(utf8_to_latin1("Az 09") == [65, 122, 32, 48, 57]))
    call check("Umlaute und ß werden ein Zeichen", all(utf8_to_latin1("Größe") == [71, 114, 246, 223, 101]))
    call check("Großbuchstaben mit Umlaut", all(utf8_to_latin1("ÄÖÜ") == [196, 214, 220]))
    call check("Zeichen aus dem Bereich 0xC2 (Grad, Paragraph)", all(utf8_to_latin1("°§") == [176, 167]))
    call check("Zeichen außerhalb von Latin-1 werden ein Fragezeichen", all(utf8_to_latin1("a€b") == [97, 63, 98]))
    call check("vier Bytes lange Zeichen werden ein Fragezeichen", all(utf8_to_latin1("x" // achar(240) // achar(159) &
               // achar(152) // achar(128) // "y") == [120, 63, 121]))
    call check("leerer Text", size(utf8_to_latin1("")) == 0)
    call check("abgeschnittenes Zeichen am Ende", all(utf8_to_latin1("a" // achar(195)) == [97, 63]))

    call place(none, 0, "AB", 100.0, 50.0, 40.0)
    call check("zwei Zeichen ergeben zwei Exemplare", batch%count == 2)
    call check("erstes Zeichen beginnt links oben", close_to(batch%data(AT_GEOMETRY:AT_GEOMETRY + 1, 1), [100.0, 50.0]))
    call check("ein Zeichen ist halb so breit wie hoch", &
               close_to(batch%data(AT_GEOMETRY + 2:AT_GEOMETRY + 3, 1), [120.0, 90.0]))
    call check("zweites Zeichen schließt an", close_to(batch%data(AT_GEOMETRY:AT_GEOMETRY + 1, 2), [120.0, 50.0]))
    call check("A liegt in Spalte 1, Zeile 2 des Atlas", close_to(batch%data(AT_SOURCE:AT_SOURCE + 1, 1), &
                                                                   [1.0 / 16.0, 2.0 / 14.0]))
    call check("rechte untere Ecke der Zelle", close_to(batch%data(AT_SOURCE + 2:AT_SOURCE + 3, 1), [2.0 / 16.0, 3.0 / 14.0]))
    call check("Farbe an jedem Zeichen", all(batch%data(AT_FILL:AT_FILL + 3, :batch%count) == 1.0_c_float))

    call place(none, 0, "A B", 0.0, 0.0, 40.0)
    call check("Leerzeichen rückt vor, ohne Exemplar", batch%count == 2 .and. &
               close_to(batch%data(AT_GEOMETRY:AT_GEOMETRY + 1, 2), [40.0, 0.0]))

    call place(none, 0, "A" // achar(10) // "B", 10.0, 0.0, 40.0)
    call check("Zeilenumbruch: zurück an den linken Rand, eine Zeile tiefer", &
               close_to(batch%data(AT_GEOMETRY:AT_GEOMETRY + 1, 2), [10.0, 40.0]))

    call place(none, 0, achar(7), 0.0, 0.0, 40.0)
    call check("Steuerzeichen erscheint als Fragezeichen", batch%count == 1 .and. &
               close_to(batch%data(AT_SOURCE:AT_SOURCE + 1, 1), [15.0 / 16.0, 1.0 / 14.0]))

    call check_face()

    if (failures > 0) then
        print '(a, i0, a)', "text_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "text_check: alle Prüfungen bestanden"

contains

    ! Eine TrueType-Schrift über Latin-1 hinaus: Atlas, Maße und Anordnung gegen die Maße der Schrift selbst.
    subroutine check_face()
        character(len=*), parameter :: CZECH = "Příliš žluťoučký kůň"
        integer, parameter :: ROW_HEIGHT = 32
        type(font_file) :: sans
        type(type_face) :: face, latin
        character(len=:), allocatable :: error
        integer(c_int8_t), allocatable :: pixels(:, :, :)
        integer, allocatable :: codes(:)
        type(type_face) :: faces(1)
        real(c_float) :: scale, expected, line
        integer :: i, j, glyph, before, ink_count, box(4), other(4), width, height, overlaps, unclean, missing
        logical :: has_ink

        call sans%load("assets/fonts/LiberationSans-Regular.ttf", error)
        if (.not. sans%ready) then
            call check("Testschrift lesbar", .false.)
            return
        end if
        call bake_face(sans, ROW_HEIGHT, pixels, face)
        width = size(pixels, 2)
        height = size(pixels, 3)
        line = real(sans%ascent - sans%descent, c_float)

        ! Die Vorgabe: Latin-1, Latin Extended-A, Satzzeichen, Euro. Jedes Zeichen, das die Schrift hat, ist da.
        missing = 0
        do i = 32, 126
            if (glyph_index(face, i) == 0) missing = missing + 1
        end do
        do i = 160, 383
            if (sans%glyph_of(i) > 0 .and. glyph_index(face, i) == 0) missing = missing + 1
        end do
        do i = 8208, 8240
            if (sans%glyph_of(i) > 0 .and. glyph_index(face, i) == 0) missing = missing + 1
        end do
        if (glyph_index(face, 8364) == 0) missing = missing + 1
        call check("jedes verlangte Zeichen, das die Schrift hat, ist in der Schrift", missing == 0)
        call check("die Zeichen sind sortiert", all(face%codes(2:) > face%codes(:size(face%codes) - 1)))
        call check("Steuerzeichen und Fremdes fehlen", glyph_index(face, 7) == 0 .and. glyph_index(face, 140) == 0 &
                   .and. glyph_index(face, 20013) == 0)

        ! Ausschnitte im Atlas: in den Grenzen, ohne Überlappung, mit leerem Rand, und Farbe darin, wo das Zeichen
        ! einen Umriss hat.
        overlaps = 0
        unclean = 0
        ink_count = 0
        do i = 1, size(face%codes)
            if (face%glyphs(i)%extent(1) <= 0.0_c_float) cycle
            box = pixel_box(face%glyphs(i)%uv, width, height)
            if (box(1) < 2 .or. box(2) < 2 .or. box(3) > width - 2 .or. box(4) > height - 2) unclean = unclean + 1
            if (any(pixels(4, max(box(1), 1):min(box(3) + 1, width), max(box(2), 1)) /= 0) &
                .or. any(pixels(4, max(box(1), 1):min(box(3) + 1, width), min(box(4) + 1, height)) /= 0) &
                .or. any(pixels(4, max(box(1), 1), max(box(2), 1):min(box(4) + 1, height)) /= 0) &
                .or. any(pixels(4, min(box(3) + 1, width), max(box(2), 1):min(box(4) + 1, height)) /= 0)) unclean = unclean + 1
            has_ink = any(pixels(4, box(1) + 1:box(3), box(2) + 1:box(4)) /= 0)
            if (has_ink) ink_count = ink_count + 1
            do j = i + 1, size(face%codes)
                if (face%glyphs(j)%extent(1) <= 0.0_c_float) cycle
                other = pixel_box(face%glyphs(j)%uv, width, height)
                if (box(1) < other(3) .and. other(1) < box(3) .and. box(2) < other(4) .and. other(2) < box(4)) &
                    overlaps = overlaps + 1
            end do
        end do
        call check("keine zwei Ausschnitte im Atlas überlappen", overlaps == 0)
        call check("der Rand um jedes Zeichen ist leer", unclean == 0)
        call check("jedes Zeichen mit Ausschnitt hat Farbe darin", ink_count == count_boxes(face))

        ! Breite eines tschechischen Satzes: Summe der Vorschübe und Unterschneidungen der Schrift.
        codes = utf8_to_codes(CZECH)
        scale = 40.0_c_float
        expected = 0.0_c_float
        before = -1
        do i = 1, size(codes)
            glyph = sans%glyph_of(codes(i))
            if (before >= 0) expected = expected + real(sans%kerning(before, glyph), c_float)
            expected = expected + real(sans%advance_of(glyph), c_float)
            before = glyph
        end do
        expected = expected * scale / line
        call check("Breite von „" // CZECH // "“ nach den Maßen der Schrift", &
                   abs(face_width(face, codes, scale) - expected) < 1.0e-3_c_float * expected)
        ! Exemplare: eines je Zeichen mit Bild (ohne die zwei Leerzeichen), ř aus seinem eigenen Ausschnitt.
        faces(1) = face
        call place(faces, 1, CZECH, 10.0, 20.0, scale)
        call check("tschechischer Satz: ein Exemplar je Zeichen mit Bild", batch%count == size(codes) - 2)
        associate (r_box => face%glyphs(glyph_index(face, 345)))
            call check("ř wird aus seinem Ausschnitt gezeichnet, nicht als Fragezeichen", &
                       close_to(batch%data(AT_SOURCE:AT_SOURCE + 1, 2), [r_box%uv(1), r_box%uv(2)]) &
                       .and. close_to(batch%data(AT_GEOMETRY:AT_GEOMETRY + 1, 2), &
                                      [10.0_c_float + scale * face%glyphs(glyph_index(face, 80))%advance &
                                       + scale * r_box%offset(1), 20.0_c_float + scale * r_box%offset(2)]))
        end associate

        ! Was die Schrift nicht hat (ein chinesisches Zeichen) und ungültiges UTF-8: das Ersatzzeichen der Schrift,
        ! sonst das Fragezeichen, mit dessen Breite.
        codes = utf8_to_codes("中" // achar(128))
        call place(faces, 1, "中" // achar(128), 0.0, 0.0, scale)
        i = glyph_index(face, REPLACEMENT)
        if (i == 0) i = glyph_index(face, 63)
        call check("fehlende und ungültige Zeichen erscheinen als Ersatzzeichen", batch%count == 2 &
                   .and. close_to(batch%data(AT_SOURCE:AT_SOURCE + 1, 1), face%glyphs(i)%uv(1:2)) &
                   .and. close_to(batch%data(AT_SOURCE:AT_SOURCE + 1, 2), face%glyphs(i)%uv(1:2)))
        call check("und rücken um dessen Breite vor", &
                   abs(face_width(face, codes, scale) - 2.0_c_float * scale * face%glyphs(i)%advance) < 1.0e-4_c_float)

        ! Unterschneidung als Liste der Paare: AV rückt zusammen wie in der Schrift, Ťa auch über Latin-1 hinaus.
        call check("Unterschneidung AV wie in der Schrift", abs(face_width(face, [65, 86], 1.0_c_float) &
                   - real(sans%advance_of(sans%glyph_of(65)) + sans%advance_of(sans%glyph_of(86)) &
                          + sans%kerning(sans%glyph_of(65), sans%glyph_of(86)), c_float) / line) < 1.0e-5_c_float &
                   .and. sans%kerning(sans%glyph_of(65), sans%glyph_of(86)) < 0)
        call check("Paare stehen sortiert und einmal", allocated(face%kern_pairs))
        if (allocated(face%kern_pairs)) call check("Paare stehen sortiert und einmal (Reihenfolge)", &
                                                   all(face%kern_pairs(2:) > face%kern_pairs(:size(face%kern_pairs) - 1)))

        ! Mit eigenen Bereichen: nur ASCII.
        call bake_face(sans, ROW_HEIGHT, pixels, latin, reshape([32, 126], [2, 1]))
        call check("eigene Bereiche: nur, was verlangt ist", glyph_index(latin, 65) > 0 .and. glyph_index(latin, 228) == 0 &
                   .and. size(latin%codes) == 95)
    end subroutine check_face

    ! Setzt text wie ein Kasten (Schrift font aus faces, 0 die eingebaute, weiß) bei (x, y) in Zeilenhöhe size neu in
    ! batch.
    subroutine place(faces, font, text, x, y, size)
        type(type_face), intent(in) :: faces(:)
        integer, intent(in) :: font
        character(len=*), intent(in) :: text
        real, intent(in) :: x, y, size

        type(ui_pen) :: pen

        pen%font = font
        pen%size = real(size, c_float)
        pen%color = 1.0_c_float
        call batch%reset()
        call emit_text(batch, pen, faces, font_texture, real(x, c_float), real(y, c_float), text)
    end subroutine place

    ! Ausschnitt in Bildpunkten: erste Spalte und Zeile davor (ab 0), letzte Spalte und Zeile.
    pure function pixel_box(uv, width, height) result(box)
        real(c_float), intent(in) :: uv(4)
        integer, intent(in) :: width, height
        integer :: box(4)

        box = nint(uv * real([width, height, width, height], c_float))
    end function pixel_box

    ! Zahl der Zeichen mit einem Ausschnitt im Atlas.
    pure function count_boxes(face) result(n)
        type(type_face), intent(in) :: face
        integer :: n, i

        ! count ist im Programm eine Variable und verdeckt die gleichnamige Funktion.
        n = 0
        do i = 1, size(face%glyphs)
            if (face%glyphs(i)%extent(1) > 0.0_c_float) n = n + 1
        end do
    end function count_boxes

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-4_c_float
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program text_check
