! Area: render
! Modultest für den Welttext (src/scene/world_texts.f90): Setzen eines Texts in Zeilenhöhen mit Anker und mehreren
! Zeilen gegen die Maße der SDF-Seite (Breite wie face_width, Unterschneidung, Zeilenabstand, Ausschnitte der Seite),
! Kürzen bei vollem Feld, und die Achsen je Art (fest, zur Kamera, aufrecht, an einer Entity mit Drehung und Größe).
! Ohne GPU.
program world_text_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: sdf_pages, only: sdf_page, sdf_page_load, sdf_page_ensure
    use :: type_faces, only: utf8_to_codes, face_width, glyph_index, kerning_of
    use :: world_texts, only: layout_world_glyphs, orient_world_text, turn_axes, WORLD_GLYPH_FLOATS, &
        WORLD_TEXT_FIXED, WORLD_TEXT_FACE, WORLD_TEXT_UPRIGHT
    implicit none

    real(c_float), parameter :: TINY = 1.0e-5_c_float
    type(sdf_page) :: page
    character(len=:), allocatable :: error
    integer :: failures = 0, checks = 0
    logical :: changed

    call sdf_page_load(page, "assets/fonts/AdwaitaSans-Regular.ttf", error)
    call check("Schrift geladen", len(error) == 0)
    call sdf_page_ensure(page, "AVag Hx" // achar(10) // "Zweite", changed)
    call check("Zeichen in der Seite", changed)
    call layout_checks()
    call axis_checks()

    if (failures == 0) then
        print '(a, i0, a)', "world_text_check: alle Prüfungen bestanden (", checks, ")"
    else
        print '(a, i0, a)', "world_text_check: ", failures, " Fehler"
        error stop 1
    end if

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    subroutine layout_checks()
        real(c_float) :: glyphs(WORLD_GLYPH_FLOATS, 64), small(WORLD_GLYPH_FLOATS, 2), width, height, line_width
        integer :: count, at
        integer, allocatable :: codes(:)
        logical :: cut

        ! Eine Zeile, Anker links oben: Oberkante bei 0, alles darunter; Breite wie face_width.
        codes = utf8_to_codes("AVag")
        call layout_world_glyphs(page%face, codes, [0.0_c_float, 0.0_c_float], glyphs, count, width, height, cut)
        call check("vier Zeichen gesetzt", count == 4 .and. .not. cut)
        call check("Breite wie face_width", abs(width - face_width(page%face, codes, 1.0_c_float)) < TINY)
        call check("eine Zeile ist eine Zeilenhöhe hoch", abs(height - 1.0_c_float) < TINY)
        call check("Oberkante am Anker", maxval(glyphs(4, :count)) <= TINY)
        call check("nichts unter der Zeile samt Luft", minval(glyphs(2, :count)) > -1.5_c_float)
        call check("Rechtecke nicht leer", all(glyphs(3, :count) > glyphs(1, :count)) .and. &
                                           all(glyphs(4, :count) > glyphs(2, :count)))
        at = glyph_index(page%face, iachar("A"))
        call check("Ausschnitt des ersten Zeichens aus der Seite", all(abs(glyphs(5:8, 1) - page%face%glyphs(at)%uv) < TINY))
        ! Unterschneidung „AV“: das V steht um den Kernwert näher als ohne.
        call check("A und V mit Unterschneidung", abs(glyphs(1, 2) - glyphs(1, 1) - (page%face%glyphs(at)%advance &
                   + kerning_of(page%face, iachar("A"), iachar("V")) &
                   + page%face%glyphs(glyph_index(page%face, iachar("V")))%offset(1) - page%face%glyphs(at)%offset(1))) &
                   < TINY)

        ! Anker Mitte: der Block liegt mittig um den Ort.
        line_width = width
        call layout_world_glyphs(page%face, codes, [0.5_c_float, 0.5_c_float], glyphs, count, width, height, cut)
        call check("Mitte: um die halbe Breite verschoben", abs(glyphs(1, 1) - (page%face%glyphs(at)%offset(1) &
                                                                                 - 0.5_c_float * line_width)) < TINY)
        call check("Mitte: Oberkante bei einer halben Zeile", maxval(glyphs(4, :count)) <= 0.5_c_float + TINY)

        ! Zwei Zeilen, rechtsbündig: Höhe face%line + 1, jede Zeile endet bei 0.
        codes = utf8_to_codes("Hx" // achar(10) // "Zweite")
        call layout_world_glyphs(page%face, codes, [1.0_c_float, 1.0_c_float], glyphs, count, width, height, cut)
        call check("acht Zeichen in zwei Zeilen", count == 8)
        call check("Höhe zweier Zeilen", abs(height - (page%face%line + 1.0_c_float)) < TINY)
        call check("Unterkante am Anker", minval(glyphs(2, :count)) > -0.5_c_float .and. maxval(glyphs(4, :count)) > 1.0_c_float)
        call check("zweite Zeile tiefer um den Zeilenabstand", &
                   abs((glyphs(4, 1) - glyphs(4, 3)) - (page%face%glyphs(glyph_index(page%face, iachar("H")))%offset(2) &
                       - page%face%glyphs(glyph_index(page%face, iachar("Z")))%offset(2) + page%face%line)) < 1.0e-4_c_float)
        call check("rechtsbündig: beide Zeilen enden nahe 0", maxval(glyphs(3, 1:2)) < 0.2_c_float .and. &
                   maxval(glyphs(3, 3:8)) < 0.2_c_float .and. maxval(glyphs(3, 3:8)) > -0.2_c_float)

        ! Leerzeichen rücken nur vor; volles Feld wird gemeldet.
        codes = utf8_to_codes("   ")
        call layout_world_glyphs(page%face, codes, [0.5_c_float, 0.5_c_float], glyphs, count, width, height, cut)
        call check("nur Leerzeichen: nichts zu zeichnen, aber Breite", count == 0 .and. width > 0.0_c_float)
        codes = utf8_to_codes("AVag")
        call layout_world_glyphs(page%face, codes, [0.5_c_float, 0.5_c_float], small, count, width, height, cut)
        call check("volles Feld: gekürzt und gemeldet", count == 2 .and. cut)
    end subroutine layout_checks

    subroutine axis_checks()
        real(c_float) :: origin(3), right(3), up(3), carrier(4, 4), forward(3), eye(3), r(3), u(3)

        carrier = 0.0_c_float
        eye = [0.0_c_float, 0.0_c_float, 5.0_c_float]
        forward = [0.0_c_float, 0.0_c_float, -1.0_c_float]
        call orient_world_text(WORLD_TEXT_FIXED, [1.0_c_float, 2.0_c_float, 3.0_c_float], [0.0_c_float, 0.0_c_float, &
                               0.0_c_float], .false., carrier, eye, forward, 2.0_c_float, origin, right, up)
        call check("fest ohne Drehung: Ort", all(abs(origin - [1.0, 2.0, 3.0]) < TINY))
        call check("fest ohne Drehung: Achsen x und y mal Größe", all(abs(right - [2.0, 0.0, 0.0]) < TINY) .and. &
                   all(abs(up - [0.0, 2.0, 0.0]) < TINY))
        ! Viertel um y: Vorderseite zeigt nach +x, rechts nach -z.
        call orient_world_text(WORLD_TEXT_FIXED, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, &
                               2.0_c_float * atan(1.0_c_float), 0.0_c_float], .false., carrier, eye, forward, 1.0_c_float, &
                               origin, right, up)
        call check("fest, Viertel um y: rechts nach -z", all(abs(right - [0.0, 0.0, -1.0]) < TINY))
        call turn_axes([0.3_c_float, -1.1_c_float, 0.7_c_float], r, u)
        call check("Drehung: Achsen senkrecht und Länge 1", abs(dot_product(r, u)) < TINY .and. &
                   abs(norm2(r) - 1.0_c_float) < TINY .and. abs(norm2(u) - 1.0_c_float) < TINY)

        ! Zur Kamera: parallel zum Bild, aufrecht.
        forward = [0.6_c_float, -0.48_c_float, -0.64_c_float]
        forward = forward / norm2(forward)
        call orient_world_text(WORLD_TEXT_FACE, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.5_c_float, 0.5_c_float, &
                               0.5_c_float], .false., carrier, eye, forward, 1.0_c_float, origin, right, up)
        call check("zur Kamera: senkrecht zum Blick", abs(dot_product(right, forward)) < TINY .and. &
                   abs(dot_product(up, forward)) < TINY)
        call check("zur Kamera: rechts waagerecht, oben zeigt nach oben", abs(right(2)) < TINY .and. up(2) > 0.0_c_float)
        call check("zur Kamera: rechts ist rechts im Bild", right(1) * (-forward(3)) + right(3) * forward(1) > 0.0_c_float)

        ! Aufrecht: oben ist y, die Vorderseite zeigt zur Kamera.
        eye = [3.0_c_float, 7.0_c_float, 0.0_c_float]
        call orient_world_text(WORLD_TEXT_UPRIGHT, [0.0_c_float, 1.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, &
                               0.0_c_float], .false., carrier, eye, forward, 0.5_c_float, origin, right, up)
        call check("aufrecht: oben ist y", all(abs(up - [0.0, 0.5, 0.0]) < TINY))
        call check("aufrecht: Vorderseite zur Kamera", abs(norm2(right) - 0.5_c_float) < TINY .and. &
                   abs(right(1)) < TINY .and. right(3) < 0.0_c_float)

        ! An einer Entity: Ort folgt Lage, Drehung und Größe, Achsen nur der Drehung.
        carrier = 0.0_c_float
        carrier(1:3, 1) = [0.0, 0.0, -2.0]
        carrier(1:3, 2) = [0.0, 2.0, 0.0]
        carrier(1:3, 3) = [2.0, 0.0, 0.0]
        carrier(:, 4) = [10.0, 0.0, 0.0, 1.0]
        call orient_world_text(WORLD_TEXT_FIXED, [1.0_c_float, 1.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, &
                               0.0_c_float], .true., carrier, eye, forward, 1.0_c_float, origin, right, up)
        call check("Träger: Ort im Raum der Entity", all(abs(origin - [10.0, 2.0, -2.0]) < TINY))
        call check("Träger: Achsen gedreht, nicht gestreckt", all(abs(right - [0.0, 0.0, -1.0]) < TINY) .and. &
                   all(abs(up - [0.0, 1.0, 0.0]) < TINY))
        call orient_world_text(WORLD_TEXT_UPRIGHT, [0.0_c_float, 1.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, &
                               0.0_c_float], .true., carrier, eye, forward, 1.0_c_float, origin, right, up)
        call check("Träger, aufrecht: Ort folgt, oben bleibt y", all(abs(origin - [10.0, 2.0, 0.0]) < TINY) .and. &
                   all(abs(up - [0.0, 1.0, 0.0]) < TINY))
    end subroutine axis_checks

end program world_text_check
