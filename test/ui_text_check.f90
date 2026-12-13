! Area: gui
! Lage der Schreibmarke (caret_x) und Byteposition zu einem Punkt (index_at) aus dem Textlayout. Rechnet mit der
! eingebauten Schrift (Schrift 0): ein Zeichen ist halb so breit wie die Zeile hoch, hier 10 zu 20 Einheiten.
program ui_text_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: type_faces, only: type_face
    use :: ui_layout_data, only: layout_text
    use :: ui_text_layout, only: text_fit, text_caret_position, text_index_at, text_line_rects
    implicit none

    integer :: checks = 0, failures = 0
    type(type_face) :: none(0)
    real(c_float), parameter :: SCALE = 20.0_c_float, CHAR_WIDTH = 10.0_c_float, LINE = 20.0_c_float
    real(c_float), parameter :: TOLERANCE = 1e-3_c_float

    call ascii_without_wrap()
    call umlauts()
    call four_byte_character()
    call nearest_boundary()
    call wrapped_line()
    call leading_spaces()
    call explicit_lines()
    call trailing_spaces()
    call selection_rectangles()

    if (failures == 0) then
        write (*, '(a)') "ui_text_check: alle Prüfungen bestanden"
        write (*, '(a,i0)') "  Prüfungen: ", checks
    else
        write (*, '(a,i0,a,i0)') "ui_text_check: ", failures, " von ", checks, " Prüfungen gescheitert"
        error stop 1
    end if

contains

    subroutine close(label, actual, wanted)
        character(len=*), intent(in) :: label
        real(c_float), intent(in) :: actual, wanted
        call expect(label, abs(actual - wanted) <= TOLERANCE, actual, wanted)
    end subroutine

    subroutine expect(label, condition, actual, wanted)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition
        real(c_float), intent(in) :: actual, wanted
        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            write (*, '(3a,f0.3,a,f0.3,a)') "FEHLER: ", label, ": ", actual, " statt ", wanted, ""
        end if
    end subroutine

    subroutine fit(cache, source, width, wrap)
        type(layout_text), intent(inout) :: cache
        character(len=*), intent(in) :: source
        real(c_float), intent(in) :: width
        logical, intent(in) :: wrap
        real(c_float) :: height
        cache%source = source
        cache%dirty = .true.
        call text_fit(cache, 0, SCALE, none, width, wrap, height)
    end subroutine

    subroutine caret(cache, index, x, top, height, label)
        type(layout_text), intent(inout) :: cache
        integer, intent(in) :: index
        real(c_float), intent(out) :: x, top, height
        character(len=*), intent(in) :: label
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .false., index, x, top, height)
        if (abs(height - LINE) > TOLERANCE) then
            failures = failures + 1
            checks = checks + 1
            write (*, '(2a,f0.3)') "FEHLER: Zeilenhöhe in ", label, height
        end if
    end subroutine

    subroutine ascii_without_wrap()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        call fit(cache, "abc", 1000.0_c_float, .false.)
        call caret(cache, 0, x, top, height, "ascii")
        call close("ASCII Anfang", x, 0.0_c_float)
        call close("ASCII erste Zeile", top, 0.0_c_float)
        call caret(cache, 2, x, top, height, "ascii")
        call close("ASCII zwei Zeichen", x, 2 * CHAR_WIDTH)
        call caret(cache, 3, x, top, height, "ascii")
        call close("ASCII Ende", x, 3 * CHAR_WIDTH)
    end subroutine

    subroutine umlauts()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        ! "grün": g, r, ü (zwei Bytes), n
        call fit(cache, "grün", 1000.0_c_float, .false.)
        call caret(cache, 2, x, top, height, "Umlaut")
        call close("Umlaut davor", x, 2 * CHAR_WIDTH)
        call caret(cache, 4, x, top, height, "Umlaut")
        call close("Umlaut danach", x, 3 * CHAR_WIDTH)
        call caret(cache, 6, x, top, height, "Umlaut")
        call close("Umlaut Textende", x, 4 * CHAR_WIDTH)
        ! Mitten im Umlaut bleibt die Marke davor stehen.
        call caret(cache, 3, x, top, height, "Umlaut")
        call close("Marke nie im Folgebyte", x, 2 * CHAR_WIDTH)
        call close("Punkt im Umlaut", real(text_index_at(cache, 0, SCALE, none, 1000.0_c_float, .false., &
                                                          CHAR_WIDTH, 5.0_c_float), c_float), 1.0_c_float)
    end subroutine

    subroutine four_byte_character()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        ! "a😀b": a, ein Zeichen mit vier Bytes, b
        call fit(cache, "a" // achar(240) // achar(159) // achar(152) // achar(128) // "b", 1000.0_c_float, .false.)
        call caret(cache, 1, x, top, height, "Vierbytes")
        call close("Vierbytes davor", x, CHAR_WIDTH)
        call caret(cache, 5, x, top, height, "Vierbytes")
        call close("Vierbytes danach", x, 2 * CHAR_WIDTH)
        call caret(cache, 6, x, top, height, "Vierbytes")
        call close("Vierbytes Ende", x, 3 * CHAR_WIDTH)
        call caret(cache, 3, x, top, height, "Vierbytes")
        call close("Marke nie im Vierbytezeichen", x, CHAR_WIDTH)
    end subroutine

    subroutine nearest_boundary()
        type(layout_text) :: cache
        call fit(cache, "abc", 1000.0_c_float, .false.)
        ! Gleichstand nimmt die frühere Grenze.
        call expect("Gleichstand nimmt die frühere Grenze", &
                    text_index_at(cache, 0, SCALE, none, 1000.0_c_float, .false., 1.5_c_float * CHAR_WIDTH, &
                                  5.0_c_float) == 1, 0.0_c_float, 0.0_c_float)
        call fit(cache, "grün", 1000.0_c_float, .false.)
        call expect("Punkt hinter dem Umlaut", &
                    text_index_at(cache, 0, SCALE, none, 1000.0_c_float, .false., 3.5_c_float * CHAR_WIDTH, &
                                  5.0_c_float) == 4, 0.0_c_float, 0.0_c_float)
        call expect("Punkt unter der Zeile bleibt in ihr", &
                    text_index_at(cache, 0, SCALE, none, 1000.0_c_float, .false., 9.0_c_float, 100.0_c_float) > 0, &
                    0.0_c_float, 0.0_c_float)
    end subroutine

    subroutine wrapped_line()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        call fit(cache, "aaa bbb ccc", 70.0_c_float, .true.)
        if (cache%shown /= "aaa bbb" // new_line('a') // "ccc") then
            checks = checks + 1
            failures = failures + 1
            write (*, '(2a)') "FEHLER: Umbruch ergibt ", cache%shown
        end if
        ! Quelle "aaa bbb ccc": Position 8 steht vor dem dritten Wort (nach dem Leerzeichen).
        call text_caret_position(cache, 0, SCALE, none, 70.0_c_float, .true., 8, x, top, height)
        call close("Marke nach dem Umbruch bei x", x, 0.0_c_float)
        call close("Marke nach dem Umbruch in Zeile zwei", top, LINE)
        call text_caret_position(cache, 0, SCALE, none, 70.0_c_float, .true., 5, x, top, height)
        call close("Marke vor dem Umbruch bei x", x, 5 * CHAR_WIDTH)
        call close("Marke vor dem Umbruch in Zeile eins", top, 0.0_c_float)
        call expect("Punkt in der zweiten Zeile", &
                    text_index_at(cache, 0, SCALE, none, 70.0_c_float, .true., 1.5_c_float * CHAR_WIDTH, &
                                  1.5_c_float * LINE) == 9, 0.0_c_float, 0.0_c_float)
    end subroutine

    subroutine leading_spaces()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        ! Einrückung nach einem ausdrücklichen Zeilenwechsel bleibt stehen.
        call fit(cache, "ab" // new_line('a') // "  cd", 1000.0_c_float, .true.)
        if (cache%shown /= "ab" // new_line('a') // "  cd") then
            checks = checks + 1
            failures = failures + 1
            write (*, '(2a)') "FEHLER: Einrückung nach Zeilenwechsel ergibt ", cache%shown
        end if
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .true., 3, x, top, height)
        call close("Einrückung beginnt links", x, 0.0_c_float)
        call close("Einrückung in der zweiten Zeile", top, LINE)
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .true., 5, x, top, height)
        call close("Erstes Zeichen hinter der Einrückung", x, 2 * CHAR_WIDTH)
        call expect("Punkt hinter der Einrückung", &
                    text_index_at(cache, 0, SCALE, none, 1000.0_c_float, .true., 1.6_c_float * CHAR_WIDTH, &
                                  1.5_c_float * LINE) == 5, 0.0_c_float, 0.0_c_float)
        ! Auch der Textanfang darf eingerückt sein.
        call fit(cache, "  a", 1000.0_c_float, .true.)
        if (cache%shown /= "  a") then
            checks = checks + 1
            failures = failures + 1
            write (*, '(2a)') "FEHLER: Einrückung am Textanfang ergibt ", cache%shown
        end if
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .true., 2, x, top, height)
        call close("Zeichen hinter der Einrückung am Anfang", x, 2 * CHAR_WIDTH)
        ! Eine Quellzeile aus lauter Leerzeichen bleibt als Leerzeile mit Einrückung stehen.
        call fit(cache, "a" // new_line('a') // "   " // new_line('a') // "b", 1000.0_c_float, .true.)
        if (cache%shown /= "a" // new_line('a') // "   " // new_line('a') // "b") then
            checks = checks + 1
            failures = failures + 1
            write (*, '(2a)') "FEHLER: Leerzeile mit Einrückung ergibt ", cache%shown
        end if
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .true., 6, x, top, height)
        call close("Zeile nach der Leerzeile beginnt links", x, 0.0_c_float)
        call close("Zeile nach der Leerzeile ist die dritte", top, 2 * LINE)
        ! An einem weichen Umbruch entfällt der Zwischenraum; die Einrückung der Quellzeile bleibt davor.
        call fit(cache, "  aa bb", 50.0_c_float, .true.)
        if (cache%shown /= "  aa" // new_line('a') // "bb") then
            checks = checks + 1
            failures = failures + 1
            write (*, '(2a)') "FEHLER: Weicher Umbruch nach Einrückung ergibt ", cache%shown
        end if
        call text_caret_position(cache, 0, SCALE, none, 50.0_c_float, .true., 5, x, top, height)
        call close("Zweite Zeile nach weichem Umbruch beginnt links", x, 0.0_c_float)
        call close("Zweite Zeile nach weichem Umbruch", top, LINE)
        call fit(cache, "aa bb  cc", 70.0_c_float, .true.)
        if (cache%shown /= "aa bb" // new_line('a') // "cc") then
            checks = checks + 1
            failures = failures + 1
            write (*, '(2a)') "FEHLER: Weicher Umbruch faltet den Zwischenraum nicht: ", cache%shown
        end if
    end subroutine

    subroutine explicit_lines()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        call fit(cache, "ab" // new_line('a') // "cd", 1000.0_c_float, .false.)
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .false., 3, x, top, height)
        call close("Nach dem Zeilenwechsel bei x", x, 0.0_c_float)
        call close("Nach dem Zeilenwechsel in Zeile zwei", top, LINE)
        call expect("Punkt am Ende der ersten Zeile", &
                    text_index_at(cache, 0, SCALE, none, 1000.0_c_float, .false., 1.6_c_float * CHAR_WIDTH, &
                                  0.5_c_float * LINE) == 2, 0.0_c_float, 0.0_c_float)
    end subroutine

    subroutine trailing_spaces()
        type(layout_text) :: cache
        real(c_float) :: x, top, height
        ! Ohne Umbruch bleiben die Leerzeichen stehen.
        call fit(cache, "ab  ", 1000.0_c_float, .false.)
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .false., 4, x, top, height)
        call close("Ende hinter Leerzeichen bei x", x, 4 * CHAR_WIDTH)
        call fit(cache, "ab  ", 1000.0_c_float, .true.)
        call text_caret_position(cache, 0, SCALE, none, 1000.0_c_float, .true., 4, x, top, height)
        call close("Ende hinter gefalteten Leerzeichen bei x", x, 2 * CHAR_WIDTH)
        call close("Ende hinter gefalteten Leerzeichen in Zeile eins", top, 0.0_c_float)
    end subroutine

    subroutine selection_rectangles()
        type(layout_text) :: cache
        real(c_float) :: rects(4, 8)
        integer :: count
        call fit(cache, "aaa bbb ccc", 70.0_c_float, .true.)
        call text_line_rects(cache, 0, SCALE, none, 70.0_c_float, .true., 0, 11, rects, count)
        call expect("Auswahl über den Umbruch hat zwei Rechtecke", count == 2, real(count, c_float), 2.0_c_float)
        if (count == 2) then
            call close("Rechteck eins beginnt links", rects(1, 1), 0.0_c_float)
            call close("Rechteck eins reicht bis zum Zeilenende", rects(3, 1), 7 * CHAR_WIDTH)
            call close("Rechteck eins in Zeile eins", rects(2, 1), 0.0_c_float)
            call close("Rechteck zwei beginnt links", rects(1, 2), 0.0_c_float)
            call close("Rechteck zwei reicht bis zum Ende", rects(3, 2), 3 * CHAR_WIDTH)
            call close("Rechteck zwei in Zeile zwei", rects(2, 2), LINE)
        end if
        call text_line_rects(cache, 0, SCALE, none, 70.0_c_float, .true., 2, 2, rects, count)
        call expect("Leere Auswahl hat kein Rechteck", count == 0, real(count, c_float), 0.0_c_float)
    end subroutine
end program
