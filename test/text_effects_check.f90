! Area: gui
! Modultest der Text-Effekte einer SDF-Schrift: Was emit_text je Zeichen an Exemplaren ablegt, ohne GPU. Ohne Effekte
! ein Exemplar je Zeichen, mit Umriss im selben Exemplar, Schatten und Leuchten als eigene Exemplare darunter, Maße in
! Zeilenhöhen zu Texeln, Klemmung auf die Reichweite R.
program text_effects_check
    use, intrinsic :: iso_c_binding, only: c_float, c_null_ptr
    use :: type_faces, only: type_face, glyph_box, sdf_length_texels
    use :: ui_shapes, only: ui_pen, ui_batch, emit_text, UI_FLOATS, AT_GEOMETRY, AT_EXTRA, AT_FILL, AT_PARAMS, AT_BORDER, &
                            TEXT_EFFECT_NONE, TEXT_EFFECT_SHADOW, TEXT_EFFECT_GLOW
    implicit none

    integer :: failures = 0
    type(type_face) :: faces(1), empty_face
    type(ui_pen) :: pen
    type(ui_batch) :: batch

    call build_face()
    pen%font = 1
    pen%size = 96.0_c_float
    pen%color = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]

    ! Ohne Effekte: ein Exemplar je Zeichen, die Zahlen wie ohne Effektangaben.
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    call check("ohne Effekte: ein Exemplar", batch%count == 1)
    if (batch%count == 1) then
        call check("ohne Effekte: Lage und Größe", close_vector(batch%data(AT_GEOMETRY:AT_GEOMETRY + 3, 1), &
                                                                 [0.0_c_float, 0.0_c_float, 57.6_c_float, 76.8_c_float]))
        call check("ohne Effekte: kein Umriss", batch%data(AT_PARAMS, 1) == 0.0_c_float .and. &
                    all(batch%data(AT_BORDER:AT_BORDER + 3, 1) == 0.0_c_float))
        call check("ohne Effekte: Art 0, Maß 0", batch%data(AT_EXTRA + 2, 1) == real(TEXT_EFFECT_NONE, c_float) .and. &
                    batch%data(AT_EXTRA + 3, 1) == 0.0_c_float)
    end if

    ! Umriss: im selben Exemplar, Breite in Zeilenhöhen mal sdf_line Texel, geklemmt auf R abzüglich des Gewichts.
    pen%text_outline = 0.04_c_float
    pen%text_outline_color = [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    call check("Umriss: weiterhin ein Exemplar", batch%count == 1)
    if (batch%count == 1) then
        call check("Umriss: 0,04 Zeilenhöhen sind 3 Texel", close_to(batch%data(AT_EXTRA + 3, 1), 3.0_c_float))
        call check("Umriss: Farbe im Exemplar", close_vector(batch%data(AT_BORDER:AT_BORDER + 3, 1), &
                                                             [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]))
    end if
    pen%text_outline = 0.5_c_float
    pen%text_weight = 0.05_c_float
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    if (batch%count == 1) then
        ! Gewicht 0,05 Geviert = 3,2 Texel; Umriss höchstens R - Gewicht = 2,8 Texel.
        call check("Umriss: auf R abzüglich Gewicht geklemmt", batch%data(AT_EXTRA + 3, 1) <= 2.8_c_float + 1.0e-4_c_float)
        call check("Gewicht steht im Exemplar", close_to(batch%data(AT_EXTRA + 1, 1), 3.2_c_float))
    end if
    pen%text_weight = 0.0_c_float
    pen%text_outline = 0.0_c_float
    pen%text_outline_color = 0.0_c_float

    ! Schatten: ein Exemplar je Zeichen unter der Füllung, Lage um den Versatz verschoben, Maße in Texeln.
    pen%text_shadow = [0.1_c_float, 0.1_c_float, 0.08_c_float]
    pen%text_shadow_color = [0.0_c_float, 0.0_c_float, 0.0_c_float, 0.5_c_float]
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    call check("Schatten: zwei Exemplare", batch%count == 2)
    if (batch%count == 2) then
        call check("Schatten liegt zuerst (unter der Füllung)", batch%data(AT_EXTRA + 2, 1) == real(TEXT_EFFECT_SHADOW, c_float) &
                    .and. batch%data(AT_EXTRA + 2, 2) == real(TEXT_EFFECT_NONE, c_float))
        call check("Schatten: um 0,1 Zeilenhöhen versetzt", close_vector(batch%data(AT_GEOMETRY:AT_GEOMETRY + 3, 1), &
                                                                        [9.6_c_float, 9.6_c_float, 67.2_c_float, 86.4_c_float]))
        call check("Schatten: Weichheit 0,08 Zeilenhöhen sind 6 Texel", close_to(batch%data(AT_EXTRA + 3, 1), 6.0_c_float))
        call check("Schatten: Farbe mit Deckkraft", close_vector(batch%data(AT_FILL:AT_FILL + 3, 1), &
                                                                 [0.0_c_float, 0.0_c_float, 0.0_c_float, 0.5_c_float]))
    end if

    ! Leuchten: ein Exemplar je Zeichen, Reichweite in Texeln, geklemmt auf R.
    pen%text_shadow_color = 0.0_c_float
    pen%text_glow = 0.06_c_float
    pen%text_glow_color = [0.0_c_float, 0.0_c_float, 1.0_c_float, 1.0_c_float]
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    call check("Leuchten: zwei Exemplare", batch%count == 2)
    if (batch%count == 2) then
        call check("Leuchten liegt zuerst", batch%data(AT_EXTRA + 2, 1) == real(TEXT_EFFECT_GLOW, c_float))
        call check("Leuchten: 0,06 Zeilenhöhen sind 4,5 Texel", close_to(batch%data(AT_EXTRA + 3, 1), 4.5_c_float))
    end if
    pen%text_glow = 0.5_c_float
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    if (batch%count == 2) call check("Leuchten: auf R geklemmt", batch%data(AT_EXTRA + 3, 1) <= 6.0_c_float + 1.0e-4_c_float)

    ! Alle drei: Leuchten, Schatten, Füllung (drei Exemplare je Zeichen, in dieser Folge).
    pen%text_outline = 0.02_c_float
    pen%text_outline_color = [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    pen%text_shadow = [0.1_c_float, 0.1_c_float, 0.0_c_float]
    pen%text_shadow_color = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
    pen%text_glow = 0.03_c_float
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "AB")
    call check("alle drei: sechs Exemplare für zwei Zeichen", batch%count == 6)
    if (batch%count == 6) then
        call check("alle drei: Folge Leuchten, Schatten, Füllung", &
                    batch%data(AT_EXTRA + 2, 1) == real(TEXT_EFFECT_GLOW, c_float) .and. &
                    batch%data(AT_EXTRA + 2, 3) == real(TEXT_EFFECT_SHADOW, c_float) .and. &
                    batch%data(AT_EXTRA + 2, 5) == real(TEXT_EFFECT_NONE, c_float))
        call check("alle drei: Umriss nur im Füll-Exemplar", batch%data(AT_EXTRA + 3, 5) > 0.0_c_float .and. &
                    batch%data(AT_BORDER, 5) == 1.0_c_float .and. batch%data(AT_BORDER, 1) == 0.0_c_float)
    end if

    ! Ohne SDF-Schrift werden die Effekte still übergangen: ein Exemplar je Zeichen.
    pen%font = 0
    call batch%reset()
    call emit_text(batch, pen, faces, c_null_ptr, 0.0_c_float, 0.0_c_float, "A")
    call check("eingebaute Schrift: Effekte ohne Wirkung", batch%count == 1 .and. &
                batch%data(AT_EXTRA + 2, 1) == 0.0_c_float)

    ! Maß in Zeilenhöhen zu Texeln, auch für Schriften ohne Feld.
    call check("sdf_length_texels: 0,04 Zeilenhöhen sind 3 Texel", &
                close_to(sdf_length_texels(faces(1), 0.04_c_float), 3.0_c_float))
    call check("sdf_length_texels: ohne Feld 0", close_to(sdf_length_texels(empty_face, 0.04_c_float), 0.0_c_float))

    if (failures > 0) then
        print '(a, i0, a)', "text_effects_check: ", failures, " Fehler"
        stop 1
    end if
    print '(a)', "text_effects_check: alle Prüfungen bestanden"

contains

    ! Eine kleine SDF-Schrift ohne Seite: ein Zeichen „A“ mit festen Maßen in Zeilenhöhen. sdf_line = 75 Texel je
    ! Zeilenhöhe und sdf_em = 64 Texel je Geviert wie Adwaita Sans bei der Vorgabe.
    subroutine build_face()
        faces(1)%sdf = .true.
        faces(1)%sdf_range = 6.0_c_float
        faces(1)%sdf_em = 64.0_c_float
        faces(1)%sdf_line = 75.0_c_float
        faces(1)%line = 1.0_c_float
        allocate (faces(1)%codes(2), faces(1)%glyphs(2))
        faces(1)%codes = [65, 66]
        faces(1)%glyphs(1) = glyph_box(uv=[0.0_c_float, 0.0_c_float, 0.1_c_float, 0.1_c_float], &
                                       offset=[0.0_c_float, 0.0_c_float], extent=[0.6_c_float, 0.8_c_float], &
                                       advance=0.7_c_float)
        faces(1)%glyphs(2) = glyph_box(uv=[0.1_c_float, 0.0_c_float, 0.2_c_float, 0.1_c_float], &
                                       offset=[0.0_c_float, 0.0_c_float], extent=[0.6_c_float, 0.8_c_float], &
                                       advance=0.7_c_float)
        faces(1)%fallback = 0
    end subroutine build_face

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) then
            print '(2a)', "ok: ", label
        else
            print '(2a)', "FEHLER: ", label
            failures = failures + 1
        end if
    end subroutine check

    pure logical function close_to(value, expected) result(ok)
        real(c_float), intent(in) :: value, expected

        ok = abs(value - expected) <= 1.0e-3_c_float * max(1.0_c_float, abs(expected))
    end function close_to

    pure logical function close_vector(value, expected) result(ok)
        real(c_float), intent(in) :: value(:), expected(:)

        ok = all(abs(value - expected) <= 1.0e-3_c_float * max(1.0_c_float, abs(expected)))
    end function close_vector

end program text_effects_check
