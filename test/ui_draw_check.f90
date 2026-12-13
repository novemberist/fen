! Area: gui
! Modultest der Zeichenliste der Oberfläche (src/render/ui_draw.f90, ui_shapes.f90) ohne GPU: Kennungen und
! Wiedervergabe, Abschnitte je Ebene und Reihenfolge, Lage der Exemplare, Schreiben an Ort und Stelle gegen Neuaufnahme,
! Umzug ans Ende, Verdichten, Stücke nach Textur, Zeichnungen (erst end_drawing zeigt) und Zeichen (Lage der Zeichen
! selbst: text_check).
program ui_draw_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t, c_loc, c_null_ptr, c_ptr
    use :: font_atlas, only: bake_face
    use :: text_overlay, only: type_face
    use :: truetype, only: font_file
    use :: ui_draw, only: ui_draw_list, ui_pen, BOX_RECT, BOX_LINE, BOX_TEXT, STAT_BOXES, STAT_SECTIONS, STAT_INSTANCES, &
                          STAT_TAIL, STAT_HOLES, STAT_COMPACTIONS, STAT_REBUILT, STAT_PATCHED, STAT_CALLS, STAT_DRAWINGS
    use :: ui_shapes, only: ui_batch, emit_rect, emit_text, UI_FLOATS, AT_GEOMETRY, AT_SOURCE, AT_FILL, AT_PARAMS, &
                            AT_CLIP, SHAPE_RECT, SHAPE_SHADOW, SHAPE_IMAGE, SHAPE_SLICE, SHAPE_GLYPH, FLAG_SNAP, &
                            BLEND_NORMAL, BLEND_ADD, BLEND_MULTIPLY
    implicit none

    type(type_face) :: none(0)
    integer, target :: fake_textures(3)
    type(c_ptr) :: font_texture, image_a, image_b
    integer :: failures

    failures = 0
    font_texture = c_loc(fake_textures(1))
    image_a = c_loc(fake_textures(2))
    image_b = c_loc(fake_textures(3))

    call check_handles()
    call check_sections()
    call check_patch()
    call check_moves_and_compaction()
    call check_runs()
    call check_blend()
    call check_drawings()
    call check_glyphs()
    call check_position()

    if (failures > 0) then
        print '(a, i0, a)', "ui_draw_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "ui_draw_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    ! Kennungen: gültig bis zum Entfernen; der zuletzt frei gewordene Platz wird zuerst neu vergeben, mit neuer
    ! Kennung; nach der letzten Generation ist ein Platz ausgemustert; clear macht alle Kennungen ungültig.
    subroutine check_handles()
        type(ui_draw_list) :: list
        integer :: a, b, c, d, again, i, handle

        a = list%create_box(0.0, 0.0, 10.0, 10.0)
        b = list%create_box(0.0, 0.0, 10.0, 10.0)
        c = list%create_box(0.0, 0.0, 10.0, 10.0)
        call check("Kennungen: drei Kästen auf den Plätzen 1, 2, 3", &
                   list%box_slot(a) == 1 .and. list%box_slot(b) == 2 .and. list%box_slot(c) == 3)
        call list%remove_box(b)
        call list%remove_box(a)
        call check("Kennungen: entfernt heißt ungültig", list%box_slot(a) == 0 .and. list%box_slot(b) == 0)
        d = list%create_box(0.0, 0.0, 10.0, 10.0)
        call check("Kennungen: zuletzt frei, zuerst vergeben (Platz 1)", list%box_slot(d) == 1 .and. d /= a)
        again = list%create_box(0.0, 0.0, 10.0, 10.0)
        call check("Kennungen: danach Platz 2", list%box_slot(again) == 2 .and. again /= b)
        call check("Kennungen: drei leben", list%stat(STAT_BOXES) == 3)
        call check("Kennungen: negative und fremde Kennungen", list%box_slot(-1) == 0 .and. list%box_slot(12345) == 0)
        ! Ausmustern: Platz 3 so oft neu belegt, bis seine Generation verbraucht ist.
        handle = c
        do i = 1, 1023
            call list%remove_box(handle)
            handle = list%create_box(0.0, 0.0, 1.0, 1.0)
            if (list%box_slot(handle) /= 3) exit
        end do
        call check("Kennungen: Platz 3 trägt 1023 Generationen", i == 1024)
        call list%remove_box(handle)
        handle = list%create_box(0.0, 0.0, 1.0, 1.0)
        call check("Kennungen: danach ist Platz 3 ausgemustert", list%box_slot(handle) == 4)
        call list%clear()
        call check("Kennungen: clear macht alle ungültig", list%box_slot(d) == 0 .and. list%box_slot(handle) == 0 .and. &
                   list%stat(STAT_BOXES) == 0)
        handle = list%create_box(0.0, 0.0, 1.0, 1.0)
        call check("Kennungen: nach clear wieder ab Platz 1", list%box_slot(handle) == 1 .and. handle /= d)
    end subroutine check_handles

    ! Kästen gleicher Ebene und Reihenfolge teilen einen Abschnitt in der Folge des Anlegens; der Abschnitt
    ! verschwindet mit seinem letzten Kasten.
    subroutine check_sections()
        type(ui_draw_list) :: list
        integer :: a, b, c, start, room, count, runs
        real(c_float) :: values(UI_FLOATS)

        a = list%create_box(1.0, 0.0, 10.0, 10.0)
        b = list%create_box(2.0, 0.0, 10.0, 10.0)
        c = list%create_box(3.0, 0.0, 10.0, 10.0)
        call list%set_box_layer(list%box_slot(c), 0, 5)
        call list%settle(none, font_texture)
        call check("Abschnitte: zwei (Reihenfolge 0 und 5)", list%stat(STAT_SECTIONS) == 2)
        call check("Abschnitte: drei Exemplare", list%stat(STAT_INSTANCES) == 3)
        call list%section_range(list%box_slot(a), 0, start, room, count, runs)
        call check("Abschnitte: a und b zusammen, ein Stück", count == 2 .and. runs == 1 .and. room >= 2)
        values = list%instance_values(start)
        call check("Abschnitte: a zuerst (x 1)", values(AT_GEOMETRY) == 1.0)
        values = list%instance_values(start + 1)
        call check("Abschnitte: dann b (x 2), Ecke rechts unten", values(AT_GEOMETRY) == 2.0 .and. &
                   values(AT_GEOMETRY + 2) == 12.0 .and. values(AT_GEOMETRY + 3) == 10.0)
        call check("Abschnitte: Art Rechteck, auf Bildpunkte gerundet", &
                   nint(values(AT_PARAMS + 2)) == SHAPE_RECT + FLAG_SNAP)
        call check("Abschnitte: weiß als Vorgabe", all(values(AT_FILL:AT_FILL + 3) == 1.0))
        ! b in die Reihenfolge 5: kommt dort vor c, weil früher angelegt.
        call list%set_box_layer(list%box_slot(b), 0, 5)
        call list%settle(none, font_texture)
        call list%section_range(list%box_slot(c), 0, start, room, count, runs)
        values = list%instance_values(start)
        call check("Abschnitte: b steht vor c (Folge des Anlegens)", count == 2 .and. values(AT_GEOMETRY) == 2.0)
        call list%remove_box(a)
        call list%settle(none, font_texture)
        call check("Abschnitte: leerer Abschnitt verschwindet, Bereich wird Loch", list%stat(STAT_SECTIONS) == 1 .and. &
                   list%stat(STAT_HOLES) > 0)
        call list%set_box_visible(list%box_slot(b), .false.)
        call list%settle(none, font_texture)
        call check("Abschnitte: ausgeblendet ergibt kein Exemplar", list%stat(STAT_INSTANCES) == 1)
    end subroutine check_sections

    ! Nur Farbe geändert: an Ort und Stelle; Schatten dazu (ein Exemplar mehr): Neuaufnahme.
    subroutine check_patch()
        type(ui_draw_list) :: list
        type(ui_pen) :: pen
        integer :: a, b, start, room, count, runs, slot
        real(c_float) :: values(UI_FLOATS)

        a = list%create_box(0.0, 0.0, 10.0, 10.0)
        b = list%create_box(20.0, 0.0, 10.0, 10.0)
        call list%settle(none, font_texture)
        slot = list%box_slot(b)
        pen = list%box_pen(slot)
        pen%color = [0.25, 0.5, 0.75, 1.0]
        call list%set_box_pen(slot, pen)
        call list%set_box_place(slot, BOX_RECT, [21.0, 1.0, 10.0, 10.0, 0.0, 0.0])
        call list%settle(none, font_texture)
        call check("Schreiben: ein Kasten an Ort und Stelle", list%stat(STAT_PATCHED) == 1 .and. &
                   list%stat(STAT_REBUILT) == 0)
        call list%section_range(slot, 0, start, room, count, runs)
        values = list%instance_values(start + 1)
        call check("Schreiben: neue Farbe und Lage am alten Ort", all(values(AT_FILL:AT_FILL + 3) == [0.25, 0.5, 0.75, 1.0]) &
                   .and. values(AT_GEOMETRY) == 21.0)
        pen%shadow_color = [0.0, 0.0, 0.0, 0.5]
        call list%set_box_pen(slot, pen)
        call list%settle(none, font_texture)
        call check("Schreiben: Schatten dazu nimmt den Abschnitt neu auf", list%stat(STAT_REBUILT) == 1 .and. &
                   list%stat(STAT_PATCHED) == 0)
        call list%section_range(slot, 0, start, room, count, runs)
        values = list%instance_values(start + 1)
        call check("Schreiben: Schatten liegt vor dem Kasten", count == 3 .and. nint(values(AT_PARAMS + 2)) == SHAPE_SHADOW)
        pen%image = image_a
        call list%set_box_pen(slot, pen)
        call list%settle(none, font_texture)
        call check("Schreiben: neues Bild nimmt den Abschnitt neu auf", list%stat(STAT_REBUILT) == 1)
        pen%image = image_b
        call list%set_box_pen(slot, pen)
        call list%settle(none, font_texture)
        call check("Schreiben: anderes Bild gleicher Zahl nimmt neu auf", list%stat(STAT_REBUILT) == 1 .and. &
                   list%stat(STAT_PATCHED) == 0)
        call list%remove_box(a)
    end subroutine check_patch

    ! Ein Abschnitt, der über seinen Bereich wächst, zieht ans Ende; Löcher werden verdichtet, Inhalte bleiben.
    subroutine check_moves_and_compaction()
        type(ui_draw_list) :: list
        integer :: first_box, i, k, start, room, count, runs, start_before, room_before, compactions
        integer :: handles(20), many(6000)
        real(c_float) :: values(UI_FLOATS)
        logical :: kept

        first_box = list%create_box(5.0, 5.0, 1.0, 1.0)
        do i = 1, 20
            handles(i) = list%create_box(real(i), 0.0, 1.0, 1.0)
            call list%set_box_layer(list%box_slot(handles(i)), 1, i)
        end do
        call list%settle(none, font_texture)
        call list%section_range(list%box_slot(first_box), 0, start_before, room_before, count, runs)
        ! Der erste Abschnitt wächst über seinen Bereich (ein Kasten und 16 Plätze Luft) hinaus.
        do i = 1, room_before
            k = list%create_box(100.0 + real(i), 0.0, 1.0, 1.0)
        end do
        call list%settle(none, font_texture)
        call list%section_range(list%box_slot(first_box), 0, start, room, count, runs)
        call check("Umzug: der gewachsene Abschnitt liegt jetzt hinten", start > start_before .and. &
                   count == room_before + 1 .and. room > count)
        call check("Umzug: sein alter Bereich ist ein Loch", list%stat(STAT_HOLES) > 0)
        ! Löcher über die Hälfte des Belegten und mehr als 4096: verdichtet. Dafür viele große Abschnitte anlegen und
        ! wieder entfernen.
        compactions = list%stat(STAT_COMPACTIONS)
        do i = 1, size(many)
            many(i) = list%create_box(0.0, 0.0, 1.0, 1.0)
            call list%set_box_layer(list%box_slot(many(i)), 2, 1)
        end do
        call list%settle(none, font_texture)
        ! Der große Abschnitt passte nicht mehr in den Puffer: vorher verdichtet, dann vergrößert.
        call check("Verdichten: vor dem Vergrößern", list%stat(STAT_COMPACTIONS) == compactions + 1 .and. &
                   list%stat(STAT_HOLES) == 0)
        compactions = list%stat(STAT_COMPACTIONS)
        do i = 1, size(many)
            call list%remove_box(many(i))
        end do
        call list%settle(none, font_texture)
        call check("Verdichten: einmal verdichtet", list%stat(STAT_COMPACTIONS) == compactions + 1)
        call check("Verdichten: keine Löcher mehr", list%stat(STAT_HOLES) == 0)
        kept = .true.
        do i = 1, 20
            call list%section_range(list%box_slot(handles(i)), 0, start, room, count, runs)
            values = list%instance_values(start)
            if (values(AT_GEOMETRY) /= real(i)) kept = .false.
        end do
        call check("Verdichten: jeder Abschnitt hat seinen Inhalt behalten", kept)
        call list%section_range(list%box_slot(first_box), 0, start, room, count, runs)
        values = list%instance_values(start)
        call check("Verdichten: der erste Kasten steht vorn in seinem Abschnitt", values(AT_GEOMETRY) == 5.0)
        call check("Verdichten: Ende des Belegten ist die Summe der Bereiche", list%stat(STAT_TAIL) >= &
                   list%stat(STAT_INSTANCES))
    end subroutine check_moves_and_compaction

    ! Stücke: Formen ohne Bild schließen an jedes an; ein anderes Bild oder ein anderer Filter beginnt ein neues.
    subroutine check_runs()
        type(ui_batch) :: batch
        type(ui_pen) :: plain, picture, other, sharp

        picture%image = image_a
        other%image = image_b
        sharp%image = image_a
        sharp%filter = 1
        call emit_rect(batch, plain, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, picture, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, plain, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, picture, 0.0, 0.0, 1.0, 1.0)
        call check("Stücke: Rechtecke und ein Bild ergeben ein Stück", batch%run_count == 1 .and. batch%count == 4)
        call emit_rect(batch, other, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, sharp, 0.0, 0.0, 1.0, 1.0)
        call check("Stücke: anderes Bild, anderer Filter: je ein neues", batch%run_count == 3)
        call check("Stücke: Art nach Pinsel", nint(batch%data(AT_PARAMS + 2, 2)) == SHAPE_IMAGE + FLAG_SNAP)
        picture%slice = [2.0, 2.0, 2.0, 2.0]
        call emit_rect(batch, picture, 0.0, 0.0, 1.0, 1.0)
        call check("Stücke: Ränder machen 9-Slice", nint(batch%data(AT_PARAMS + 2, 7)) == SHAPE_SLICE + FLAG_SNAP)
        call emit_rect(batch, plain, 0.0, 0.0, 0.0, 1.0)
        call check("Stücke: Rechteck ohne Fläche ergibt nichts", batch%count == 7)
        plain%clip = [1.0, 2.0, 3.0, 4.0]
        call emit_rect(batch, plain, 0.0, 0.0, 1.0, 1.0)
        call check("Stücke: Ausschnitt im Exemplar", all(batch%data(AT_CLIP:AT_CLIP + 3, 8) == [1.0, 2.0, 3.0, 4.0]))
    end subroutine check_runs

    ! Die Mischart trennt Stücke auch ohne Bild und gleiche Mischart schließt an; am Kasten ändert sie den
    ! Abschnitt nur bei Wechsel, ein unbekannter Zahlenwert bleibt ohne Wirkung.
    subroutine check_blend()
        type(ui_batch) :: batch
        type(ui_pen) :: plain, additive, multiplied
        type(ui_draw_list) :: list
        integer :: a, b, slot, start, room, count, runs

        additive%blend = BLEND_ADD
        multiplied%blend = BLEND_MULTIPLY
        call emit_rect(batch, plain, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, additive, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, additive, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, plain, 0.0, 0.0, 1.0, 1.0)
        call emit_rect(batch, multiplied, 0.0, 0.0, 1.0, 1.0)
        call check("Mischart: Wechsel trennt, gleiche Art schließt an", batch%run_count == 4 .and. batch%count == 5)
        call check("Mischart: Stücke tragen ihre Art", batch%runs(1)%blend == BLEND_NORMAL .and. &
                   batch%runs(2)%blend == BLEND_ADD .and. batch%runs(3)%blend == BLEND_NORMAL .and. &
                   batch%runs(4)%blend == BLEND_MULTIPLY)
        call emit_text(batch, additive, none, font_texture, 0.0, 0.0, "A")
        call check("Mischart: Textstück trägt sie auch", batch%runs(batch%run_count)%blend == BLEND_ADD)

        a = list%create_box(0.0, 0.0, 10.0, 10.0)
        b = list%create_box(0.0, 0.0, 10.0, 10.0)
        call list%settle(none, font_texture)
        call check("Mischart: zwei Kästen ohne Angabe ein Stück", list%stat(STAT_CALLS) == 1)
        slot = list%box_slot(a)
        call list%set_box_blend(slot, BLEND_ADD)
        call list%settle(none, font_texture)
        call list%section_range(slot, 0, start, room, count, runs)
        call check("Mischart: Wechsel nimmt den Abschnitt neu auf", list%stat(STAT_CALLS) == 2 .and. runs == 2 .and. &
                   count == 2)
        call list%set_box_blend(slot, 7)
        call list%settle(none, font_texture)
        call list%section_range(slot, 0, start, room, count, runs)
        call check("Mischart: unbekannter Wert bleibt ohne Wirkung", list%stat(STAT_CALLS) == 2 .and. runs == 2)
        call list%set_box_blend(slot, BLEND_NORMAL)
        call list%settle(none, font_texture)
        call list%section_range(slot, 0, start, room, count, runs)
        call check("Mischart: zurück zu normal, wieder ein Stück", list%stat(STAT_CALLS) == 1 .and. runs == 1 .and. &
                   count == 2)
        call check("Mischart: der andere Kasten bleibt unberührt", list%box_slot(b) /= 0)
    end subroutine check_blend

    ! Zeichnungen: Inhalt erst nach end_drawing; ohne end_drawing bleibt der vorige; Pinsel je Form.
    subroutine check_drawings()
        type(ui_draw_list) :: list
        type(ui_pen) :: pen
        integer :: d, section, start, room, count, runs
        real(c_float) :: values(UI_FLOATS)

        d = list%create_drawing(3, 0)
        section = list%drawing_slot(d)
        call check("Zeichnung: angelegt", section > 0 .and. list%stat(STAT_DRAWINGS) == 1)
        call list%begin_drawing(section)
        call list%drawing_rect(section, 0.0, 0.0, 10.0, 10.0)
        pen = list%drawing_pen(section)
        pen%color = [1.0, 0.0, 0.0, 1.0]
        call list%set_drawing_pen(section, pen)
        call list%drawing_line(section, 0.0, 0.0, 5.0, 5.0, 2.0)
        call list%settle(none, font_texture)
        call check("Zeichnung: vor end_drawing nichts zu sehen", list%stat(STAT_INSTANCES) == 0)
        call list%end_drawing(section)
        call list%settle(none, font_texture)
        call list%section_range(0, section, start, room, count, runs)
        values = list%instance_values(start + 1)
        call check("Zeichnung: zwei Formen, die zweite rot", count == 2 .and. all(values(AT_FILL:AT_FILL + 3) == &
                   [1.0, 0.0, 0.0, 1.0]))
        call check("Zeichnung: ein Zeichenaufruf", list%stat(STAT_CALLS) == 1)
        call list%begin_drawing(section)
        call list%drawing_rect(section, 0.0, 0.0, 10.0, 10.0)
        call list%settle(none, font_texture)
        call list%section_range(0, section, start, room, count, runs)
        call check("Zeichnung: ohne end_drawing bleibt der vorige Inhalt", count == 2)
        call list%end_drawing(section)
        call list%settle(none, font_texture)
        call list%section_range(0, section, start, room, count, runs)
        call check("Zeichnung: neuer Inhalt im selben Bereich", count == 1)
        call list%remove_drawing(d)
        call check("Zeichnung: entfernt", list%drawing_slot(d) == 0 .and. list%stat(STAT_DRAWINGS) == 0)
        call check("Zeichnung: Kennung eines Kastens ist keine Zeichnung", &
                   list%drawing_slot(list%create_box(0.0, 0.0, 1.0, 1.0)) == 0)
    end subroutine check_drawings

    ! set_box_position verschiebt Rechteck, Strecke und Text, ohne Größe oder Text zu ändern, und löst eine Anheftung
    ! an einen Weltpunkt auch bei gleicher Lage; set_box_string setzt nur den Text.
    subroutine check_position()
        type(ui_draw_list) :: list
        integer :: rect, line, text, slot, entity, shape
        logical :: attached
        real(c_float) :: point(3), place(6)

        rect = list%create_box(0.0, 0.0, 30.0, 20.0)
        slot = list%box_slot(rect)
        call list%attach_box_world(slot, [1.0, 2.0, 3.0])
        call list%box_world(slot, attached, entity, point)
        call check("Lage: angeheftet", attached)
        call list%set_box_position(slot, 0.0, 0.0)
        call list%box_world(slot, attached, entity, point)
        call check("Lage: gleiche Lage löst die Anheftung", .not. attached)
        call list%set_box_position(slot, 5.0, 7.0)
        call list%box_shape_place(slot, shape, place)
        call check("Lage: Rechteck verschoben, Größe bleibt", shape == BOX_RECT .and. all(place(1:4) == [5.0, 7.0, 30.0, 20.0]))
        line = list%create_box(0.0, 0.0, 1.0, 1.0)
        slot = list%box_slot(line)
        call list%set_box_place(slot, BOX_LINE, [1.0, 1.0, 4.0, 5.0, 2.0, 0.0])
        call list%set_box_position(slot, 11.0, 21.0)
        call list%box_shape_place(slot, shape, place)
        call check("Lage: Strecke mit ihrem ersten Punkt verschoben", &
                   shape == BOX_LINE .and. all(place(1:5) == [11.0, 21.0, 14.0, 25.0, 2.0]))
        text = list%create_box(8.0, 9.0, 0.0, 0.0)
        slot = list%box_slot(text)
        call list%set_box_string(slot, "Hallo")
        call list%box_shape_place(slot, shape, place)
        call check("Text: ein Rechteck wird Text an seiner Ecke", shape == BOX_TEXT .and. all(place(1:2) == [8.0, 9.0]))
        call list%attach_box_world(slot, [0.0, 0.0, 0.0])
        call list%set_box_string(slot, "Welt")
        call list%box_world(slot, attached, entity, point)
        call check("Text: nur der Text, die Anheftung bleibt", attached)
    end subroutine check_position

    ! Zeichen: ein Exemplar je sichtbarem Zeichen, Art Zeichen, ein Stück je Schrift (eingebaute Schrift und TrueType
    ! mit Unterschneidung). Die Lage der Zeichen prüft text_check.
    subroutine check_glyphs()
        character(len=*), parameter :: TEXT = "AVAWAY Týž, ok?"
        type(ui_batch) :: batch
        type(ui_pen) :: pen
        type(font_file) :: sans
        type(type_face) :: faces(1)
        character(len=:), allocatable :: error
        integer(c_int8_t), allocatable :: pixels(:, :, :)

        pen%size = 37.0
        pen%color = [0.9, 0.6, 0.2, 1.0]
        call emit_text(batch, pen, none, font_texture, 13.25, 7.5, "Grüße, Kasten 123")
        call check("Zeichen: eingebaute Schrift, ein Exemplar je Zeichen ohne Leerzeichen", batch%count == 15)
        call check("Zeichen: Art Zeichen", nint(batch%data(AT_PARAMS + 2, 1)) == SHAPE_GLYPH)
        call check("Zeichen: Farbe des Pinsels", all(batch%data(AT_FILL:AT_FILL + 3, 1) == pen%color))

        call sans%load("assets/fonts/LiberationSans-Regular.ttf", error)
        if (.not. sans%ready) then
            call check("Zeichen: Testschrift lesbar", .false.)
            return
        end if
        call bake_face(sans, 32, pixels, faces(1))
        faces(1)%texture = image_a
        pen%font = 1
        call batch%reset()
        call emit_text(batch, pen, faces, font_texture, 100.5, 200.25, TEXT // achar(10) // "zweite Zeile")
        call check("Zeichen: TrueType, ein Exemplar je Zeichen ohne Leerzeichen", batch%count == 24)
        call check("Zeichen: ein Stück mit der Textur der Schrift", batch%run_count == 1)
    end subroutine check_glyphs

end program ui_draw_check
