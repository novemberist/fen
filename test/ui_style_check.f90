! Area: gui
! Stilvorrat und Zustandsauflösung ohne Grafik. Rollen, Vorrang der Zustände, Überschreibungen, Layoutangaben des Stils,
! Änderungsvermerk je Bild und die Mitgliederliste beim Entfernen.
program ui_style_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements, only: element_store, ELEMENT_BOX, ELEMENT_TEXT, OWNER_WINDOW
    use :: ui_style
    use :: ui_style_data
    use :: ui_pointer_data, only: UI_HOVER, UI_PRESSED, UI_DISABLED, UI_SELECTED
    use :: ui_focus_data, only: UI_FOCUSED, UI_FOCUS_VISIBLE
    implicit none

    integer :: checks = 0, failures = 0, dummy = 0
    real(c_float), parameter :: TOLERANCE = 1e-5_c_float

    call roles_and_values()
    call state_precedence()
    call overrides()
    call layout_values()
    call shadow_values()
    call edge_values()
    call deco_values()
    call refresh_marks_changes()
    call font_page_changes()
    call removal_drops_member()

    if (failures == 0) then
        write (*, '(a)') "ui_style_check: alle Prüfungen bestanden"
        write (*, '(a,i0)') "  Prüfungen: ", checks
    else
        write (*, '(a,i0,a,i0)') "ui_style_check: ", failures, " von ", checks, " Prüfungen gescheitert"
        error stop 1
    end if

contains

    subroutine expect(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition
        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            write (*, '(2a)') "FEHLER: ", label
        end if
    end subroutine

    subroutine close(label, actual, wanted)
        character(len=*), intent(in) :: label
        real(c_float), intent(in) :: actual, wanted
        checks = checks + 1
        if (abs(actual - wanted) > TOLERANCE) then
            failures = failures + 1
            write (*, '(3a,f0.4,a,f0.4)') "FEHLER: ", label, ": ", actual, " statt ", wanted
        end if
    end subroutine

    subroutine roles_and_values()
        type(style_store) :: store
        type(style_values) :: values
        integer :: button, panel, i, dummy

        call store%init(32)
        button = store%create("button")
        panel = store%create("panel")
        call expect("erste Rolle ist 1", button == 1)
        call expect("zweite Rolle ist 2", panel == 2)
        call expect("derselbe Name gibt dieselbe Rolle", store%create("button") == button)
        call expect("findet die Rolle", store%find("panel") == panel)
        call expect("unbekannter Name ist 0", store%find("nichts") == 0)
        call expect("leerer Name legt nichts an", store%create("") == 0)
        call store%set_value(button, STYLE_NORMAL, STYLE_FILL, 0.1_c_float, 0.2_c_float, 0.3_c_float, 1.0_c_float)
        values = style_effective(store, button, 0, .false.)
        call expect("Füllung gesetzt", values%has_fill)
        call close("Füllung rot", values%fill(1), 0.1_c_float)
        call store%set_value(button, STYLE_NORMAL, STYLE_RADIUS, 6.0_c_float, 6.0_c_float, 6.0_c_float, 6.0_c_float)
        values = style_effective(store, button, 0, .false.)
        call close("Radius", values%radius(3), 6.0_c_float)
        ! Grenzen: eine Rolle über dem Vorrat bleibt ohne Wirkung.
        do i = 1, STYLE_ROLE_LIMIT
            dummy = store%create("rolle-"//int_text(i))
        end do
        call expect("Rollenvorrat endet", store%count == STYLE_ROLE_LIMIT)
    end subroutine

    subroutine state_precedence()
        type(style_store) :: store
        type(style_values) :: values
        integer :: button

        call store%init(8)
        button = store%create("button")
        call store%set_value(button, STYLE_NORMAL, STYLE_FILL, 0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        call store%set_value(button, STYLE_HOVER, STYLE_FILL, 0.1_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        call store%set_value(button, STYLE_PRESSED, STYLE_FILL, 0.2_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        call store%set_value(button, STYLE_DISABLED, STYLE_FILL, 0.3_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        call store%set_value(button, STYLE_SELECTED, STYLE_TEXT, 1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float)
        call store%set_value(button, STYLE_FOCUSED, STYLE_BORDER, 0.5_c_float, 0.5_c_float, 0.5_c_float, 1.0_c_float)
        values = style_effective(store, button, 0, .false.)
        call close("normal", values%fill(1), 0.0_c_float)
        values = style_effective(store, button, UI_HOVER, .false.)
        call close("hover", values%fill(1), 0.1_c_float)
        values = style_effective(store, button, UI_HOVER + UI_PRESSED, .false.)
        call close("pressed vor hover", values%fill(1), 0.2_c_float)
        values = style_effective(store, button, UI_HOVER + UI_PRESSED, .true.)
        call close("disabled vor pressed", values%fill(1), 0.3_c_float)
        values = style_effective(store, button, UI_SELECTED, .false.)
        call expect("selected setzt Textfarbe", values%has_text)
        call close("selected erbt die Füllung nicht als gesetzt?", values%fill(1), 0.0_c_float)
        call expect("selected erbt has_fill vom normalen", values%has_fill)
        values = style_effective(store, button, UI_FOCUSED + UI_FOCUS_VISIBLE, .false.)
        call expect("focused ohne eigene Angabe erbt", values%has_fill)
        call expect("sichtbarer Fokus setzt den Fokusrahmen", values%has_border)
        values = style_effective(store, button, UI_FOCUSED, .false.)
        call expect("Fokus nach Mausdruck trägt keinen Fokusrahmen", .not. values%has_border)
        values = style_effective(store, 0, UI_HOVER, .false.)
        call expect("unbekannte Rolle liefert nichts", .not. values%has_fill)
    end subroutine

    subroutine overrides()
        type(element_store) :: tree
        integer :: h, s, role
        logical :: dummy

        call tree%init(16)
        role = tree%styles%create("button")
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        call expect("Rolle setzen gelingt", style_set_role(tree, s, role))
        call expect("Rolle steht am Element", tree%style%role(s) == role)
        call expect("Element ist Mitglied", tree%style%member_count == 1)
        tree%style%mask(s) = ibset(0, STYLE_FILL)
        tree%style%fill(:, s) = [0.5_c_float, 0.5_c_float, 0.5_c_float, 1.0_c_float]
        call expect("Überschreibungsmaske", iand(tree%style%mask(s), ishft(1, STYLE_FILL)) /= 0)
        call tree%style%reset(s)
        call expect("Reset nimmt Rolle und Maske", tree%style%role(s) == 0 .and. tree%style%mask(s) == 0)
    end subroutine

    subroutine layout_values()
        type(element_store) :: tree
        integer :: h, s, role, bit
        logical :: dummy

        call tree%init(16)
        role = tree%styles%create("entry")
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_PADDING, 4.0_c_float, 5.0_c_float, 6.0_c_float, 7.0_c_float)
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_FONT, 3.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_SIZE, 18.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        dummy = style_set_role(tree, s, role)
        call close("Stil setzt Innenabstand links", tree%layout%padding(1, s), 4.0_c_float)
        call close("Stil setzt Innenabstand unten", tree%layout%padding(4, s), 7.0_c_float)
        call expect("Stil setzt Schrift", tree%layout%font(s) == 3)
        call close("Stil setzt Größe", tree%layout%size(s), 18.0_c_float)
        ! Ausdrückliche Angaben des Skripts bleiben bei einem zweiten Anwenden stehen.
        bit = ibset(0, STYLE_PADDING)
        tree%style%layout_set(s) = bit
        tree%layout%padding(:, s) = 9.0_c_float
        call style_apply_layout(tree, s)
        call close("Skript-Innenabstand bleibt", tree%layout%padding(1, s), 9.0_c_float)
    end subroutine

    subroutine shadow_values()
        ! Schattengeometrie (8) und Schattenfarbe (9) eines Stils, ihre Vererbung über Zustände und die
        ! Überschreibungsmaske je Element.
        type(style_store) :: store
        type(style_values) :: values
        type(element_store) :: tree
        integer :: popup, h, s, role
        logical :: dummy

        call store%init(8)
        popup = store%create("popup")
        call store%set_value(popup, STYLE_NORMAL, STYLE_SHADOW, 0.0_c_float, 4.0_c_float, 16.0_c_float, 1.0_c_float)
        call store%set_value(popup, STYLE_NORMAL, STYLE_SHADOW_COLOR, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.35_c_float)
        values = style_effective(store, popup, 0, .false.)
        call expect("Schattengeometrie gesetzt", values%has_shadow)
        call expect("Schattenfarbe gesetzt", values%has_shadow_color)
        call close("Schattenversatz y", values%shadow(2), 4.0_c_float)
        call close("Schattenweichheit", values%shadow(3), 16.0_c_float)
        call close("Schattendeckkraft", values%shadow_color(4), 0.35_c_float)
        ! Ein Zustand ohne eigene Angabe erbt den Schatten; eine eigene Angabe überschreibt nur ihre Eigenschaft.
        values = style_effective(store, popup, UI_HOVER, .false.)
        call expect("hover erbt den Schatten", values%has_shadow)
        call store%set_value(popup, STYLE_HOVER, STYLE_SHADOW_COLOR, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.5_c_float)
        values = style_effective(store, popup, UI_HOVER, .false.)
        call close("hover überschreibt die Deckkraft", values%shadow_color(4), 0.5_c_float)
        call close("hover erbt die Geometrie", values%shadow(3), 16.0_c_float)

        call tree%init(16)
        role = tree%styles%create("popup")
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_SHADOW, 1.0_c_float, 2.0_c_float, 3.0_c_float, 4.0_c_float)
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        dummy = style_set_role(tree, s, role)
        tree%style%shadow(:, s) = [5.0_c_float, 6.0_c_float, 7.0_c_float, 8.0_c_float]
        tree%style%mask(s) = ibset(0, STYLE_SHADOW)
        call expect("Schattenüberschreibung in der Maske", iand(tree%style%mask(s), ishft(1, STYLE_SHADOW)) /= 0)
        call close("Schattenüberschreibung am Platz", tree%style%shadow(3, s), 7.0_c_float)
        call tree%style%reset(s)
        call close("Reset nimmt den Schatten", tree%style%shadow(1, s), 0.0_c_float)
    end subroutine

    subroutine edge_values()
        ! Tiefe: Kante (10) mit Anteilen oben/unten und Breite in dp; Vererbung über Zustände, Überschreiben
        ! im gedrückten Zustand und Abweisung einer negativen Breite.
        type(style_store) :: store
        type(style_values) :: values
        type(element_store) :: tree
        integer :: button, h, s, role
        logical :: dummy

        call store%init(8)
        button = store%create("button")
        call store%set_value(button, STYLE_NORMAL, STYLE_EDGE, 0.06_c_float, -0.30_c_float, 1.0_c_float, 0.0_c_float)
        values = style_effective(store, button, 0, .false.)
        call expect("Kante gesetzt", values%has_edge)
        call close("Lichtkante oben", values%edge(1), 0.06_c_float)
        call close("Schattenkante unten", values%edge(2), -0.30_c_float)
        call close("Kantenbreite", values%edge(3), 1.0_c_float)
        values = style_effective(store, button, UI_HOVER, .false.)
        call close("hover erbt die Kante", values%edge(2), -0.30_c_float)
        call store%set_value(button, STYLE_PRESSED, STYLE_EDGE, -0.08_c_float, 0.07_c_float, 1.0_c_float, 0.0_c_float)
        values = style_effective(store, button, UI_PRESSED, .false.)
        call close("gedrückt dreht die Kante", values%edge(1), -0.08_c_float)
        call close("gedrückt helle Unterkante", values%edge(2), 0.07_c_float)
        ! Eine negative Breite bleibt ohne Wirkung; der Normalwert gilt weiter.
        call store%set_value(button, STYLE_DISABLED, STYLE_EDGE, 0.0_c_float, 0.0_c_float, -1.0_c_float, 0.0_c_float)
        values = style_effective(store, button, 0, .true.)
        call expect("negative Breite abgewiesen", values%has_edge)
        call close("Breite bleibt", values%edge(3), 1.0_c_float)

        call tree%init(16)
        role = tree%styles%create("button")
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_EDGE, 0.1_c_float, -0.2_c_float, 1.0_c_float, 0.0_c_float)
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        dummy = style_set_role(tree, s, role)
        call expect("Kante in der Maske", iand(tree%style%mask(s), ishft(1, STYLE_EDGE)) == 0)
        tree%style%edge(1:4, s) = [0.2_c_float, -0.4_c_float, 1.0_c_float, 0.0_c_float]
        tree%style%mask(s) = ibset(0, STYLE_EDGE)
        call close("Kante der Überschreibung am Platz", tree%style%edge(2, s), -0.4_c_float)
        call tree%style%reset(s)
        call close("Reset nimmt die Kante", tree%style%edge(1, s), 0.0_c_float)
    end subroutine

    subroutine deco_values()
        ! Zeichnen und Thema: Eigenschaften 11 bis 15 (Verlauf, Fase, Eckwinkel, Farbe, Linie): Vererbung,
        ! Abweisung ungültiger Zahlen, Überschreibung am Platz und Reset.
        type(style_store) :: store
        type(style_values) :: values
        type(element_store) :: tree
        integer :: role, h, s

        call store%init(8)
        role = store%create("tab")
        call store%set_value(role, STYLE_NORMAL, STYLE_GRADIENT, 0.06_c_float, -0.03_c_float, 16.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_NORMAL, STYLE_BEVEL, 0.1_c_float, -0.2_c_float, 1.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_FOCUSED, STYLE_CORNERS, 9.0_c_float, 2.0_c_float, 0.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_FOCUSED, STYLE_CORNER_COLOR, 1.0_c_float, 0.5_c_float, 0.0_c_float, 1.0_c_float)
        call store%set_value(role, STYLE_NORMAL, STYLE_LINE, 1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        values = style_effective(store, role, 0, .false.)
        call expect("Verlauf gesetzt", values%has_deco(1))
        call close("Verlauf oben", values%deco(1, 1), 0.06_c_float)
        call close("Verlauf Zeilen", values%deco(3, 1), 16.0_c_float)
        call close("Fase rechts", values%deco(2, 2), -0.2_c_float)
        call expect("Eckwinkel nur im Fokus", .not. values%has_deco(3))
        call close("Linie", values%deco(1, 5), 1.0_c_float)
        values = style_effective(store, role, UI_FOCUSED + UI_FOCUS_VISIBLE, .false.)
        call expect("Eckwinkel fokussiert", values%has_deco(3))
        call close("Eckwinkel Länge", values%deco(1, 3), 9.0_c_float)
        call close("Eckwinkelfarbe grün", values%deco(2, 4), 0.5_c_float)
        call close("Verlauf bleibt im Fokus", values%deco(1, 1), 0.06_c_float)
        ! Ungültig: Anteil über 1, negative Breite, negative Länge.
        call store%set_value(role, STYLE_DISABLED, STYLE_GRADIENT, 2.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_DISABLED, STYLE_BEVEL, 0.1_c_float, 0.1_c_float, -1.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_DISABLED, STYLE_CORNERS, -9.0_c_float, 2.0_c_float, 0.0_c_float, 0.0_c_float)
        values = style_effective(store, role, 0, .true.)
        call close("Anteil über 1 abgewiesen", values%deco(1, 1), 0.06_c_float)
        call close("negative Breite abgewiesen", values%deco(3, 2), 1.0_c_float)
        call expect("negative Länge abgewiesen", .not. values%has_deco(3))

        ! Text-Effekte sind Eigenschaften 16 bis 22 (Plätze 6 bis 12 in deco); Vererbung wie die übrigen,
        ! negative Breiten und Weichheiten werden abgewiesen, Gewicht und Farben sind frei.
        call store%set_value(role, STYLE_NORMAL, STYLE_TEXT_WEIGHT, 0.02_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_NORMAL, STYLE_TEXT_OUTLINE, 0.04_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_NORMAL, STYLE_TEXT_OUTLINE_COLOR, 1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        call store%set_value(role, STYLE_HOVER, STYLE_TEXT_SHADOW, 0.06_c_float, 0.06_c_float, 0.08_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_FOCUSED, STYLE_TEXT_GLOW, 0.05_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        values = style_effective(store, role, UI_HOVER, .false.)
        call close("Gewicht gesetzt", values%deco(1, 6), 0.02_c_float)
        call close("Umrissbreite gesetzt", values%deco(1, 7), 0.04_c_float)
        call close("Umrissfarbe gesetzt", values%deco(1, 8), 1.0_c_float)
        call close("Schatten im Hover", values%deco(3, 9), 0.08_c_float)
        call expect("Leuchten nur im Fokus", .not. values%has_deco(11))
        values = style_effective(store, role, UI_FOCUSED + UI_FOCUS_VISIBLE, .false.)
        call close("Leuchten im Fokus", values%deco(1, 11), 0.05_c_float)
        call store%set_value(role, STYLE_DISABLED, STYLE_TEXT_OUTLINE, -1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call store%set_value(role, STYLE_DISABLED, STYLE_TEXT_SHADOW, 0.0_c_float, 0.0_c_float, -1.0_c_float, 0.0_c_float)
        values = style_effective(store, role, UI_HOVER, .true.)
        call close("negativer Umriss abgewiesen", values%deco(1, 7), 0.04_c_float)
        call close("negative Weichheit abgewiesen", values%deco(3, 9), 0.08_c_float)

        call tree%init(16)
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        tree%style%edge(5:8, s) = [0.2_c_float, -0.2_c_float, 4.0_c_float, 0.0_c_float]
        tree%style%edge(21, s) = 3.0_c_float
        call close("Verlauf der Überschreibung am Platz", tree%style%edge(6, s), -0.2_c_float)
        call close("Linie der Überschreibung am Platz", tree%style%edge(21, s), 3.0_c_float)
        call tree%style%reset(s)
        call close("Reset nimmt den Verlauf", tree%style%edge(5, s), 0.0_c_float)
        call close("Reset nimmt die Linie", tree%style%edge(21, s), 0.0_c_float)
    end subroutine

    subroutine refresh_marks_changes()
        type(element_store) :: tree
        integer :: h, s, role
        logical :: dummy

        call tree%init(16)
        role = tree%styles%create("button")
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        dummy = style_set_role(tree, s, role)
        call style_refresh(tree)
        tree%style%dirty(s) = .false.
        call style_refresh(tree)
        call expect("Ruhe markiert nichts", .not. tree%style%dirty(s))
        tree%pointer%state(s) = UI_HOVER
        call style_refresh(tree)
        call expect("hover markiert den Kasten", tree%style%dirty(s))
        tree%style%dirty(s) = .false.
        call style_refresh(tree)
        call expect("gleicher Zustand markiert nicht erneut", .not. tree%style%dirty(s))
        tree%pointer%flags(s) = UI_DISABLED
        call style_refresh(tree)
        call expect("deaktiviert markiert", tree%style%dirty(s))
        tree%style%dirty(s) = .false.
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_FILL, 1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float)
        call style_refresh(tree)
        call expect("neuer Stil markiert alle Gestylten", tree%style%dirty(s))
        tree%style%dirty(s) = .false.
        call style_note_change(tree, s)
        call style_refresh(tree)
        call expect("erzwungener Vergleich markiert", tree%style%dirty(s))
    end subroutine

    subroutine font_page_changes()
        ! Ein Themenwechsel kann die Schrift eines Texts auf eine andere Seite legen; das wird als
        ! Zeichenanforderung vorgemerkt (text_overlay holt sie nach dem Layout nach). Ein Kasten erzeugt keine
        ! Vormerkung, eine unveränderte Schrift ebenso wenig, und dasselbe Element steht nur einmal darin.
        type(element_store) :: tree
        integer :: box, text_handle, s, role
        logical :: dummy

        call tree%init(16)
        role = tree%styles%create("body")
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_FONT, 2.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        box = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        text_handle = tree%create(-1, ELEMENT_TEXT, OWNER_WINDOW)
        s = tree%resolve(text_handle)
        dummy = style_set_role(tree, tree%resolve(box), role)
        call expect("Kasten merkt keine Schriftseite vor", tree%style%font_change_count == 0)
        dummy = style_set_role(tree, s, role)
        call expect("Text merkt die neue Schriftseite vor", tree%style%font_change_count == 1)
        call expect("vorgemerkt ist der Text", tree%style%font_changed(1) == s)
        call style_apply_layout(tree, s)
        call expect("gleiche Schrift merkt nicht doppelt vor", tree%style%font_change_count == 1)
        ! Die Zeichenliste leert die Liste nach dem Anfordern; ein weiterer Wechsel wird wieder vorgemerkt.
        tree%style%font_change_count = 0
        call tree%styles%set_value(role, STYLE_NORMAL, STYLE_FONT, 4.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call style_refresh(tree)
        call expect("neuer Wechsel merkt wieder vor", tree%style%font_change_count == 1)
        call expect("Schrift des Texts gewechselt", tree%layout%font(s) == 4)
    end subroutine

    subroutine removal_drops_member()
        type(element_store) :: tree
        integer :: h, s, role
        logical :: dummy

        call tree%init(16)
        role = tree%styles%create("button")
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        dummy = style_set_role(tree, s, role)
        call expect("Mitglied vor dem Entfernen", tree%style%member_count == 1)
        call tree%remove(h)
        call expect("Entfernen nimmt das Mitglied", tree%style%member_count == 0)
        call expect("Rolle am freien Platz zurückgesetzt", tree%style%role(s) == 0)
        ! Wiedervergabe: Der neue Platz ist wieder Mitglied, aber ohne alte Werte.
        h = tree%create(-1, ELEMENT_BOX, OWNER_WINDOW)
        s = tree%resolve(h)
        call expect("neuer Platz ohne Rolle", tree%style%role(s) == 0)
        dummy = style_set_role(tree, s, role)
        call expect("neuer Platz als Mitglied", tree%style%member_count == 1)
    end subroutine

    function int_text(value) result(text)
        integer, intent(in) :: value
        character(len=16) :: text
        write (text, '(i0)') value
    end function

end program ui_style_check
