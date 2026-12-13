! Elementspeicher der Oberfläche. Eigentum an Zeichenmitteln entsteht nur hier, nie durch Übernahme fremder
! Kennungen. Der Speicher hängt an hud%boxes und lebt damit ebenso lange wie die Oberfläche.
module api_ui
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_loc, c_null_ptr, c_ptr
    use :: engine_world, only: hud, shared_text, mouse_values, mouse_now, window_pixels, free_camera_on, &
                              display_scale, ui_scale, ui_units, scale_changed, canvas_width, text_input_wanted
    use :: engine_world, only: scene_pixels, viewport_active
    use :: pixel_canvas, only: pixel_extent, pixel_rectangle
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: api_cursor, only: follow_ui_cursor
    use :: api_report, only: api_step_number
    use :: elements, only: element_store, ELEMENT_FREE, ELEMENT_BOX, ELEMENT_TEXT, ELEMENT_DRAWING, ELEMENT_VIEWPORT, &
                           ELEMENT_CELLS, OWNER_WINDOW
    use :: ui_draw, only: UI_LAYERS
    use :: ui_cells_data, only: cells_hit, CELL_CHARS
    use :: type_faces, only: codes_to_utf8
    use :: ui_layout, only: layout_property, layout_column, set_layout_scroll, layout_clip, layout_transform
    use :: ui_layout_data, only: LAYOUT_SCROLL
    use :: ui_pointer, only: pointer_prepare, pointer_hit, pointer_step, scene_pointer_map
    use :: ui_pointer_data, only: UI_BUTTONS
    use :: engine_world, only: keys_down, keys_before, keys_repeat, pad_now, pad_before, pad_stick
    use :: ui_focus
    use :: ui_focus_data
    use :: ui_style, only: style_set_role
    use :: ui_style_data, only: STYLE_FILL, STYLE_BORDER, STYLE_BORDER_WIDTH, STYLE_RADIUS, STYLE_TEXT, STYLE_PADDING, &
                                STYLE_FONT, STYLE_SIZE, STYLE_SHADOW, STYLE_SHADOW_COLOR, STYLE_EDGE, STYLE_GRADIENT, STYLE_LINE, &
                                STYLE_DECO_FIRST, deco_valid
    use :: ui_pointer_data, only: UI_KEY_MASK, UI_TEXT_MASK, UI_SELECTED, UI_IGNORE, UI_DISABLED, UI_MODAL
    use :: platform, only: set_primary_selection_text
    implicit none
    private
    public :: api_ui_create, api_ui_alive, api_ui_remove, api_ui_reparent, api_ui_set_rect, api_ui_rect_value
    public :: api_ui_text, api_ui_set_text_edit, api_ui_clear_text_edit, api_ui_text_edit, api_ui_set_text_composition
    public :: api_ui_text_caret, api_ui_text_anchor
    public :: api_ui_set_text_colors, api_ui_text_caret_x, api_ui_text_index_at, api_ui_text_caret_value
    public :: ui_caret_area
    public :: api_ui_visual, api_ui_parent, api_ui_owner, api_ui_count, api_ui_at, api_ui_set_text, api_ui_report
    public :: api_ui_element_kind, api_ui_element_font, api_ui_element_font_size, api_ui_element_wrap, api_ui_element_rotation
    public :: api_ui_element_clip, api_ui_element_scroll, api_ui_element_scroll_value, api_ui_element_hidden
    public :: api_ui_set_layer
    public :: api_ui_layout, api_ui_set_layout_property, api_ui_set_column, api_ui_set_scroll, api_ui_set_clip, api_ui_content_value
    public :: api_ui_surface_width, api_ui_surface_height, api_ui_root_surface, api_set_ui_in_scene
    public :: step_ui_pointer, api_ui_set_pointer, api_ui_state, api_ui_hit, api_ui_raise
    public :: api_ui_pointer_cursor
    public :: api_ui_visible_rect, api_ui_available, api_ui_hover, api_ui_pointer_shape, api_ui_element_role
    public :: api_ui_event_count, api_ui_event_int, api_ui_event_value, api_ui_consumed, api_ui_wheel_x
    public :: api_ui_set_focus_options, api_ui_set_focus_neighbor, api_ui_focus, api_ui_focused, api_ui_focus_scope
    public :: api_ui_focus_release, api_ui_focus_push, api_ui_focus_pop, api_ui_focus_repeat, api_ui_shortcut
    public :: api_ui_style_role, api_ui_set_style_value, api_ui_set_element_style, api_ui_set_element_style_property
    public :: api_ui_set_element_selected
    public :: api_ui_units, api_ui_set_units, api_ui_scale, api_ui_set_scale, api_ui_display_scale, api_ui_scale_changed
    public :: api_ui_set_text_scale, api_ui_text_scale
    public :: api_ui_cells_configure, api_ui_cells_columns, api_ui_cells_rows
    public :: api_ui_cells_codes, api_ui_cells_fore, api_ui_cells_back, api_ui_cells_row_back, api_ui_cells_hidden
    public :: api_ui_cells_column_chars, api_ui_cells_column_gap, api_ui_cells_row_height
    public :: api_ui_cells_changed, api_ui_cells_geometry_changed, api_ui_cells_set_scroll, api_ui_cells_scroll_value
    public :: api_ui_cells_hit, api_ui_set_cell, api_ui_set_cell_column, api_ui_set_cell_row_height
    public :: api_ui_set_cell_column_hidden, api_ui_set_cells_background
    public :: api_ui_set_cell_palette, api_ui_cell_palette_value
    real(c_float) :: current_wheel_x = 0
contains
    logical(c_bool) function api_set_ui_in_scene(last_layer) result(ok)
        integer(c_int), intent(in) :: last_layer
        ok=last_layer>=-1 .and. last_layer<UI_LAYERS
        if (ok) hud%scene_layer=last_layer
    end function

    function main_pointer_map() result(mapping)
        type(scene_pointer_map) :: mapping
        integer :: target(2), extent(2), rectangle(4)
        real(c_float) :: scale, unused_point(2)

        if (hud%scene_layer < 0 .or. scene_pixels(3) == 0 .or. any(viewport_active)) return
        target = max(1, nint([canvas_width / CANVAS_HEIGHT, 1.0_c_float] * window_pixels))
        extent = pixel_extent(scene_pixels, target)
        rectangle = pixel_rectangle(extent, target, scene_pixels(3))
        call pointer_point(unused_point, scale)
        mapping%last_layer = hud%scene_layer
        mapping%extent = real(extent, c_float)
        mapping%origin = real(rectangle(1:2), c_float) / scale
        mapping%pixels_per_unit = mapping%extent * scale / rectangle(3:4)
    end function

    subroutine step_ui_pointer(wheel_x, clicks)
        real(c_float), intent(in) :: wheel_x
        integer, intent(in) :: clicks(UI_BUTTONS)
        real(c_float) :: point(2), unit_scale
        current_wheel_x = wheel_x
        ! Keine neue Allokation und kein Layoutweg ohne Elementspeicher.
        if (hud%boxes%elements%capacity == 0) return
        call hud%layout_elements()
        ! Der Zeiger kommt in Bildpunkten; der Trefftest rechnet in der Einheit der Oberfläche.
        call pointer_point(point, unit_scale)
        call pointer_step(hud%boxes%elements, point, mouse_values(1:2), unit_scale, mouse_now, clicks, &
                          [wheel_x, mouse_values(5)], free_camera_on, mapping=main_pointer_map())
        call focus_step(hud%boxes%elements, keys_down, keys_before, pad_now, pad_before, pad_stick, free_camera_on, &
                        keys_repeat)
        ! Nimmt ein Skript Text an (ein Textfeld, der Skripteditor oder eine Konsole hat den Fokus), gehören
        ! unveränderte Tasten dem Text. Die Maske „Text“ (4) lässt actions.fnl Einzeltasten ohne Umschalter ruhen;
        ! Kürzel mit Umschalter und Rohabfragen lesen weiter. Ohne text_input_wanted bleibt der Stand 0.
        if (text_input_wanted .and. .not. free_camera_on) &
            hud%boxes%elements%pointer%consumed = ior(hud%boxes%elements%pointer%consumed, UI_TEXT_MASK)
        call follow_ui_cursor(hud%boxes%elements%pointer%shape)
        ! Marke der Textfelder blinkt nach dem Schrittzähler (30 Schritte an, 30 aus), damit Fotos wiederholbar sind.
        hud%boxes%elements%text_edit%blink_on = mod(api_step_number() / 30, 2) == 0
    end subroutine

    ! Fokusabfragen und Fokussetzer führen das Layout und die Vorbereitung nach, aber nur, wenn sich seit der
    ! letzten Vorbereitung etwas geändert hat; sonst kostete jede Abfrage von focused-element einen Durchgang über
    ! den ganzen Baum.
    subroutine prepare_focus()
        if (hud%boxes%elements%focus_prepared_revision == hud%boxes%elements%focus_revision) return
        call hud%layout_elements()
        call focus_prepare(hud%boxes%elements)
        hud%boxes%elements%focus_prepared_revision = hud%boxes%elements%focus_revision
    end subroutine

    subroutine api_ui_set_focus_options(handle, flags)
        integer(c_int), intent(in) :: handle, flags
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. flags < 0 .or. flags > 63) return
        if (hud%boxes%elements%focus%flags(s) == int(flags)) return
        hud%boxes%elements%focus%flags(s) = int(flags)
        call hud%boxes%elements%note_focus_change()
    end subroutine

    subroutine api_ui_set_focus_neighbor(handle, direction, neighbor)
        integer(c_int), intent(in) :: handle, direction, neighbor
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. direction < 1 .or. direction > 4) return
        if (neighbor /= -1) then
            if (hud%boxes%elements%resolve(int(neighbor)) == 0) return
        end if
        hud%boxes%elements%focus%neighbors(direction, s) = int(neighbor)
    end subroutine

    function api_ui_focus(handle) result(ok)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: ok
        call prepare_focus()
        ok = logical(focus_set(hud%boxes%elements, int(handle)), c_bool)
        if (handle == -1) hud%boxes%elements%focus%active = -1
    end function

    subroutine api_ui_focus_release()
        call prepare_focus()
        call focus_release(hud%boxes%elements)
    end subroutine

    function api_ui_focused() result(handle)
        integer(c_int) :: handle
        call prepare_focus()
        handle = int(hud%boxes%elements%focus%current, c_int)
    end function

    ! -1: aktiver Bereich; sonst nächster äußerer Bereich. Am Stapelrand endet die Suche.
    function api_ui_focus_scope(handle) result(scope)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: scope
        integer :: s, boundary, p
        call prepare_focus()
        scope = -1
        boundary = focus_boundary(hud%boxes%elements)
        if (handle == -1) then
            scope = int(hud%boxes%elements%focus%active, c_int)
            if (scope == -1) scope = int(hud%boxes%elements%handle_of(boundary), c_int)
            return
        end if
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. s == boundary) return
        p = hud%boxes%elements%parent(s)
        if (p /= 0) scope = int(hud%boxes%elements%handle_of(hud%boxes%elements%focus%scope(p)), c_int)
    end function

    function api_ui_focus_push(handle) result(ok)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: ok
        call prepare_focus()
        ok = logical(focus_push(hud%boxes%elements, int(handle), .false.), c_bool)
    end function

    subroutine api_ui_focus_pop()
        call prepare_focus()
        ! Automatische Modalbereiche schließen über hidden/remove/modal=false, nicht über pop.
        associate(f => hud%boxes%elements%focus)
            if (f%stack_count == 0) return
            if (f%automatic(f%stack_count)) return
        end associate
        call focus_pop(hud%boxes%elements)
    end subroutine

    subroutine api_ui_focus_repeat(delay, interval, threshold)
        integer(c_int), intent(in) :: delay, interval
        real(c_float), intent(in) :: threshold
        if (delay < 1 .or. delay > 3600 .or. interval < 1 .or. interval > 3600) return
        if (.not. (threshold > 0 .and. threshold < 1)) return
        hud%boxes%elements%focus%delay = int(delay)
        hud%boxes%elements%focus%interval = int(interval)
        hud%boxes%elements%focus%threshold = threshold
        hud%boxes%elements%focus%repeat_age = 0
        hud%boxes%elements%focus%repeat_direction = 0
    end subroutine

    subroutine api_ui_shortcut(handle, index, mods)
        integer(c_int), intent(in) :: handle, index, mods
        integer :: s, i
        if (free_camera_on) return
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. index < 1) return
        ! Nur der aktive Bereich oder seine äußeren Bereiche dürfen ein Kürzel melden.
        i = int(api_ui_focus_scope(-1_c_int))
        do while (i >= 0)
            if (i == handle) then
                call focus_key(hud%boxes%elements, UI_SHORTCUT_EVENT, int(handle), int(index), int(mods))
                hud%boxes%elements%pointer%consumed = ior(hud%boxes%elements%pointer%consumed, UI_KEY_MASK)
                return
            end if
            i = int(api_ui_focus_scope(int(i, c_int)))
        end do
    end subroutine

    ! Zeigerflags, von denen die Fokusvorbereitung abhängt (ignore, disabled sperren den Teilbaum, modal ist eine
    ! Fokussperre), melden sich dort; reine Treffer-, Zieh-, Ablage-, Rad- und Fangflags bereiten
    ! nur den Zeiger neu vor, damit ein Hover nicht je Schritt den Fokusbaum vorbereitet.
    subroutine api_ui_set_pointer(handle, flags, cursor)
        integer(c_int), intent(in) :: handle, flags, cursor
        integer :: s, old_flags
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (flags < 0 .or. flags > 255 .or. cursor < 0 .or. cursor > 7) return
        if (hud%boxes%elements%pointer%flags(s) == int(flags) .and. &
            hud%boxes%elements%pointer%cursor(s) == int(cursor)) return
        old_flags = hud%boxes%elements%pointer%flags(s)
        hud%boxes%elements%pointer%flags(s) = int(flags)
        hud%boxes%elements%pointer%cursor(s) = int(cursor)
        if (iand(ieor(old_flags, int(flags)), UI_IGNORE + UI_DISABLED + UI_MODAL) /= 0) then
            call hud%boxes%elements%note_focus_change()
        else
            call hud%boxes%elements%note_change()
        end if
    end subroutine

    ! Die eingestellte Zeigerform eines Elements (0 Standard … 7 Verschieben), -1 bei ungültiger Kennung. Ein
    ! Orakel für Teiler und Fenstergriffe braucht die Form, ohne den Systemzeiger zu fragen (der im Bild fehlt).
    function api_ui_pointer_cursor(handle) result(cursor)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: cursor
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) then
            cursor = -1_c_int
        else
            cursor = int(hud%boxes%elements%pointer%cursor(s), c_int)
        end if
    end function

    ! Befehlskanal und Orakel: das Rechteck, in dem das Element tatsächlich zu treffen ist (mit Bildlauf der Vorfahren
    ! verschoben und von deren Ausschnitten beschnitten), Komponente 0 bis 3 als x, y, Breite, Höhe in der Einheit der
    ! Oberfläche; 0 bei ungültiger Kennung. Das Layout wird vorher nachgeführt.
    function api_ui_visible_rect(handle, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float) :: value
        integer :: s
        real(c_float) :: box(4)
        value = 0.0_c_float
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. component < 0 .or. component > 3) return
        call hud%layout_elements()
        call pointer_prepare(hud%boxes%elements)
        box = hud%boxes%elements%pointer%visible_rect(:, s)
        if (component < 2) then
            value = box(component + 1)
        else
            value = max(0.0_c_float, box(component + 1) - box(component - 1))
        end if
    end function

    ! Ob das Element erreichbar ist: weder es noch ein Vorfahr ausgeblendet, deaktiviert oder ignoriert.
    function api_ui_available(handle) result(ok)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: ok
        integer :: s
        ok = .false.
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call hud%layout_elements()
        call pointer_prepare(hud%boxes%elements)
        ok = logical(hud%boxes%elements%pointer%available(s), c_bool)
    end function

    ! Das Element unter dem Zeiger im letzten Eingabeschritt, -1 ohne.
    function api_ui_hover() result(handle)
        integer(c_int) :: handle
        handle = int(hud%boxes%elements%pointer%hover, c_int)
        if (hud%boxes%elements%resolve(int(handle)) == 0) handle = -1_c_int
    end function

    ! Die Zeigerform, die der letzte Eingabeschritt gewählt hat (0 Standard … 7 Verschieben).
    function api_ui_pointer_shape() result(form)
        integer(c_int) :: form
        form = int(hud%boxes%elements%pointer%shape, c_int)
    end function

    ! Name der Stilrolle des Elements (leer ohne Rolle oder bei ungültiger Kennung).
    function api_ui_element_role(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: s, role
        address = shared_text('')
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        role = hud%boxes%elements%style%role(s)
        if (role < 1 .or. role > hud%boxes%elements%styles%count) return
        if (.not. allocated(hud%boxes%elements%styles%roles(role)%name)) return
        address = shared_text(hud%boxes%elements%styles%roles(role)%name)
    end function

    function api_ui_state(handle) result(state)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: state
        integer :: s
        state = 0
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) state = int(hud%boxes%elements%pointer%state(s), c_int)
    end function

    function api_ui_hit(root, x, y) result(handle)
        integer(c_int), intent(in) :: root
        real(c_float), intent(in) :: x, y
        integer(c_int) :: handle
        handle = -1
        if (.not. all(abs([x, y]) <= huge(x))) return
        call hud%layout_elements()
        call pointer_prepare(hud%boxes%elements)
        handle = int(pointer_hit(hud%boxes%elements, [x, y], int(root), mapping=main_pointer_map()), c_int)
    end function

    subroutine api_ui_raise(handle)
        integer(c_int), intent(in) :: handle
        integer :: s
        logical :: moved
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call hud%boxes%elements%preorder()
        s = hud%boxes%elements%root(s)
        if (s == hud%boxes%elements%last_root) return
        moved = hud%boxes%elements%reparent(hud%boxes%elements%handle_of(s), -1, -1)
    end subroutine

    function api_ui_event_count() result(count)
        integer(c_int) :: count
        count = int(hud%boxes%elements%pointer%event_count, c_int)
    end function

    function api_ui_event_int(index, field) result(value)
        integer(c_int), intent(in) :: index, field
        integer(c_int) :: value
        value = -1
        if (index < 0 .or. index >= hud%boxes%elements%pointer%event_count) return
        associate(e => hud%boxes%elements%pointer%events(index + 1))
            select case (field)
            case (0)
                value = int(e%kind, c_int)
            case (1)
                value = int(e%target, c_int)
            case (2)
                value = int(e%related, c_int)
            case (3)
                value = int(e%button, c_int)
            case (4)
                value = int(e%key, c_int)
            case (5)
                value = int(e%mods, c_int)
            end select
        end associate
    end function

    function api_ui_event_value(index, field) result(value)
        integer(c_int), intent(in) :: index, field
        real(c_float) :: value
        value = 0
        if (index < 0 .or. index >= hud%boxes%elements%pointer%event_count) return
        associate(e => hud%boxes%elements%pointer%events(index + 1))
            select case (field)
            case (0:1)
                value = e%point(field + 1)
            case (2:3)
                value = e%motion(field - 1)
            case (4:5)
                value = e%wheel(field - 3)
            end select
        end associate
    end function

    function api_ui_consumed() result(mask)
        integer(c_int) :: mask
        mask = int(hud%boxes%elements%pointer%consumed, c_int)
    end function

    function api_ui_wheel_x() result(value)
        real(c_float) :: value
        value = current_wheel_x
    end function

    ! Einheit der Oberfläche und Skalierung. ui_scale ist die Wahl des Nutzers; die Einheit dp bekommt davon mal
    ! der Bildschirmskalierung ihre Bildpunkte je Einheit.
    function api_ui_units() result(units)
        integer(c_int) :: units
        units = int(ui_units, c_int)
    end function api_ui_units

    subroutine api_ui_set_units(units)
        integer(c_int), intent(in) :: units
        if (units < 0 .or. units > 2) return
        ui_units = int(units)
        call hud%set_ui_metrics(ui_units, display_scale * ui_scale)
    end subroutine api_ui_set_units

    ! Die Skalierung der Einheit dp: Bildschirmskalierung mal Wahl des Nutzers.
    function api_ui_scale() result(scale)
        real(c_float) :: scale
        scale = display_scale * ui_scale
    end function api_ui_scale

    subroutine api_ui_set_scale(scale)
        real(c_float), intent(in) :: scale
        if (.not. (scale > 0.0_c_float .and. scale <= 64.0_c_float)) return
        ui_scale = scale
        call hud%set_ui_metrics(ui_units, display_scale * ui_scale)
    end subroutine api_ui_set_scale

    ! Faktor der Textgröße aller Textelemente von ui (0,5 bis 4, endlich; Vorgabe 1). Anders
    ! als ui_set_scale wirkt er in jeder Einheit, also auch auf der 720er-Zeichenfläche der Spiele, und vergrößert nur
    ! Texte; ihre Behälter legen sich nach dem Layout neu um. Falsch bei ungültigem Wert, dann bleibt der Stand.
    function api_ui_set_text_scale(scale) result(ok)
        real(c_float), intent(in) :: scale
        logical(c_bool) :: ok
        ok = scale >= 0.5_c_float .and. scale <= 4.0_c_float
        if (.not. ok) return
        call hud%boxes%elements%set_text_scale(scale)
    end function api_ui_set_text_scale

    function api_ui_text_scale() result(scale)
        real(c_float) :: scale
        scale = hud%boxes%elements%text_scale
    end function api_ui_text_scale

    function api_ui_display_scale() result(scale)
        real(c_float) :: scale
        scale = display_scale
    end function api_ui_display_scale

    ! Ob sich die Bildschirmskalierung seit dem letzten Lesen geändert hat; das Lesen nimmt das Ereignis zurück.
    function api_ui_scale_changed() result(changed)
        logical(c_bool) :: changed
        changed = logical(scale_changed, c_bool)
        scale_changed = .false.
    end function api_ui_scale_changed

    ! Punkt des Zeigers in der Einheit der Oberfläche und der Faktor dieser Einheit auf Bildpunkte.
    subroutine pointer_point(point, unit_scale)
        real(c_float), intent(out) :: point(2), unit_scale
        select case (ui_units)
        case (1)
            unit_scale = max(display_scale * ui_scale, 1.0e-6_c_float)
            point = mouse_values(3:4) / unit_scale
        case (2)
            unit_scale = 1.0_c_float
            point = mouse_values(3:4)
        case default
            unit_scale = max(window_pixels / 720.0_c_float, 1.0e-6_c_float)
            point = mouse_values(6:7)
        end select
    end subroutine pointer_point

    ! Legt eine Stilrolle an oder liefert ihre Nummer (ab 1); 0 ohne Platz. Der Name ist der Name des Themas.
    function api_ui_style_role(name) result(role)
        character(len=*), intent(in) :: name
        integer(c_int) :: role
        call hud%boxes%elements%init()
        role = int(hud%boxes%elements%styles%create(name), c_int)
    end function api_ui_style_role

    subroutine api_ui_set_style_value(role, state, property, a, b, c, d)
        integer(c_int), intent(in) :: role, state, property
        real(c_float), intent(in) :: a, b, c, d
        call hud%boxes%elements%init()
        call hud%boxes%elements%styles%set_value(int(role), int(state), int(property), a, b, c, d)
    end subroutine api_ui_set_style_value

    ! Rolle eines Elements; 0 nimmt sie zurück. Ihre Layoutangaben (Padding, Schrift, Größe) gelten, soweit das
    ! Skript sie nicht selbst gesetzt hat.
    subroutine api_ui_set_element_style(handle, role)
        integer(c_int), intent(in) :: handle, role
        integer :: s, v
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (role == 0) then
            call clear_role(hud%boxes%elements, s)
            v = hud%boxes%box_slot(hud%boxes%elements%visual(s))
            if (v /= 0) call hud%boxes%set_box_pen(v, hud%boxes%box_pen(v))
            return
        end if
        if (.not. style_set_role(hud%boxes%elements, s, int(role))) return
        ! Die Rolle kann Schrift und Größe als Vorgabe gesetzt haben; Zeichen auf Abruf nachholen.
        call ensure_element_text(s)
    end subroutine api_ui_set_element_style

    ! Ein Wert am Element, der den Stil überschreibt (property STYLE_*); beim Zeichnen gilt er nach dem Stil.
    subroutine api_ui_set_element_style_property(handle, property, a, b, c, d)
        integer(c_int), intent(in) :: handle, property
        real(c_float), intent(in) :: a, b, c, d
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (property < 0 .or. property > STYLE_LINE) return
        if (.not. all(abs([a, b, c, d]) <= huge(a))) return
        associate (style => hud%boxes%elements%style, e => hud%boxes%elements)
            select case (int(property))
            case (STYLE_FILL)
                style%fill(:, s) = [a, b, c, d]
            case (STYLE_BORDER)
                style%border(:, s) = [a, b, c, d]
            case (STYLE_BORDER_WIDTH)
                if (a < 0.0_c_float) return
                style%border_width(s) = a
            case (STYLE_RADIUS)
                style%radius(:, s) = max([a, b, c, d], 0.0_c_float)
            case (STYLE_TEXT)
                style%text(:, s) = [a, b, c, d]
            case (STYLE_PADDING)
                if (any([a, b, c, d] < 0.0_c_float)) return
                style%padding(:, s) = [a, b, c, d]
                e%layout%padding(:, s) = [a, b, c, d]
                call e%invalidate(s)
            case (STYLE_FONT)
                if (a < 0.0_c_float) return
                style%font(s) = nint(a)
                e%layout%font(s) = nint(a)
                e%layout%text(s)%dirty = .true.
                call e%invalidate(s)
            case (STYLE_SIZE)
                if (a <= 0.0_c_float) return
                style%size(s) = a
                e%layout%size(s) = a
                e%layout%text(s)%dirty = .true.
                call e%invalidate(s)
            case (STYLE_SHADOW)
                style%shadow(:, s) = [a, b, c, d]
            case (STYLE_SHADOW_COLOR)
                style%shadow_color(:, s) = [a, b, c, d]
            case (STYLE_EDGE)
                if (c < 0.0_c_float) return
                style%edge(1:4, s) = [a, b, c, d]
            case (STYLE_GRADIENT:STYLE_LINE)
                if (.not. deco_valid(int(property), a, b, c, d)) return
                style%edge(4 * (int(property) - STYLE_DECO_FIRST) + 5:4 * (int(property) - STYLE_DECO_FIRST) + 8, s) = [a, b, c, d]
            end select
            style%mask(s) = ibset(style%mask(s), int(property))
            style%layout_set(s) = ibset(style%layout_set(s), int(property))
            style%seen(s) = -1
            style%dirty(s) = .true.
        end associate
        if (int(property) == STYLE_FONT) call ensure_element_text(s)
    end subroutine api_ui_set_element_style_property

    ! Ob das Element als gewählt gilt (Zustand selected des Stils); das Skript setzt es.
    subroutine api_ui_set_element_selected(handle, selected)
        integer(c_int), intent(in) :: handle
        logical(c_bool), intent(in) :: selected
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (selected) then
            hud%boxes%elements%pointer%state(s) = ior(hud%boxes%elements%pointer%state(s), UI_SELECTED)
        else
            hud%boxes%elements%pointer%state(s) = iand(hud%boxes%elements%pointer%state(s), not(UI_SELECTED))
        end if
        hud%boxes%elements%style%seen(s) = -1
        hud%boxes%elements%style%dirty(s) = .true.
    end subroutine api_ui_set_element_selected

    ! Nimmt eine Rolle von einem Element zurück.
    subroutine clear_role(tree, s)
        type(element_store), intent(inout) :: tree
        integer, intent(in) :: s
        if (tree%style%role(s) == 0) return
        call tree%style%drop_member(s)
        call tree%style%reset(s)
    end subroutine clear_role

    function api_ui_create(parent, kind, owner) result(handle)
        integer(c_int), intent(in) :: parent, kind, owner
        integer(c_int) :: handle
        integer :: s, v
        handle = int(hud%boxes%elements%create(int(parent), int(kind), int(owner)), c_int)
        if (handle < 0) return
        s = hud%boxes%elements%resolve(int(handle))
        v = -1
        select case (kind)
        case (ELEMENT_BOX, ELEMENT_TEXT)
            v = hud%boxes%create_box(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
            call hud%boxes%set_box_owner(v, hud%boxes%elements%owner(s) == OWNER_WINDOW, .true., s)
            if (kind == ELEMENT_TEXT .and. v >= 0) &
                call hud%boxes%set_box_text(hud%boxes%box_slot(v), 0.0_c_float, 0.0_c_float, '')
        case (ELEMENT_DRAWING)
            v = hud%boxes%create_drawing(0, 0)
            call hud%boxes%set_drawing_owner(v, hud%boxes%elements%owner(s) == OWNER_WINDOW, .true.)
        case (ELEMENT_CELLS)
            v = hud%boxes%create_cells(s)
            if (v >= 0) call hud%boxes%set_cells_owner(v, hud%boxes%elements%owner(s) == OWNER_WINDOW)
        end select
        if (kind /= ELEMENT_FREE .and. kind /= ELEMENT_VIEWPORT .and. v < 0) then
            call hud%boxes%remove_element(int(handle))
            handle = -1
            return
        end if
        hud%boxes%elements%visual(s) = v
    end function api_ui_create

    function api_ui_alive(handle) result(alive)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: alive
        alive = logical(hud%boxes%elements%resolve(int(handle)) /= 0, c_bool)
    end function api_ui_alive

    subroutine api_ui_remove(handle)
        integer(c_int), intent(in) :: handle
        call hud%boxes%remove_element(int(handle))
    end subroutine api_ui_remove

    function api_ui_reparent(handle, parent, before) result(ok)
        integer(c_int), intent(in) :: handle, parent, before
        logical(c_bool) :: ok
        ok = logical(hud%boxes%elements%reparent(int(handle), int(parent), int(before)), c_bool)
    end function api_ui_reparent

    subroutine api_ui_set_rect(handle, x, y, width, height)
        integer(c_int), intent(in) :: handle
        real(c_float), intent(in) :: x, y, width, height
        integer :: s, v
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (.not. all(abs([x,y,width,height]) <= huge(x))) return
        if (width < 0 .or. height < 0) return
        if (all(hud%boxes%elements%rect(:,s) == [x,y,width,height])) return
        hud%boxes%elements%rect(:,s) = [x,y,width,height]
        call hud%boxes%elements%invalidate(s)
        v = hud%boxes%box_slot(hud%boxes%elements%visual(s))
        select case (hud%boxes%elements%kind(s))
        case (ELEMENT_BOX, ELEMENT_TEXT)
            if (v /= 0) call hud%boxes%set_element_rect(v, [x,y,width,height])
        case (ELEMENT_CELLS)
            call hud%boxes%cells_update(int(handle))
        end select
    end subroutine api_ui_set_rect

    function api_ui_rect_value(handle, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float) :: value
        integer :: s
        real(c_float) :: offset(2), clip(4)
        value = 0
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. component < 0 .or. component > 3) return
        call hud%layout_elements()
        value = hud%boxes%elements%rect(component+1,s)
        if (component < 2) then
            call layout_transform(hud%boxes%elements, hud%boxes%elements%layout%scroll_parent(s), offset, clip)
            value = value + offset(component+1)
        end if
    end function api_ui_rect_value

    function api_ui_visual(handle) result(visual)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: visual
        integer :: s
        visual = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        visual = int(hud%boxes%elements%visual(s), c_int)
        if (hud%boxes%elements%kind(s) == ELEMENT_DRAWING) then
            if (hud%boxes%drawing_slot(int(visual)) == 0) visual = -1
        else if (hud%boxes%elements%kind(s) == ELEMENT_CELLS) then
            if (hud%boxes%cells_slot(int(visual)) == 0) visual = -1
        else
            if (hud%boxes%box_slot(int(visual)) == 0) visual = -1
        end if
    end function api_ui_visual

    function api_ui_parent(handle) result(parent)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: parent
        integer :: s
        parent = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) parent = int(hud%boxes%elements%handle_of(hud%boxes%elements%parent(s)), c_int)
    end function api_ui_parent

    function api_ui_owner(handle) result(owner)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: owner
        integer :: s
        owner = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) owner = int(hud%boxes%elements%owner(s), c_int)
    end function api_ui_owner

    function api_ui_count() result(count)
        integer(c_int) :: count
        count = int(hud%boxes%elements%count, c_int)
    end function api_ui_count

    function api_ui_at(index) result(handle)
        integer(c_int), intent(in) :: index
        integer(c_int) :: handle
        handle = -1
        if (index < 0 .or. index >= hud%boxes%elements%count) return
        call hud%boxes%elements%preorder()
        handle = int(hud%boxes%elements%handle_of(hud%boxes%elements%order(index+1)), c_int)
    end function api_ui_at

    ! Art eines Elements: 0 free, 1 box, 2 text, 3 drawing, 4 viewport, 5 cells; -1 bei ungültiger Kennung.
    ! Leser für das Typografie-Orakel (Zeilenlage und Schriftgrößen), ohne den Baum zu verändern.
    function api_ui_element_kind(handle) result(kind)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: kind
        integer :: s
        kind = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) kind = int(hud%boxes%elements%kind(s), c_int)
    end function api_ui_element_kind

    ! Schriftkennung eines Elements (0 ohne Schrift, etwa ohne Rolle und ausdrückliche Angabe); -1 ungültig.
    function api_ui_element_font(handle) result(font)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: font
        integer :: s
        font = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) font = int(hud%boxes%elements%layout%font(s), c_int)
    end function api_ui_element_font

    ! Schriftgröße eines Elements in Einheiten der Oberfläche (0 ohne Angabe); -1 bei ungültiger Kennung.
    function api_ui_element_font_size(handle) result(size)
        integer(c_int), intent(in) :: handle
        real(c_float) :: size
        integer :: s
        size = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) size = hud%boxes%elements%layout%size(s)
    end function api_ui_element_font_size

    ! Ob ein Text umbrochen wird (Vorgabe aus); das Typografie-Orakel prüft nur einzeilige Beschriftungen.
    function api_ui_element_wrap(handle) result(wrap)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: wrap
        integer :: s
        wrap = .false.
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) wrap = logical(hud%boxes%elements%layout%wrap(s), c_bool)
    end function api_ui_element_wrap

    ! Drehung eines Textelements um 90° (0 keine, 1 gegen den Uhrzeigersinn, 2 im Uhrzeigersinn); -1 ungültig.
    function api_ui_element_rotation(handle) result(rotation)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: rotation
        integer :: s
        rotation = -1
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) rotation = int(hud%boxes%elements%layout%rotation(s), c_int)
    end function api_ui_element_rotation

    subroutine api_ui_set_text(handle, text)
        integer(c_int), intent(in) :: handle
        character(len=*), intent(in) :: text
        integer :: s, v
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        ! Fortran vergleicht Zeichenketten ungleicher Länge mit Leerzeichen aufgefüllt; ohne die Längenprobe gälte
        ! „(+“ gleich „(+ “ und ein angehängtes Leerzeichen ginge verloren (etwa in der Eingabezeile einer Konsole).
        if (allocated(hud%boxes%elements%layout%text(s)%source)) then
            if (len(hud%boxes%elements%layout%text(s)%source) == len(text)) then
                if (hud%boxes%elements%layout%text(s)%source == text) return
            end if
        end if
        hud%boxes%elements%layout%text(s)%source = text
        hud%boxes%elements%layout%text(s)%dirty = .true.
        call hud%ensure_font_text(text_font(s), text)
        call hud%boxes%elements%invalidate(s)
        v = hud%boxes%box_slot(hud%boxes%elements%visual(s))
        if (v /= 0) call hud%boxes%set_box_text(v, hud%boxes%elements%rect(1,s), hud%boxes%elements%rect(2,s), text)
    end subroutine api_ui_set_text

    ! Die Zeichen des Texts in der Schrift des Elements anfordern (Zeichen auf Abruf). Ein Schriftwechsel ohne
    ! diesen Schritt ließe Maße und Zeichnung mit einem unvollständigen Glyphenstand rechnen; die fehlenden Zeichen
    ! zählten nicht mit, der Text wäre zu schmal.
    subroutine ensure_element_text(s)
        integer, intent(in) :: s
        if (s < 1 .or. s > hud%boxes%elements%used) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        if (hud%boxes%elements%layout%font(s) < 1) return
        if (.not. allocated(hud%boxes%elements%layout%text(s)%source)) return
        call hud%ensure_font_text(text_font(s), hud%boxes%elements%layout%text(s)%source)
    end subroutine ensure_element_text

    ! Schrift, in der das Element s gesetzt wird.
    integer function text_font(s) result(font)
        integer, intent(in) :: s
        font = hud%boxes%elements%layout%font(s)
    end function text_font

    ! Der Quelltext eines Textelements im gemeinsamen Puffer (leer bei fremder Art oder ungültiger Kennung).
    function api_ui_text(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: s
        address = shared_text('')
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (.not. allocated(hud%boxes%elements%layout%text(s)%source)) return
        address = shared_text(hud%boxes%elements%layout%text(s)%source)
    end function

    ! Bearbeitungsstand eines Textelements: Schreibmarke und Anker der Markierung als Bytepositionen (0 bis Länge),
    ! auf Zeichengrenzen gezogen. Eine Markierung in der Auswahl geht zusätzlich in die Auswahl der Zwischenablage
    ! unter Linux (primary selection), wie es dort üblich ist; das leere Ergebnis lässt den alten Stand stehen.
    subroutine api_ui_set_text_edit(handle, caret, anchor)
        integer(c_int), intent(in) :: handle, caret, anchor
        integer :: s, first, last
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        if (.not. allocated(hud%boxes%elements%layout%text(s)%source)) return
        associate (source => hud%boxes%elements%layout%text(s)%source)
            hud%boxes%elements%text_edit%caret(s) = snap_offset(source, int(caret))
            hud%boxes%elements%text_edit%anchor(s) = snap_offset(source, int(anchor))
            hud%boxes%elements%text_edit%editing(s) = .true.
            call hud%boxes%elements%text_edit%add(s)
            first = min(hud%boxes%elements%text_edit%anchor(s), hud%boxes%elements%text_edit%caret(s))
            last = max(hud%boxes%elements%text_edit%anchor(s), hud%boxes%elements%text_edit%caret(s))
            if (last > first) call set_primary_selection_text(source(first + 1:last))
        end associate
    end subroutine

    subroutine api_ui_clear_text_edit(handle)
        integer(c_int), intent(in) :: handle
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        ! Der Platz bleibt in der Liste, bis der Zeichenweg die Marken im Kasten abgeräumt hat und ihn austrägt.
        hud%boxes%elements%text_edit%editing(s) = .false.
        hud%boxes%elements%text_edit%composition_length(s) = 0
    end subroutine

    function api_ui_text_caret(handle) result(caret)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: caret
        integer :: s
        caret = 0
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) caret = int(hud%boxes%elements%text_edit%caret(s), c_int)
    end function

    function api_ui_text_anchor(handle) result(anchor)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: anchor
        integer :: s
        anchor = 0
        s = hud%boxes%elements%resolve(int(handle))
        if (s /= 0) anchor = int(hud%boxes%elements%text_edit%anchor(s), c_int)
    end function

    function api_ui_text_edit(handle) result(editing)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: editing
        integer :: s
        editing = .false.
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        editing = logical(hud%boxes%elements%text_edit%editing(s), c_bool)
    end function

    ! Spanne des IME-Vorschlags im Text (Bytes) für die Unterstreichung; Länge 0 löscht sie.
    subroutine api_ui_set_text_composition(handle, first, length)
        integer(c_int), intent(in) :: handle, first, length
        integer :: s, n
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        if (.not. allocated(hud%boxes%elements%layout%text(s)%source)) return
        n = len(hud%boxes%elements%layout%text(s)%source)
        hud%boxes%elements%text_edit%composition_start(s) = max(0, min(int(first), n))
        hud%boxes%elements%text_edit%composition_length(s) = max(0, min(int(length), n - &
            hud%boxes%elements%text_edit%composition_start(s)))
    end subroutine

    subroutine api_ui_set_text_colors(handle, caret_r, caret_g, caret_b, caret_a, &
                                      selection_r, selection_g, selection_b, selection_a)
        integer(c_int), intent(in) :: handle
        real(c_float), intent(in) :: caret_r, caret_g, caret_b, caret_a
        real(c_float), intent(in) :: selection_r, selection_g, selection_b, selection_a
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (.not. all(abs([caret_r, caret_g, caret_b, caret_a, selection_r, selection_g, selection_b, &
                           selection_a]) <= huge(caret_r))) return
        hud%boxes%elements%text_edit%caret_color(:, s) = [caret_r, caret_g, caret_b, caret_a]
        hud%boxes%elements%text_edit%selection_color(:, s) = [selection_r, selection_g, selection_b, selection_a]
    end subroutine

    ! x der Schreibmarke an der Byteposition index in Einheiten der Zeichenfläche, mit Bildlauf und Elementsort;
    ! 0 bei ungültiger Kennung.
    function api_ui_text_caret_x(handle, index) result(x)
        integer(c_int), intent(in) :: handle, index
        real(c_float) :: x
        real(c_float) :: offset(2), clip(4), top, height
        integer :: s
        x = 0
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call hud%element_caret(int(handle), int(index), x, top, height)
        call layout_transform(hud%boxes%elements, hud%boxes%elements%layout%scroll_parent(s), offset, clip)
        x = x + hud%boxes%elements%rect(1, s) + offset(1)
    end function

    ! Byteposition im Text, deren Schreibmarke dem Punkt (x, y) in Einheiten der Zeichenfläche am nächsten liegt.
    function api_ui_text_index_at(handle, x, y) result(index)
        integer(c_int), intent(in) :: handle
        real(c_float), intent(in) :: x, y
        integer(c_int) :: index
        real(c_float) :: offset(2), clip(4)
        integer :: s
        index = 0
        if (.not. all(abs([x, y]) <= huge(x))) return
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call layout_transform(hud%boxes%elements, hud%boxes%elements%layout%scroll_parent(s), offset, clip)
        index = int(hud%element_index_at(int(handle), x - hud%boxes%elements%rect(1, s) - offset(1), &
                                         y - hud%boxes%elements%rect(2, s) - offset(2)), c_int)
    end function

    ! Eine Zahl der Schreibmarke (0 x, 1 y, 2 Breite, 3 Höhe) in Einheiten der Zeichenfläche, mit Bildlauf; 0, wenn
    ! das Element keinen Bearbeitungsstand hat.
    function api_ui_text_caret_value(handle, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float) :: value
        real(c_float) :: area(4)
        logical :: ok
        value = 0
        call ui_caret_area(int(handle), area, ok)
        if (.not. ok) return
        if (component < 0 .or. component > 3) return
        value = area(component + 1)
    end function

    ! Rechteck der Schreibmarke (x, y, Breite, Höhe) für das Fenstersystem und Fotos; false, wenn das Element keinen
    ! Bearbeitungsstand hat.
    subroutine ui_caret_area(handle, area, ok)
        integer, intent(in) :: handle
        real(c_float), intent(out) :: area(4)
        logical, intent(out) :: ok
        real(c_float) :: x, top, height, offset(2), clip(4)
        integer :: s
        area = 0
        ok = .false.
        s = hud%boxes%elements%resolve(handle)
        if (s == 0) return
        if (.not. hud%boxes%elements%text_edit%editing(s)) return
        call hud%element_caret(handle, hud%boxes%elements%text_edit%caret(s), x, top, height)
        call layout_transform(hud%boxes%elements, hud%boxes%elements%layout%scroll_parent(s), offset, clip)
        area = [hud%boxes%elements%rect(1, s) + offset(1) + x, hud%boxes%elements%rect(2, s) + offset(2) + top, &
                2.0_c_float, max(1.0_c_float, height)]
        ok = .true.
    end subroutine

    ! Die Byteposition auf eine Zeichengrenze ziehen (nie in eine UTF-8-Folge hinein).
    pure integer function snap_offset(text, offset) result(inside)
        character(len=*), intent(in) :: text
        integer, intent(in) :: offset
        integer :: byte
        inside = max(0, min(offset, len(text)))
        do while (inside > 0 .and. inside < len(text))
            byte = iachar(text(inside + 1:inside + 1))
            if (byte < 128 .or. byte >= 192) exit
            inside = inside - 1
        end do
    end function

    function api_ui_layout() result(visited)
        integer(c_int) :: visited
        call hud%layout_elements()
        visited = int(hud%boxes%elements%layout%visited, c_int)
    end function

    subroutine api_ui_set_layout_property(handle, key, a, b, c, d)
        integer(c_int), intent(in) :: handle, key
        real(c_float), intent(in) :: a,b,c,d
        integer :: s, old_font
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        old_font = hud%boxes%elements%layout%font(s)
        call layout_property(hud%boxes%elements,s,int(key),a,b,c,d)
        ! Eine neue Schrift braucht ihre Zeichen auf Abruf, bevor das nächste Maß mit ihnen rechnet.
        if (int(key) == 16) then
            if (hud%boxes%elements%layout%font(s) /= old_font) call ensure_element_text(s)
        end if
        ! Die Drehung sitzt am Textelement; der Pinsel seines Zeichenmittels folgt ihr und wird neu geschrieben.
        if (int(key) == 17) call element_rotation_pen(s)
    end subroutine

    ! Drehung des Textelements am Pinsel seines Kastens nachführen (neu aufnehmen, wenn sie sich geändert hat).
    subroutine element_rotation_pen(s)
        integer, intent(in) :: s
        integer :: slot

        if (hud%boxes%elements%kind(s) /= ELEMENT_TEXT) return
        slot = hud%boxes%box_slot(hud%boxes%elements%visual(s))
        if (slot == 0) return
        call hud%boxes%set_box_rotation(slot, hud%boxes%elements%layout%rotation(s))
    end subroutine element_rotation_pen

    subroutine api_ui_set_column(handle, index, kind, value)
        integer(c_int), intent(in) :: handle, index, kind
        real(c_float), intent(in) :: value
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call layout_column(hud%boxes%elements,s,int(index),int(kind),value)
    end subroutine

    subroutine api_ui_set_scroll(handle, x, y)
        integer(c_int), intent(in) :: handle
        real(c_float), intent(in) :: x,y
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call hud%layout_elements()
        if (hud%boxes%elements%kind(s) == ELEMENT_CELLS) then
            call set_cells_scroll(int(handle), x, y)
            return
        end if
        call set_layout_scroll(hud%boxes%elements,s,x,y)
    end subroutine

    ! Leser für das Orakel des Ausschnitts: schneidet das Element seinen Teilbaum ab, und rollt es?
    function api_ui_element_clip(handle) result(on)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: on
        integer :: s
        on = .false.
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        on = logical(hud%boxes%elements%layout%clip(s), c_bool)
    end function

    function api_ui_element_scroll(handle) result(on)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: on
        integer :: s
        on = .false.
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        on = logical(hud%boxes%elements%layout%mode(s) == LAYOUT_SCROLL, c_bool)
    end function

    ! Versatz eines Rollbereichs: Die Bildlaufleiste und Orakel lesen ihn, ohne ihn zu ändern.
    function api_ui_element_scroll_value(handle, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float) :: value
        integer :: s
        value = 0
        if (component < 0 .or. component > 1) return
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        value = hud%boxes%elements%layout%scroll(component + 1, s)
    end function

    function api_ui_element_hidden(handle) result(on)
        integer(c_int), intent(in) :: handle
        logical(c_bool) :: on
        integer :: s
        on = .true.
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        on = logical(hud%boxes%elements%layout%hidden(s), c_bool)
    end function

    subroutine api_ui_set_clip(handle, on)
        integer(c_int), intent(in) :: handle
        logical(c_bool), intent(in) :: on
        integer :: s
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        call layout_clip(hud%boxes%elements, s, logical(on))
    end subroutine

    ! Breite, Höhe und Zeiger-Bildpunkte je Layouteinheit der Wurzel. Ereignisse interner
    ! Ebenen sind bereits in Szenenpixeln; ein Textelement darf sie nicht nochmals skalieren.
    function api_ui_root_surface(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        real(c_float), save, target :: extent(3)
        real(c_float) :: unused(2)
        type(scene_pointer_map) :: mapping
        integer :: slot, root

        extent = 0
        address = c_loc(extent)
        associate(tree => hud%boxes%elements)
            slot = tree%resolve(int(handle))
            if (slot == 0) return
            call tree%preorder()
            root = tree%root(slot)
            if (tree%layer(root) <= hud%scene_layer) then
                mapping = main_pointer_map()
                if (tree%layer(root) <= mapping%last_layer) then
                    extent = [mapping%extent, 1.0_c_float]
                    return
                end if
            end if
        end associate
        extent(1:2) = [api_ui_surface_width(), api_ui_surface_height()]
        call pointer_point(unused, extent(3))
    end function

    ! Maße der Oberfläche in ihrer Einheit: dp ist die Fensterfläche geteilt durch die Skalierung, pixels die
    ! Fensterfläche in Bildpunkten, canvas die 720er-Zeichenfläche. engine.canvas-width allein ist immer 720 hoch und
    ! taugt für dp nicht.
    function api_ui_surface_width() result(width)
        real(c_float) :: width
        real(c_float) :: scale, pixels_wide
        scale = max(display_scale * ui_scale, 1.0e-6_c_float)
        pixels_wide = canvas_width * window_pixels / 720.0_c_float
        select case (ui_units)
        case (1)
            width = pixels_wide / scale
        case (2)
            width = pixels_wide
        case default
            width = canvas_width
        end select
    end function

    function api_ui_surface_height() result(height)
        real(c_float) :: height
        real(c_float) :: scale
        scale = max(display_scale * ui_scale, 1.0e-6_c_float)
        select case (ui_units)
        case (1)
            height = window_pixels / scale
        case (2)
            height = window_pixels
        case default
            height = 720.0_c_float
        end select
    end function

    function api_ui_content_value(handle, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float) :: value
        integer :: s, g
        value = 0
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0 .or. component < 0 .or. component > 1) return
        call hud%layout_elements()
        if (hud%boxes%elements%kind(s) == ELEMENT_CELLS) then
            g = hud%boxes%elements%cells%grid_of(s)
            if (g == 0) return
            if (component == 0) then
                value = hud%boxes%elements%cells%grids(g)%content_w
            else
                value = hud%boxes%elements%cells%grids(g)%content_h
            end if
            return
        end if
        value = hud%boxes%elements%layout%content(component+1,s)
    end function

    ! ---- Zellraster ----

    ! Gitter eines Elements; 0 bei fremder Art, ungültiger Kennung oder ohne Angabe.
    integer function cells_grid_index(handle) result(g)
        integer, intent(in) :: handle
        integer :: s
        g = 0
        s = hud%boxes%elements%resolve(handle)
        if (s == 0) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_CELLS) return
        g = hud%boxes%elements%cells%grid_of(s)
    end function cells_grid_index

    ! Legt das Gitter einmal an (Spalten, Zeilen, Schrift, Zeilenhöhe). Ein zweites Mal wird abgewiesen, weil die
    ! Adressen der Felder für Skripte fest bleiben. Liefert wahr bei Erfolg.
    function api_ui_cells_configure(handle, columns, rows, font, pixel_height) result(ok)
        integer(c_int), intent(in) :: handle, columns, rows, font
        real(c_float), intent(in) :: pixel_height
        logical(c_bool) :: ok
        integer :: s
        ok = .false.
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_CELLS) return
        if (.not. hud%boxes%elements%cells%configure(s, int(columns), int(rows), int(font), pixel_height)) return
        hud%boxes%elements%layout%font(s) = int(font)
        hud%boxes%elements%layout%size(s) = pixel_height
        hud%boxes%elements%layout%text(s)%dirty = .true.
        call hud%boxes%elements%invalidate(s)
        if (font >= 1) call hud%ensure_font_text(int(font), "M")
        call hud%layout_elements()
        call hud%boxes%cells_update(int(handle))
        ok = .true.
    end function api_ui_cells_configure

    ! Spalten und Zeilen des Gitters (0 ohne Gitter).
    function api_ui_cells_columns(handle) result(columns)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: columns
        integer :: g
        columns = 0
        g = cells_grid_index(int(handle))
        if (g /= 0) columns = int(hud%boxes%elements%cells%grids(g)%columns, c_int)
    end function api_ui_cells_columns

    function api_ui_cells_rows(handle) result(rows)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: rows
        integer :: g
        rows = 0
        g = cells_grid_index(int(handle))
        if (g /= 0) rows = int(hud%boxes%elements%cells%grids(g)%rows, c_int)
    end function api_ui_cells_rows

    ! Adressen der Felder (fest für die Lebensdauer des Elements): code(3, Zelle), Zelle = (Zeile-1)*Spalten + Spalte-1.
    function api_ui_cells_codes(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%code(1, 1))
    end function api_ui_cells_codes

    function api_ui_cells_fore(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%fore(1))
    end function api_ui_cells_fore

    function api_ui_cells_back(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%back(1))
    end function api_ui_cells_back

    function api_ui_cells_row_back(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%row_back(1))
    end function api_ui_cells_row_back

    function api_ui_cells_hidden(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%hidden(1))
    end function api_ui_cells_hidden

    function api_ui_cells_column_chars(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%column_chars(1))
    end function api_ui_cells_column_chars

    function api_ui_cells_column_gap(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%column_gap(1))
    end function api_ui_cells_column_gap

    function api_ui_cells_row_height(handle) result(address)
        integer(c_int), intent(in) :: handle
        type(c_ptr) :: address
        integer :: g
        address = c_null_ptr
        g = cells_grid_index(int(handle))
        if (g == 0) return
        address = c_loc(hud%boxes%elements%cells%grids(g)%row_height(1))
    end function api_ui_cells_row_height

    ! Meldet einen geänderten Bereich (Zeilen und Spalten ab 1, einschließlich); Zeichen, Farben, Hintergründe.
    subroutine api_ui_cells_changed(handle, first_row, last_row, first_column, last_column)
        integer(c_int), intent(in) :: handle, first_row, last_row, first_column, last_column
        integer :: g
        g = cells_grid_index(int(handle))
        if (g == 0) return
        call hud%boxes%elements%cells%mark_range(hud%boxes%elements%resolve(int(handle)), int(first_row), &
                                                 int(last_row), int(first_column), int(last_column))
        call ensure_cells_glyphs(int(handle), int(first_row), int(last_row), int(first_column), int(last_column))
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_cells_changed

    ! Spaltenbreiten, Abstände, Zeilenhöhen oder ausgeblendete Spalten wurden direkt geschrieben.
    subroutine api_ui_cells_geometry_changed(handle)
        integer(c_int), intent(in) :: handle
        integer :: g, s
        g = cells_grid_index(int(handle))
        if (g == 0) return
        s = hud%boxes%elements%resolve(int(handle))
        call hud%boxes%elements%cells%geometry_changed(s)
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_cells_geometry_changed

    ! Bildlauf; nur der Versatz des Abschnitts ändert sich, keine Exemplare.
    subroutine api_ui_cells_set_scroll(handle, x, y)
        integer(c_int), intent(in) :: handle
        real(c_float), intent(in) :: x, y
        call set_cells_scroll(int(handle), x, y)
    end subroutine api_ui_cells_set_scroll

    subroutine set_cells_scroll(handle, x, y)
        integer, intent(in) :: handle
        real(c_float), intent(in) :: x, y
        integer :: g, s
        g = cells_grid_index(handle)
        if (g == 0) return
        s = hud%boxes%elements%resolve(handle)
        if (hud%boxes%elements%cells%set_scroll(s, x, y, hud%boxes%elements%rect(3, s), &
                                                 hud%boxes%elements%rect(4, s))) then
            hud%boxes%elements%layout%scroll(1, s) = hud%boxes%elements%cells%grids(g)%scroll_x
            hud%boxes%elements%layout%scroll(2, s) = hud%boxes%elements%cells%grids(g)%scroll_y
            call hud%boxes%cells_update(handle)
        end if
    end subroutine set_cells_scroll

    function api_ui_cells_scroll_value(handle, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float) :: value
        integer :: g
        value = 0
        if (component < 0 .or. component > 1) return
        g = cells_grid_index(int(handle))
        if (g == 0) return
        if (component == 0) then
            value = hud%boxes%elements%cells%grids(g)%scroll_x
        else
            value = hud%boxes%elements%cells%grids(g)%scroll_y
        end if
    end function api_ui_cells_scroll_value

    ! Treffer im Gitter: component 0 Zeile, 1 Spalte, 2 Zeichen (UTF-32); -1/0 außerhalb.
    function api_ui_cells_hit(handle, x, y, component) result(value)
        integer(c_int), intent(in) :: handle, component
        real(c_float), intent(in) :: x, y
        integer(c_int) :: value
        integer :: s, g, row, column, code
        real(c_float) :: rect(4), offset(2), clip(4)
        value = -1
        if (component < 0 .or. component > 2) return
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (hud%boxes%elements%kind(s) /= ELEMENT_CELLS) return
        call hud%layout_elements()
        if (.not. hud%boxes%elements%layout%shown(s)) return
        g = hud%boxes%elements%cells%grid_of(s)
        if (g == 0) return
        if (.not. all(abs([x, y]) <= huge(x))) return
        rect = hud%boxes%elements%rect(:,s)
        call layout_transform(hud%boxes%elements, hud%boxes%elements%layout%scroll_parent(s), offset, clip)
        if (x < rect(1) + offset(1) .or. x >= rect(1) + offset(1) + rect(3)) return
        if (y < rect(2) + offset(2) .or. y >= rect(2) + offset(2) + rect(4)) return
        call cells_hit(hud%boxes%elements%cells%grids(g), x - rect(1) - offset(1), y - rect(2) - offset(2), &
                       row, column, code)
        select case (int(component))
        case (0)
            if (row > 0) value = int(row, c_int)
        case (1)
            if (column > 0) value = int(column, c_int)
        case (2)
            if (row > 0) value = int(code, c_int)
        end select
    end function api_ui_cells_hit

    ! Eine Zelle setzen (Zeichen 0 bis 3, Vordergrund und Hintergrund als Palettennummern; Hintergrund -1 erbt die
    ! Zeile, -2 keiner). Bequemer als der Zeiger für einzelne Zellen.
    subroutine api_ui_set_cell(handle, row, column, c0, c1, c2, fore, back)
        integer(c_int), intent(in) :: handle, row, column, c0, c1, c2, fore, back
        integer :: s, g, cell
        g = cells_grid_index(int(handle))
        if (g == 0) return
        s = hud%boxes%elements%resolve(int(handle))
        associate (grid => hud%boxes%elements%cells%grids(g))
            if (row < 1 .or. row > grid%rows .or. column < 1 .or. column > grid%columns) return
            cell = (int(row) - 1) * grid%columns + int(column)
            grid%code(1, cell) = c0
            grid%code(2, cell) = c1
            grid%code(3, cell) = c2
            grid%fore(cell) = fore
            grid%back(cell) = back
        end associate
        call hud%boxes%elements%cells%mark_range(s, int(row), int(row), int(column), int(column))
        call ensure_cells_glyphs(int(handle), int(row), int(row), int(column), int(column))
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_set_cell

    subroutine api_ui_set_cell_column(handle, column, chars, gap)
        integer(c_int), intent(in) :: handle, column
        real(c_float), intent(in) :: chars, gap
        integer :: s, g
        g = cells_grid_index(int(handle))
        if (g == 0) return
        associate (grid => hud%boxes%elements%cells%grids(g))
            if (column < 1 .or. column > grid%columns) return
            if (.not. all(abs([chars, gap]) <= huge(chars))) return
            if (chars < 0.0_c_float .or. gap < 0.0_c_float) return
            grid%column_chars(column) = chars
            grid%column_gap(column) = gap
        end associate
        s = hud%boxes%elements%resolve(int(handle))
        call hud%boxes%elements%cells%geometry_changed(s)
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_set_cell_column

    subroutine api_ui_set_cell_row_height(handle, row, height)
        integer(c_int), intent(in) :: handle, row
        real(c_float), intent(in) :: height
        integer :: s, g
        g = cells_grid_index(int(handle))
        if (g == 0) return
        associate (grid => hud%boxes%elements%cells%grids(g))
            if (row < 1 .or. row > grid%rows) return
            if (.not. (abs(height) <= huge(height))) return
            if (height < 0.0_c_float) return
            grid%row_height(row) = height
        end associate
        s = hud%boxes%elements%resolve(int(handle))
        call hud%boxes%elements%cells%geometry_changed(s)
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_set_cell_row_height

    subroutine api_ui_set_cell_column_hidden(handle, column, hidden)
        integer(c_int), intent(in) :: handle, column
        logical(c_bool), intent(in) :: hidden
        integer :: s, g, value
        g = cells_grid_index(int(handle))
        if (g == 0) return
        if (column < 1 .or. column > hud%boxes%elements%cells%grids(g)%columns) return
        value = merge(1, 0, hidden)
        hud%boxes%elements%cells%grids(g)%hidden(column) = value
        s = hud%boxes%elements%resolve(int(handle))
        call hud%boxes%elements%cells%geometry_changed(s)
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_set_cell_column_hidden

    ! Elementfläche (Stil oder Farbe) hinter den Zellen zeichnen.
    subroutine api_ui_set_cells_background(handle, enabled)
        integer(c_int), intent(in) :: handle
        logical(c_bool), intent(in) :: enabled
        integer :: s, g
        g = cells_grid_index(int(handle))
        if (g == 0) return
        hud%boxes%elements%cells%grids(g)%background = logical(enabled)
        s = hud%boxes%elements%resolve(int(handle))
        call hud%boxes%elements%cells%touch_all(s)
        call hud%boxes%cells_update(int(handle))
    end subroutine api_ui_set_cells_background

    ! Palette des Stils für Zellraster; Nummer 0 bis 16, Farben linear.
    subroutine api_ui_set_cell_palette(index, r, g, b, a)
        integer(c_int), intent(in) :: index
        real(c_float), intent(in) :: r, g, b, a
        call hud%boxes%elements%init()
        call hud%boxes%elements%styles%set_palette(int(index), r, g, b, a)
        call hud%boxes%cells_touch_all()
    end subroutine api_ui_set_cell_palette

    function api_ui_cell_palette_value(index, component) result(value)
        integer(c_int), intent(in) :: index, component
        real(c_float) :: value
        real(c_float) :: color(4)
        value = 0
        if (component < 0 .or. component > 3) return
        color = hud%boxes%elements%styles%palette_color(int(index))
        value = color(component + 1)
    end function api_ui_cell_palette_value

    ! Holt die Zeichen des Bereichs in eine Schrift mit Zeichen auf Abruf (font_size); ohne solche Schrift nichts.
    subroutine ensure_cells_glyphs(handle, first_row, last_row, first_column, last_column)
        integer, intent(in) :: handle, first_row, last_row, first_column, last_column
        integer :: s, g, row, column, k, cell, n
        integer, allocatable :: codes(:)
        s = hud%boxes%elements%resolve(handle)
        if (s == 0) return
        if (hud%boxes%elements%layout%font(s) < 1) return
        g = hud%boxes%elements%cells%grid_of(s)
        if (g == 0) return
        associate (grid => hud%boxes%elements%cells%grids(g))
            if (first_row < 1 .or. last_row > grid%rows .or. first_row > last_row) return
            if (first_column < 1 .or. last_column > grid%columns .or. first_column > last_column) return
            allocate (codes((last_row - first_row + 1) * (last_column - first_column + 1) * CELL_CHARS))
            n = 0
            do row = first_row, last_row
                do column = first_column, last_column
                    cell = (row - 1) * grid%columns + column
                    do k = 1, CELL_CHARS
                        if (grid%code(k, cell) >= 32) then
                            n = n + 1
                            codes(n) = grid%code(k, cell)
                        end if
                    end do
                end do
            end do
            if (n > 0) call hud%ensure_font_text(text_font(s), codes_to_utf8(codes(:n)))
        end associate
    end subroutine ensure_cells_glyphs

    ! Die Ebene gehört zur Wurzel; Kinder folgen ihr beim nächsten Abgleich. Sie bestimmt auch, welche der sichtbaren
    ! modalen Regionen oben liegt: Der Fokusstapel folgt der neuen Wahl sofort.
    subroutine api_ui_set_layer(handle, layer)
        integer(c_int), intent(in) :: handle, layer
        integer :: s, value
        s = hud%boxes%elements%resolve(int(handle))
        if (s == 0) return
        if (hud%boxes%elements%parent(s) /= 0) return
        value = min(7, max(0, int(layer)))
        if (hud%boxes%elements%layer(s) == value) return
        hud%boxes%elements%layer(s) = value
        hud%boxes%elements%paint_order_dirty = .true.
        call hud%boxes%elements%note_focus_change()
    end subroutine api_ui_set_layer

    function api_ui_report() result(address)
        type(c_ptr) :: address
        character(len=:), allocatable :: output, line
        character(len=128) :: count_text, step_text, handle_text, prepare_text
        character(len=7), parameter :: kinds(0:5) = [character(len=7) :: 'free', 'box', 'text', 'drawing', 'viewport', &
                                                     'cells']
        integer :: i, s, axis
        real(c_float) :: offset(2), clip(4), value
        call hud%layout_elements()
        write(count_text, '(i0)') hud%boxes%elements%count
        write(step_text, '(i0)') api_step_number()
        write(prepare_text, '(i0, 5(a, i0))') hud%boxes%elements%focus_prepares, ' ', &
            hud%boxes%elements%pointer_prepares, ' ', hud%boxes%elements%revision, ' ', &
            hud%boxes%elements%focus_revision, ' ', hud%boxes%elements%focus_prepared_revision, ' ', &
            hud%boxes%elements%pointer_prepared_revision
        output = 'ui '//trim(count_text)//'  Schritt '//trim(step_text)//'  Fokus '//trim(prepare_text)
        do i = 1, hud%boxes%elements%count
            s = hud%boxes%elements%order(i)
            write(handle_text, '(i0)') hud%boxes%elements%handle_of(s)
            line = repeat(' ', 2*(hud%boxes%elements%depth(s)+1))//'element '//trim(handle_text)// &
                   ' art '//trim(kinds(hud%boxes%elements%kind(s)))//' rect'
            call layout_transform(hud%boxes%elements, hud%boxes%elements%layout%scroll_parent(s), offset, clip)
            do axis = 1, 4
                value = hud%boxes%elements%rect(axis,s)
                if (axis <= 2) value = value + offset(axis)
                line = line//' '//number(value)
            end do
            if (hud%boxes%elements%owner(s) == OWNER_WINDOW) then
                line = line//' owner window'
            else
                line = line//' owner world'
            end if
            output = output//new_line('a')//line
        end do
        address = shared_text(output)
    end function api_ui_report

    function number(value) result(digits)
        real(c_float), intent(in) :: value
        character(len=:), allocatable :: digits
        character(len=64) :: buffer
        if (abs(value) < 0.0005_c_float) then
            digits = '0.000'
            return
        end if
        write(buffer, '(f0.3)') value
        digits = trim(adjustl(buffer))
        if (digits(1:1) == '.') digits = '0'//digits
        if (len(digits) > 1) then
            if (digits(1:2) == '-.') digits = '-0'//digits(2:)
        end if
    end function number
end module api_ui
