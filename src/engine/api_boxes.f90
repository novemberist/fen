! Skript-API der Zeichenliste der Oberfläche: Kästen (box_*) und Zeichnungen
! (drawing_*) in hud%boxes (src/render/ui_draw.f90). Die Prozeduren api_<name> setzen api/script_api.txt um; sie lösen
! jede Kennung zuerst auf (eine ungültige bleibt ohne Wirkung) und lassen nicht endliche Zahlen ohne Wirkung.
module api_boxes
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_null_ptr
    use :: engine_world, only: hud, scene_entities, texture_files
    use :: project, only: asset_path
    use :: text_overlay, only: FILTER_SMOOTH, FILTER_SHARP, FILTER_PIXEL, BLEND_NORMAL, BLEND_MULTIPLY
    use :: type_faces, only: type_face, sdf_weight_texels
    use :: runtime_limits, only: limit_miss
    use :: symbol_pages, only: symbol_entry
    use :: ui_draw, only: ui_pen, BOX_RECT, BOX_LINE, BOX_TRIANGLE, BOX_SYMBOL, BOX_FORM
    use :: ui_shapes, only: form_kind, UNITS_UI, UNITS_CANVAS
    use :: type_faces, only: TEXT_ROTATE_NONE, TEXT_ROTATE_CW
    implicit none
    private

    public :: api_drawing_set_texture, api_remove_drawing_texture
    public :: api_box_create, api_remove_box, api_box_alive, api_box_set_rect, api_box_set_line, api_box_set_triangle, &
              api_box_set_text, api_box_set_string, api_box_set_position, api_box_set_font, api_box_set_text_weight, api_drawing_set_text_weight, api_box_set_color, api_box_set_border, api_box_set_radius, &
              api_box_set_text_rotation, api_drawing_set_text_rotation, &
              api_box_set_text_outline, api_box_set_text_shadow, api_box_set_text_glow, &
              api_drawing_set_text_outline, api_drawing_set_text_shadow, api_drawing_set_text_glow, &
              api_box_set_shadow, api_box_set_image, api_box_set_region, api_box_set_slice, api_box_set_filter, &
              api_box_set_blend, api_box_set_clip, api_box_set_units, api_box_set_snap, api_box_set_visible, &
              api_box_set_layer, api_box_set_order, api_box_set_symbol, api_box_set_form, api_box_stat, &
              api_ui_set_symbol_stages, api_ui_symbol_stage
    public :: api_drawing_create, api_remove_drawing, api_drawing_alive, api_drawing_set_layer, api_drawing_set_order, &
              api_drawing_set_visible, api_drawing_begin, api_drawing_end, api_drawing_set_color, &
              api_drawing_set_border, api_drawing_set_radius, api_drawing_set_shadow, api_drawing_set_image, &
              api_drawing_set_region, api_drawing_set_slice, api_drawing_set_filter, api_drawing_set_blend, &
              api_drawing_set_clip, api_drawing_set_font, api_drawing_set_units, api_drawing_set_snap, &
              api_drawing_rect, api_drawing_line, api_drawing_triangle, api_drawing_text, api_drawing_symbol, &
              api_drawing_form

    public :: api_box_set_owner, api_drawing_set_owner, api_box_owner, api_drawing_owner
    ! Kästen an einem Weltpunkt (Projektion je Bild in engine_anchors).
    public :: api_box_set_world_position, api_box_set_world_entity, api_box_set_world_anchor, api_box_clear_world

    ! Was ein Setzer am Pinsel ändert (edit_pen).
    integer, parameter :: PEN_COLOR = 1, PEN_BORDER = 2, PEN_RADIUS = 3, PEN_SHADOW = 4, PEN_REGION = 5, PEN_SLICE = 6, &
                          PEN_CLIP = 7, PEN_FONT = 8
    ! Stufen der einfarbigen Symbole: Deckkraft der 70-%- und der 40-%-Stufe der Datei. Das
    ! Thema setzt sie (dunkel wie die Datei, hell stärker, weil der Rasterer linear mischt); jedes gesetzte Symbol nimmt
    ! sie, eine Stilrolle kann sie je Zustand überschreiben (Eigenschaft 23).
    real(c_float) :: symbol_stages(2) = [0.7_c_float, 0.4_c_float]
    ! Schattenton: Faktoren auf die Tönung für Schatten der 70-%- und der 40-%-Stufe; das helle
    ! Thema setzt sie, 0 (Vorgabe, dunkles Thema) heißt: Schatten wie Nebenteil.
    real(c_float) :: symbol_shades(2) = 0.0_c_float

contains

    subroutine api_box_set_owner(handle, owner)
        integer(c_int), intent(in) :: handle, owner
        if (owner /= 0 .and. owner /= 1) return
        call hud%boxes%set_box_owner(int(handle), owner == 1)
    end subroutine api_box_set_owner

    function api_box_owner(handle) result(owner)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: owner
        owner = int(hud%boxes%box_owner(int(handle)), c_int)
    end function api_box_owner

    subroutine api_drawing_set_owner(handle, owner)
        integer(c_int), intent(in) :: handle, owner
        if (owner /= 0 .and. owner /= 1) return
        call hud%boxes%set_drawing_owner(int(handle), owner == 1)
    end subroutine api_drawing_set_owner

    function api_drawing_owner(handle) result(owner)
        integer(c_int), intent(in) :: handle
        integer(c_int) :: owner
        owner = int(hud%boxes%drawing_owner(int(handle)), c_int)
    end function api_drawing_owner


    pure function finite(values) result(ok)
        real(c_float), intent(in) :: values(:)
        logical :: ok

        ok = all(abs(values) <= huge(values))
    end function finite

    ! Ändert einen Teil des Pinsels nach what (PEN_*) mit den Zahlen values.
    subroutine edit_pen(pen, what, values)
        type(ui_pen), intent(inout) :: pen
        integer, intent(in) :: what
        real(c_float), intent(in) :: values(:)

        select case (what)
        case (PEN_COLOR)
            pen%color = values(1:4)
        case (PEN_BORDER)
            pen%border_width = max(values(1), 0.0_c_float)
            pen%border_color = values(2:5)
        case (PEN_RADIUS)
            pen%radius = max(values(1:4), 0.0_c_float)
        case (PEN_SHADOW)
            pen%shadow = [values(1), values(2), max(values(3), 0.0_c_float), values(4)]
            pen%shadow_color = values(5:8)
        case (PEN_REGION)
            pen%region = 0.0_c_float
            if (values(3) > 0.0_c_float .and. values(4) > 0.0_c_float .and. values(1) >= 0.0_c_float .and. &
                values(2) >= 0.0_c_float) pen%region = values(1:4)
        case (PEN_SLICE)
            pen%slice = max(values(1:4), 0.0_c_float)
            pen%slice_scale = max(values(5), 0.0_c_float)
        case (PEN_CLIP)
            pen%clip = 0.0_c_float
            if (values(3) > 0.0_c_float .and. values(4) > 0.0_c_float) pen%clip = values(1:4)
        case (PEN_FONT)
            pen%size = max(values(1), 0.0_c_float)
        end select
    end subroutine edit_pen

    ! Wendet einen Setzer auf den Kasten mit der Kennung box an.
    subroutine edit_box(box, what, values)
        integer(c_int), intent(in) :: box
        integer, intent(in) :: what
        real(c_float), intent(in) :: values(:)

        type(ui_pen) :: pen
        integer :: slot

        if (.not. finite(values)) return
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        pen = hud%boxes%box_pen(slot)
        call edit_pen(pen, what, values)
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine edit_box

    ! Dasselbe für den Pinsel einer Zeichnung (gilt für die Formen, die danach kommen).
    subroutine edit_drawing(drawing, what, values)
        integer(c_int), intent(in) :: drawing
        integer, intent(in) :: what
        real(c_float), intent(in) :: values(:)

        type(ui_pen) :: pen
        integer :: section

        if (.not. finite(values)) return
        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        pen = hud%boxes%drawing_pen(section)
        call edit_pen(pen, what, values)
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine edit_drawing

    pure function filter_code(filter) result(code)
        integer(c_int), intent(in) :: filter
        integer :: code

        code = merge(int(filter), FILTER_SMOOTH, filter == FILTER_SHARP .or. filter == FILTER_PIXEL)
    end function filter_code

    function api_box_create(x, y, width, height) result(id)
        real(c_float), intent(in) :: x, y, width, height
        integer(c_int) :: id

        id = -1
        if (.not. finite([x, y, width, height])) return
        id = int(hud%boxes%create_box(x, y, width, height), c_int)
    end function api_box_create

    subroutine api_remove_box(box)
        integer(c_int), intent(in) :: box

        call hud%boxes%remove_box(int(box))
    end subroutine api_remove_box

    function api_box_alive(box) result(alive)
        integer(c_int), intent(in) :: box
        logical(c_bool) :: alive

        alive = logical(hud%boxes%box_slot(int(box)) > 0, c_bool)
    end function api_box_alive

    subroutine api_box_set_rect(box, x, y, width, height)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y, width, height

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_place(slot, BOX_RECT, [x, y, width, height, 0.0_c_float, 0.0_c_float])
    end subroutine api_box_set_rect

    ! Heftet den Kasten an den Weltpunkt; an einer Entity (box_set_world_entity) ist er ein Versatz in ihrem Raum.
    ! Die Engine projiziert je Bild mit der gemischten Kamera des Bildes und blendet hinter der Kamera und außerhalb
    ! des Bildes aus; seine eigene Lage (box_set_rect) bleibt die Vorlage.
    subroutine api_box_set_world_position(box, x, y, z)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y, z

        integer :: slot

        if (.not. finite([x, y, z])) return
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%attach_box_world(slot, [x, y, z])
    end subroutine api_box_set_world_position

    ! Trägt den Kasten einer Entity; der Weltpunkt ist dann ein Versatz in ihrem Raum (Vorgabe 0, 0, 0). Ohne
    ! Anheftung heftet die Angabe an. Eine ungültige Kennung löst die Entity; falsch, wenn der Kasten danach an keiner
    ! Entity hängt.
    function api_box_set_world_entity(box, entity) result(attached)
        integer(c_int), intent(in) :: box, entity
        logical(c_bool) :: attached

        logical :: is_attached
        integer :: slot, old_entity
        real(c_float) :: point(3)

        attached = .false._c_bool
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%box_world(slot, is_attached, old_entity, point)
        if (scene_entities%resolve(int(entity)) < 0) then
            call hud%boxes%set_box_world_entity(slot, -1)
            return
        end if
        call hud%boxes%set_box_world_entity(slot, int(entity))
        if (.not. is_attached) call hud%boxes%attach_box_world(slot, point)
        attached = .true._c_bool
    end function api_box_set_world_entity

    ! Welcher Punkt des Kastens am projizierten Punkt liegt: x und y als Anteile seiner Ausdehnung (0..1,
    ! Vorgabe 0,5 / 0,5).
    subroutine api_box_set_world_anchor(box, x, y)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y

        integer :: slot

        if (.not. finite([x, y])) return
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_world_anchor(slot, x, y)
    end subroutine api_box_set_world_anchor

    ! Löst den Kasten vom Weltpunkt; er steht wieder an seiner eigenen Lage.
    subroutine api_box_clear_world(box)
        integer(c_int), intent(in) :: box

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%detach_box_world(slot)
    end subroutine api_box_clear_world

    subroutine api_box_set_line(box, from_x, from_y, to_x, to_y, width)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: from_x, from_y, to_x, to_y, width

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_place(slot, BOX_LINE, [from_x, from_y, to_x, to_y, width, 0.0_c_float])
    end subroutine api_box_set_line

    subroutine api_box_set_triangle(box, x0, y0, x1, y1, x2, y2)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x0, y0, x1, y1, x2, y2

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_place(slot, BOX_TRIANGLE, [x0, y0, x1, y1, x2, y2])
    end subroutine api_box_set_triangle

    subroutine api_box_set_text(box, x, y, text)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y
        character(len=*), intent(in) :: text

        integer :: slot
        type(ui_pen) :: pen

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        ! Zeichen einer Schrift je Pixelgröße entstehen beim Setzen des Texts (font_size.f90).
        pen = hud%boxes%box_pen(slot)
        call hud%ensure_font_text(pen%font, text)
        call hud%boxes%set_box_text(slot, x, y, text)
    end subroutine api_box_set_text

    ! ui2e: Nur der Text; Lage, Schrift und Farbe bleiben (ein Rechteck wird Text an seiner linken oberen Ecke).
    subroutine api_box_set_string(box, text)
        integer(c_int), intent(in) :: box
        character(len=*), intent(in) :: text

        integer :: slot
        type(ui_pen) :: pen

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        pen = hud%boxes%box_pen(slot)
        call hud%ensure_font_text(pen%font, text)
        call hud%boxes%set_box_string(slot, text)
    end subroutine api_box_set_string

    ! ui2e: Verschiebt den Kasten (linke obere Ecke, bei Strecke und Dreieck der erste Punkt), Form und Text bleiben.
    subroutine api_box_set_position(box, x, y)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_position(slot, x, y)
    end subroutine api_box_set_position

    subroutine api_box_set_font(box, font, size)
        integer(c_int), intent(in) :: box, font
        real(c_float), intent(in) :: size

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0 .or. .not. finite([size])) return
        pen = hud%boxes%box_pen(slot)
        pen%font = max(int(font), 0)
        call edit_pen(pen, PEN_FONT, [size])
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_font

    ! Gewicht des Texts in Geviert, nur bei einer SDF-Schrift.
    subroutine api_box_set_text_weight(box, weight)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: weight

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0 .or. .not. finite([weight])) return
        pen = hud%boxes%box_pen(slot)
        if (pen%text_weight == weight) return
        pen%text_weight = weight
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_text_weight

    subroutine api_drawing_set_text_weight(drawing, weight)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: weight

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0 .or. .not. finite([weight])) return
        pen = hud%boxes%drawing_pen(section)
        pen%text_weight = weight
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_text_weight

    ! Drehung des Texts eines Kastens um 90°: 0 keine, 1 gegen den Uhrzeigersinn, 2 im Uhrzeigersinn.
    subroutine api_box_set_text_rotation(box, rotation)
        integer(c_int), intent(in) :: box, rotation

        integer :: slot

        if (rotation < TEXT_ROTATE_NONE .or. rotation > TEXT_ROTATE_CW) return
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_rotation(slot, int(rotation))
    end subroutine api_box_set_text_rotation

    ! Dasselbe für den Text einer Zeichnung (drawing_text).
    subroutine api_drawing_set_text_rotation(drawing, rotation)
        integer(c_int), intent(in) :: drawing, rotation

        type(ui_pen) :: pen
        integer :: section

        if (rotation < TEXT_ROTATE_NONE .or. rotation > TEXT_ROTATE_CW) return
        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%rotation = int(rotation)
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_text_rotation

    ! Grenze eines Effektmaßes (Zeilenhöhen) im Abstandsfeld: Umriss, Weichheit und Leuchten reichen nur so
    ! weit wie die Reichweite R des Felds (abzüglich des Gewichts, das die Kante schon nach außen schiebt). Was
    ! darüber verlangt wird, wird geklemmt und einmal je Name gemeldet (runtime_limits). Ohne SDF-Schrift bleibt der
    ! Wert stehen; gezeichnet wird er dann nicht (Effekte gelten nur bei einer SDF-Schrift).
    function clamp_text_effect(pen, value, name) result(clamped)
        type(ui_pen), intent(in) :: pen
        real(c_float), intent(in) :: value
        character(len=*), intent(in) :: name
        real(c_float) :: clamped

        type(type_face) :: face
        real(c_float) :: limit

        clamped = value
        if (.not. value > 0.0_c_float) return
        if (.not. hud%sdf_face(pen%font, face)) return
        if (.not. face%sdf_line > 0.0_c_float) return
        limit = max(face%sdf_range - max(sdf_weight_texels(face, pen%text_weight), 0.0_c_float), 0.0_c_float) / &
                face%sdf_line
        if (clamped > limit) then
            clamped = limit
            call limit_miss(name, 1, nint(max(face%sdf_range - max(sdf_weight_texels(face, pen%text_weight), &
                                                           0.0_c_float), 0.0_c_float)))
        end if
    end function clamp_text_effect

    ! Umriss des Texts (Breite und Farbe, Maße in Zeilenhöhen wie die Textgröße); nur bei einer SDF-Schrift.
    subroutine api_box_set_text_outline(box, width, red, green, blue, alpha)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: width, red, green, blue, alpha

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0 .or. .not. finite([width, red, green, blue, alpha])) return
        pen = hud%boxes%box_pen(slot)
        pen%text_outline = clamp_text_effect(pen, max(width, 0.0_c_float), "Breite des Textumrisses")
        pen%text_outline_color = [red, green, blue, alpha]
        if (width <= 0.0_c_float) pen%text_outline_color = 0.0_c_float
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_text_outline

    subroutine api_box_set_text_shadow(box, offset_x, offset_y, blur, red, green, blue, alpha)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: offset_x, offset_y, blur, red, green, blue, alpha

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0 .or. .not. finite([offset_x, offset_y, blur, red, green, blue, alpha])) return
        pen = hud%boxes%box_pen(slot)
        pen%text_shadow = [offset_x, offset_y, clamp_text_effect(pen, max(blur, 0.0_c_float), "Weichheit des Textschattens")]
        pen%text_shadow_color = [red, green, blue, alpha]
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_text_shadow

    subroutine api_box_set_text_glow(box, radius, red, green, blue, alpha)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: radius, red, green, blue, alpha

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0 .or. .not. finite([radius, red, green, blue, alpha])) return
        pen = hud%boxes%box_pen(slot)
        pen%text_glow = clamp_text_effect(pen, max(radius, 0.0_c_float), "Reichweite des Textleuchtens")
        pen%text_glow_color = [red, green, blue, alpha]
        if (radius <= 0.0_c_float) pen%text_glow_color = 0.0_c_float
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_text_glow

    subroutine api_drawing_set_text_outline(drawing, width, red, green, blue, alpha)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: width, red, green, blue, alpha

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0 .or. .not. finite([width, red, green, blue, alpha])) return
        pen = hud%boxes%drawing_pen(section)
        pen%text_outline = clamp_text_effect(pen, max(width, 0.0_c_float), "Breite des Textumrisses")
        pen%text_outline_color = [red, green, blue, alpha]
        if (width <= 0.0_c_float) pen%text_outline_color = 0.0_c_float
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_text_outline

    subroutine api_drawing_set_text_shadow(drawing, offset_x, offset_y, blur, red, green, blue, alpha)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: offset_x, offset_y, blur, red, green, blue, alpha

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0 .or. .not. finite([offset_x, offset_y, blur, red, green, blue, alpha])) return
        pen = hud%boxes%drawing_pen(section)
        pen%text_shadow = [offset_x, offset_y, clamp_text_effect(pen, max(blur, 0.0_c_float), "Weichheit des Textschattens")]
        pen%text_shadow_color = [red, green, blue, alpha]
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_text_shadow

    subroutine api_drawing_set_text_glow(drawing, radius, red, green, blue, alpha)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: radius, red, green, blue, alpha

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0 .or. .not. finite([radius, red, green, blue, alpha])) return
        pen = hud%boxes%drawing_pen(section)
        pen%text_glow = clamp_text_effect(pen, max(radius, 0.0_c_float), "Reichweite des Textleuchtens")
        pen%text_glow_color = [red, green, blue, alpha]
        if (radius <= 0.0_c_float) pen%text_glow_color = 0.0_c_float
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_text_glow

    subroutine api_box_set_color(box, red, green, blue, alpha)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: red, green, blue, alpha

        call edit_box(box, PEN_COLOR, [red, green, blue, alpha])
    end subroutine api_box_set_color

    subroutine api_box_set_border(box, width, red, green, blue, alpha)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: width, red, green, blue, alpha

        call edit_box(box, PEN_BORDER, [width, red, green, blue, alpha])
    end subroutine api_box_set_border

    subroutine api_box_set_radius(box, top_left, top_right, bottom_right, bottom_left)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: top_left, top_right, bottom_right, bottom_left

        call edit_box(box, PEN_RADIUS, [top_left, top_right, bottom_right, bottom_left])
    end subroutine api_box_set_radius

    subroutine api_box_set_shadow(box, offset_x, offset_y, blur, spread, red, green, blue, alpha)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: offset_x, offset_y, blur, spread, red, green, blue, alpha

        call edit_box(box, PEN_SHADOW, [offset_x, offset_y, blur, spread, red, green, blue, alpha])
    end subroutine api_box_set_shadow

    subroutine api_box_set_image(box, path)
        integer(c_int), intent(in) :: box
        character(len=*), intent(in) :: path

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        pen = hud%boxes%box_pen(slot)
        if (len_trim(path) == 0) then
            pen%file_image = 0
            pen%image = c_null_ptr
        else
            pen%image = texture_files%get(asset_path(path),ui_file=.true.)
            pen%file_image = texture_files%last
        end if
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_image

    ! Symbol aus assets/icons/ im Rechteck des Kastens; pixels ist die Pixelgröße der Rasterung, name der Name
    ! ohne Endung (play) oder ein Pfad mit / oder .svg. Liefert, ob das Symbol im Atlas liegt; ein leerer Name nimmt es
    ! wieder weg und macht den Kasten zum Rechteck. Für scharfe Symbole bei Skalierung die Pixelgröße der Skalierung
    ! nehmen (wie font-size).
    function api_box_set_symbol(box, name, pixels) result(ok)
        integer(c_int), intent(in) :: box, pixels
        character(len=*), intent(in) :: name
        logical(c_bool) :: ok

        type(ui_pen) :: pen
        type(symbol_entry) :: entry
        character(len=:), allocatable :: path
        logical :: staged
        integer :: slot, raster

        ok = .false._c_bool
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        pen = hud%boxes%box_pen(slot)
        if (len_trim(name) == 0) then
            pen%symbol_texture = c_null_ptr
            pen%symbol_uv = 0.0_c_float
            pen%symbol_colored = .false.
            pen%symbol_shade_mask = 0
            pen%symbol_size = 0
            pen%symbol_name = ""
            call hud%boxes%set_box_pen(slot, pen)
            call hud%boxes%set_box_shape(slot, BOX_RECT)
            ok = .true._c_bool
            return
        end if
        call resolve_symbol(name, path, staged)
        if (len(path) == 0) return
        raster = int(pixels)
        pen%symbol_texture = hud%ensure_symbol(raster, path, entry, staged)
        if (entry%width <= 0) return
        pen%symbol_uv = entry%uv
        pen%symbol_colored = entry%colored
        pen%symbol_shade_mask = entry%shade_mask
        pen%symbol_stages(1:2) = symbol_stages
        pen%symbol_shade = symbol_shades
        pen%symbol_size = min(max(raster, 8), 256)
        pen%symbol_name = trim(name)
        call hud%boxes%set_box_pen(slot, pen)
        call hud%boxes%set_box_shape(slot, BOX_SYMBOL)
        ok = .true._c_bool
    end function api_box_set_symbol

    ! Kleine Form im Rechteck des Kastens: triangle-left, triangle-right, triangle-down, triangle-up oder check;
    ! outline zeichnet das Dreieck als Umriss der Strichstärke stroke (dp, 0: 1), hard macht jeden Bildpunkt ganz oder
    ! gar nicht (reine Pixelgrafik), inset rückt die Spitze des Dreiecks ein. Ein leerer Name macht den Kasten wieder
    ! zum Rechteck. Liefert false bei unbekanntem Namen oder nicht endlichen Zahlen.
    function api_box_set_form(box, name, outline, hard, inset, stroke) result(ok)
        integer(c_int), intent(in) :: box
        character(len=*), intent(in) :: name
        logical(c_bool), intent(in) :: outline, hard
        real(c_float), intent(in) :: inset, stroke
        logical(c_bool) :: ok

        type(ui_pen) :: pen
        integer :: slot, kind

        ok = .false._c_bool
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        if (.not. finite([inset, stroke])) return
        pen = hud%boxes%box_pen(slot)
        if (len_trim(name) == 0) then
            pen%form = 0
            call hud%boxes%set_box_pen(slot, pen)
            call hud%boxes%set_box_shape(slot, BOX_RECT)
            ok = .true._c_bool
            return
        end if
        kind = form_kind(name)
        if (kind == 0) return
        pen%form = kind
        pen%form_outline = outline
        pen%form_hard = hard
        pen%form_inset = max(inset, 0.0_c_float)
        pen%form_stroke = max(stroke, 0.0_c_float)
        call hud%boxes%set_box_pen(slot, pen)
        call hud%boxes%set_box_shape(slot, BOX_FORM)
        ok = .true._c_bool
    end function api_box_set_form

    ! Stufen der einfarbigen Symbole (mid: Deckkraft der 70-%-Stufe, low: der 40-%-Stufe der Datei, je 0 bis 1) und
    ! Schattenton (shade_mid, shade_low: Faktor auf die Tönung für Schatten dieser Stufen, je 0 bis 1; 0 heißt
    ! Schatten wie Nebenteil). Das Thema ruft es; ein Wechsel gibt sie allen gesetzten Symbolen in Kästen,
    ! Zeichnungen beim nächsten Aufbau.
    subroutine api_ui_set_symbol_stages(mid, low, shade_mid, shade_low)
        real(c_float), intent(in) :: mid, low, shade_mid, shade_low

        real(c_float) :: wanted(4)

        if (.not. finite([mid, low, shade_mid, shade_low])) return
        wanted = min(max([mid, low, shade_mid, shade_low], 0.0_c_float), 1.0_c_float)
        if (all(wanted(1:2) == symbol_stages) .and. all(wanted(3:4) == symbol_shades)) return
        symbol_stages = wanted(1:2)
        symbol_shades = wanted(3:4)
        call refresh_symbols()
    end subroutine api_ui_set_symbol_stages

    ! Einer der gesetzten Werte: 1 die 70-%-Stufe, 2 die 40-%-Stufe, 3 und 4 ihre Schattenfaktoren; sonst -1.
    function api_ui_symbol_stage(which) result(value)
        integer(c_int), intent(in) :: which
        real(c_float) :: value

        value = -1.0_c_float
        if (which == 1 .or. which == 2) value = symbol_stages(which)
        if (which == 3 .or. which == 4) value = symbol_shades(which - 2)
    end function api_ui_symbol_stage

    ! Gibt jedem Kasten mit Symbol die Stufen des Themas, nachdem sie gewechselt haben.
    subroutine refresh_symbols()
        type(ui_pen) :: pen
        integer, allocatable :: slots(:)
        integer :: count, i, slot

        call hud%boxes%symbol_boxes(slots, count)
        do i = 1, count
            slot = slots(i)
            pen = hud%boxes%box_pen(slot)
            pen%symbol_stages(1:2) = symbol_stages
            pen%symbol_shade = symbol_shades
            call hud%boxes%set_box_pen(slot, pen)
        end do
    end subroutine refresh_symbols

    ! Name eines Symbols als Dateipfad: kurze Namen liegen unter assets/icons/<name>.svg (eine Datei für jedes Thema);
    ! alles mit / oder .svg gilt als Pfad im Projekt (eigene Symbole eines Spiels oder der Anwendung). `staged` sagt,
    ! ob der Stufenatlas die Kanäle zerlegen darf: nur der Engine-Satz ist überschneidungsfrei; ein eigener Pfad
    ! behält die Gesamtdeckung in Rot und Alpha.
    subroutine resolve_symbol(name, path, staged)
        character(len=*), intent(in) :: name
        character(len=:), allocatable, intent(out) :: path
        logical, intent(out) :: staged

        integer :: at
        logical :: explicit

        path = ""
        staged = .false.
        explicit = index(name, "/") > 0
        at = len_trim(name)
        if (.not. explicit) then
            if (at > 4) then
                if (name(at - 3:at) == ".svg") explicit = .true.
            end if
        end if
        if (explicit) then
            path = asset_path(name)
        else
            path = asset_path("assets/icons/" // trim(name) // ".svg")
            staged = .true.
        end if
    end subroutine resolve_symbol

    subroutine api_box_set_region(box, x, y, width, height)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y, width, height

        call edit_box(box, PEN_REGION, [x, y, width, height])
    end subroutine api_box_set_region

    subroutine api_box_set_slice(box, left, top, right, bottom, scale)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: left, top, right, bottom, scale

        call edit_box(box, PEN_SLICE, [left, top, right, bottom, scale])
    end subroutine api_box_set_slice

    subroutine api_box_set_filter(box, filter)
        integer(c_int), intent(in) :: box, filter

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        pen = hud%boxes%box_pen(slot)
        pen%filter = filter_code(filter)
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_filter

    subroutine api_box_set_clip(box, x, y, width, height)
        integer(c_int), intent(in) :: box
        real(c_float), intent(in) :: x, y, width, height

        call edit_box(box, PEN_CLIP, [x, y, width, height])
    end subroutine api_box_set_clip

    ! Mischart des Kastens wie bei den Flächen (BLEND_NORMAL, BLEND_ADD, BLEND_MULTIPLY); ein unbekannter Wert
    ! bleibt ohne Wirkung. Sie gilt für alle Exemplare des Kastens, also auch Schatten, Rand, Text und 9-Slice.
    subroutine api_box_set_blend(box, blend)
        integer(c_int), intent(in) :: box, blend
        integer :: slot

        if (blend < BLEND_NORMAL .or. blend > BLEND_MULTIPLY) return
        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_blend(slot, int(blend))
    end subroutine api_box_set_blend

    ! ui2e: Einheit der Längen eines Kastens: 0 die der Oberfläche (Vorgabe), 1 Bildpunkte des Ziels, 2 die 720 hohe
    ! Zeichenfläche (auch wenn die Oberfläche in dp rechnet). Andere Werte bleiben ohne Wirkung.
    subroutine api_box_set_units(box, units)
        integer(c_int), intent(in) :: box, units

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        if (units < UNITS_UI .or. units > UNITS_CANVAS) return
        pen = hud%boxes%box_pen(slot)
        pen%units = int(units)
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_units

    subroutine api_box_set_snap(box, snap)
        integer(c_int), intent(in) :: box
        logical(c_bool), intent(in) :: snap

        type(ui_pen) :: pen
        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        pen = hud%boxes%box_pen(slot)
        pen%snap = logical(snap)
        call hud%boxes%set_box_pen(slot, pen)
    end subroutine api_box_set_snap

    subroutine api_box_set_visible(box, visible)
        integer(c_int), intent(in) :: box
        logical(c_bool), intent(in) :: visible

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_visible(slot, logical(visible))
    end subroutine api_box_set_visible

    subroutine api_box_set_layer(box, layer)
        integer(c_int), intent(in) :: box, layer

        integer :: slot, current_layer, current_order

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%box_layer(slot, current_layer, current_order)
        call hud%boxes%set_box_layer(slot, int(layer), current_order)
    end subroutine api_box_set_layer

    subroutine api_box_set_order(box, order)
        integer(c_int), intent(in) :: box, order

        integer :: slot, current_layer, current_order

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%box_layer(slot, current_layer, current_order)
        call hud%boxes%set_box_layer(slot, current_layer, int(order))
    end subroutine api_box_set_order

    function api_box_stat(which) result(value)
        integer(c_int), intent(in) :: which
        integer(c_int) :: value

        value = int(hud%box_stat(int(which)), c_int)
    end function api_box_stat

    function api_drawing_create(layer, order) result(id)
        integer(c_int), intent(in) :: layer, order
        integer(c_int) :: id

        id = int(hud%boxes%create_drawing(int(layer), int(order)), c_int)
    end function api_drawing_create

    subroutine api_remove_drawing(drawing)
        integer(c_int), intent(in) :: drawing

        call hud%boxes%remove_drawing(int(drawing))
    end subroutine api_remove_drawing

    function api_drawing_alive(drawing) result(alive)
        integer(c_int), intent(in) :: drawing
        logical(c_bool) :: alive

        alive = logical(hud%boxes%drawing_slot(int(drawing)) > 0, c_bool)
    end function api_drawing_alive

    subroutine api_drawing_set_layer(drawing, layer)
        integer(c_int), intent(in) :: drawing, layer

        integer :: section, current_layer, current_order

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%drawing_layer(section, current_layer, current_order)
        call hud%boxes%set_drawing_layer(section, int(layer), current_order)
    end subroutine api_drawing_set_layer

    subroutine api_drawing_set_order(drawing, order)
        integer(c_int), intent(in) :: drawing, order

        integer :: section, current_layer, current_order

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%drawing_layer(section, current_layer, current_order)
        call hud%boxes%set_drawing_layer(section, current_layer, int(order))
    end subroutine api_drawing_set_order

    subroutine api_drawing_set_visible(drawing, visible)
        integer(c_int), intent(in) :: drawing
        logical(c_bool), intent(in) :: visible

        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%set_drawing_visible(section, logical(visible))
    end subroutine api_drawing_set_visible

    subroutine api_drawing_begin(drawing)
        integer(c_int), intent(in) :: drawing

        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%begin_drawing(section)
    end subroutine api_drawing_begin

    subroutine api_drawing_end(drawing)
        integer(c_int), intent(in) :: drawing

        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%end_drawing(section)
    end subroutine api_drawing_end

    subroutine api_drawing_set_color(drawing, red, green, blue, alpha)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: red, green, blue, alpha

        call edit_drawing(drawing, PEN_COLOR, [red, green, blue, alpha])
    end subroutine api_drawing_set_color

    subroutine api_drawing_set_border(drawing, width, red, green, blue, alpha)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: width, red, green, blue, alpha

        call edit_drawing(drawing, PEN_BORDER, [width, red, green, blue, alpha])
    end subroutine api_drawing_set_border

    subroutine api_drawing_set_radius(drawing, top_left, top_right, bottom_right, bottom_left)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: top_left, top_right, bottom_right, bottom_left

        call edit_drawing(drawing, PEN_RADIUS, [top_left, top_right, bottom_right, bottom_left])
    end subroutine api_drawing_set_radius

    subroutine api_drawing_set_shadow(drawing, offset_x, offset_y, blur, spread, red, green, blue, alpha)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: offset_x, offset_y, blur, spread, red, green, blue, alpha

        call edit_drawing(drawing, PEN_SHADOW, [offset_x, offset_y, blur, spread, red, green, blue, alpha])
    end subroutine api_drawing_set_shadow

    subroutine api_drawing_set_image(drawing, path)
        integer(c_int), intent(in) :: drawing
        character(len=*), intent(in) :: path

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%drawing_image = 0
        if (len_trim(path) == 0) then
            pen%file_image = 0
            pen%image = c_null_ptr
        else
            pen%image = texture_files%get(asset_path(path),ui_file=.true.)
            pen%file_image = texture_files%last
        end if
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_image

    function api_drawing_set_texture(drawing, image) result(ok)
        integer(c_int), intent(in) :: drawing, image
        logical(c_bool) :: ok
        type(ui_pen) :: pen
        integer :: section
        section = hud%boxes%drawing_slot(int(drawing))
        ok = section /= 0 .and. hud%boxes%images%resolve(image) /= 0
        if (.not. ok) return
        pen = hud%boxes%drawing_pen(section)
        pen%image = c_null_ptr
        pen%file_image = 0
        pen%drawing_image = image
        call hud%boxes%set_drawing_pen(section, pen)
    end function

    function api_remove_drawing_texture(image) result(ok)
        integer(c_int), intent(in) :: image
        logical(c_bool) :: ok
        ok = hud%boxes%images%release(image)
    end function

    subroutine api_drawing_set_region(drawing, x, y, width, height)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: x, y, width, height

        call edit_drawing(drawing, PEN_REGION, [x, y, width, height])
    end subroutine api_drawing_set_region

    subroutine api_drawing_set_slice(drawing, left, top, right, bottom, scale)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: left, top, right, bottom, scale

        call edit_drawing(drawing, PEN_SLICE, [left, top, right, bottom, scale])
    end subroutine api_drawing_set_slice

    subroutine api_drawing_set_filter(drawing, filter)
        integer(c_int), intent(in) :: drawing, filter

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%filter = filter_code(filter)
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_filter

    subroutine api_drawing_set_clip(drawing, x, y, width, height)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: x, y, width, height

        call edit_drawing(drawing, PEN_CLIP, [x, y, width, height])
    end subroutine api_drawing_set_clip

    ! Mischart des Pinsels der Zeichnung für die folgenden Formen (wie api_box_set_blend).
    subroutine api_drawing_set_blend(drawing, blend)
        integer(c_int), intent(in) :: drawing, blend
        integer :: section

        if (blend < BLEND_NORMAL .or. blend > BLEND_MULTIPLY) return
        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%set_drawing_blend(section, int(blend))
    end subroutine api_drawing_set_blend

    subroutine api_drawing_set_font(drawing, font, size)
        integer(c_int), intent(in) :: drawing, font
        real(c_float), intent(in) :: size

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0 .or. .not. finite([size])) return
        pen = hud%boxes%drawing_pen(section)
        pen%font = max(int(font), 0)
        call edit_pen(pen, PEN_FONT, [size])
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_font

    subroutine api_drawing_set_units(drawing, units)
        integer(c_int), intent(in) :: drawing, units

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        if (units < UNITS_UI .or. units > UNITS_CANVAS) return
        pen = hud%boxes%drawing_pen(section)
        pen%units = int(units)
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_units

    subroutine api_drawing_set_snap(drawing, snap)
        integer(c_int), intent(in) :: drawing
        logical(c_bool), intent(in) :: snap

        type(ui_pen) :: pen
        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%snap = logical(snap)
        call hud%boxes%set_drawing_pen(section, pen)
    end subroutine api_drawing_set_snap

    subroutine api_drawing_rect(drawing, x, y, width, height)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: x, y, width, height

        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%drawing_rect(section, x, y, width, height)
    end subroutine api_drawing_rect

    subroutine api_drawing_line(drawing, from_x, from_y, to_x, to_y, width)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: from_x, from_y, to_x, to_y, width

        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%drawing_line(section, from_x, from_y, to_x, to_y, width)
    end subroutine api_drawing_line

    subroutine api_drawing_triangle(drawing, x0, y0, x1, y1, x2, y2)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: x0, y0, x1, y1, x2, y2

        integer :: section

        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call hud%boxes%drawing_triangle(section, [x0, y0, x1, y1, x2, y2])
    end subroutine api_drawing_triangle

    subroutine api_drawing_text(drawing, x, y, text)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: x, y
        character(len=*), intent(in) :: text

        call hud%drawing_text(int(drawing), x, y, text)
    end subroutine api_drawing_text

    ! Symbol aus dem Atlas in die Zeichnung, wie box_set_symbol; die Farbe des Pinsels tönt es.
    subroutine api_drawing_symbol(drawing, x, y, width, height, name, pixels)
        integer(c_int), intent(in) :: drawing, pixels
        real(c_float), intent(in) :: x, y, width, height
        character(len=*), intent(in) :: name

        type(ui_pen) :: pen
        type(symbol_entry) :: entry
        character(len=:), allocatable :: path
        logical :: staged
        integer :: section

        if (.not. finite([x, y, width, height])) return
        if (len_trim(name) == 0) return
        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        call resolve_symbol(name, path, staged)
        if (len(path) == 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%symbol_texture = hud%ensure_symbol(int(pixels), path, entry, staged)
        if (entry%width <= 0) return
        pen%symbol_uv = entry%uv
        pen%symbol_colored = entry%colored
        pen%symbol_shade_mask = entry%shade_mask
        pen%symbol_stages(1:2) = symbol_stages
        pen%symbol_shade = symbol_shades
        pen%symbol_size = min(max(int(pixels), 8), 256)
        call hud%boxes%drawing_symbol(section, pen, x, y, width, height)
    end subroutine api_drawing_symbol

    ! Kleine Form in die Zeichnung, wie box_set_form; die Farbe des Pinsels ist die Tinte.
    subroutine api_drawing_form(drawing, x, y, width, height, name, outline, hard, inset, stroke)
        integer(c_int), intent(in) :: drawing
        real(c_float), intent(in) :: x, y, width, height, inset, stroke
        character(len=*), intent(in) :: name
        logical(c_bool), intent(in) :: outline, hard

        type(ui_pen) :: pen
        integer :: section, kind

        if (.not. finite([x, y, width, height, inset, stroke])) return
        kind = form_kind(name)
        if (kind == 0) return
        section = hud%boxes%drawing_slot(int(drawing))
        if (section == 0) return
        pen = hud%boxes%drawing_pen(section)
        pen%form = kind
        pen%form_outline = outline
        pen%form_hard = hard
        pen%form_inset = max(inset, 0.0_c_float)
        pen%form_stroke = max(stroke, 0.0_c_float)
        call hud%boxes%drawing_form(section, pen, x, y, width, height)
    end subroutine api_drawing_form

end module api_boxes
