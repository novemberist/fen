! Skript-API: Text in der 3D-Welt. Ein Welttext ist ein Text in einer SDF-Schrift (font_sdf) mit Größe in Metern je
! Zeile, fest im Raum (Schild), zur Kamera gedreht oder aufrecht, oder in fester Bildgröße (Bildpunkte je Zeile,
! Markierungen), frei oder an eine Entity gehängt. Vorgabe unbeleuchtet: Farbe mal Helligkeit in den Lichteinheiten
! der Engine; beleuchtet dazu mal dem groben Licht der Partikel (Sonne und Himmel, ohne Schatten). Tiefentest an,
! kein Tiefenschreiben, feste Texte mit Tiefenversatz, wahlweise durch Wände; Nebel wie bei Partikeln; Ausblenden
! unter der Mindestgröße (Shader) und wahlweise nach der Entfernung in Metern.
!
! Kennungen aus Platz und Generation: Eine alte Kennung trifft nie einen wieder vergebenen Platz.
! Ein Text an einer Entity, die es nicht mehr gibt, ist mit ihr entfernt (beim nächsten Zugriff oder Bild). Gesetzt
! wird nur bei Änderung (Text, Schrift, Anker); je Bild bekommt jeder sichtbare Text Ort und Achsen
! (collect_world_texts, aus engine_collect_scene mit den gemischten Matrizen der Entities). Ohne Welttext entsteht im
! Renderer nichts. clear-world entfernt alle (api_clear), F5 behält sie wie Kästen.
module api_world_texts
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: type_faces, only: type_face, utf8_to_codes, sdf_weight_texels
    use :: world_texts, only: layout_world_glyphs, orient_world_text, WORLD_GLYPH_FLOATS, WORLD_TEXT_FIXED, &
        WORLD_TEXT_SCREEN
    use :: draw_order, only: sort_stable
    use :: renderer, only: frame_scene, world_text_draw, MAX_WORLD_GLYPHS
    use :: engine_world, only: hud, matrices, scene_entities
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: api_world_text_create, api_world_text_remove, api_world_text_set_text, api_world_text_set_font, &
        api_world_text_set_size, api_world_text_set_color, api_world_text_set_brightness, api_world_text_set_position, &
        api_world_text_set_rotation, api_world_text_set_mode, api_world_text_set_entity, api_world_text_set_anchor, &
        api_world_text_set_weight, api_world_text_set_through_walls, api_world_text_set_fade, &
        api_world_text_set_visible, api_world_text_set_lit, api_world_text_count, api_world_text_width, api_world_text_height
    public :: collect_world_texts, clear_world_texts

    ! Höchstens so viele Welttexte zugleich; ein weiterer wird abgewiesen (-1) und gemeldet.
    integer, parameter :: MAX_WORLD_TEXTS = 4096
    ! Gezeichnete Zeichen je Welttext; darüber wird der Text gekürzt und gemeldet.
    integer, parameter :: MAX_TEXT_GLYPHS = 4096
    ! Höchste Generation, die eine Kennung noch unterscheidet; darüber bleibt der Platz ausgemustert.
    integer, parameter :: LAST_GENERATION = huge(1) / MAX_WORLD_TEXTS - 1

    type :: world_text
        logical :: used = .false.
        logical :: retired = .false.
        integer :: generation = 0
        integer :: font = 0
        character(len=:), allocatable :: text
        real(c_float) :: size = 1.0_c_float
        real(c_float) :: color(4) = 1.0_c_float
        real(c_float) :: brightness = 1.0_c_float
        real(c_float) :: place(3) = 0.0_c_float
        real(c_float) :: turn(3) = 0.0_c_float
        real(c_float) :: anchor(2) = 0.5_c_float
        real(c_float) :: weight = 0.0_c_float
        real(c_float) :: fade(2) = 0.0_c_float
        integer :: mode = WORLD_TEXT_FIXED
        ! Kennung der tragenden Entity oder -1.
        integer :: carrier = -1
        logical :: visible = .true.
        logical :: through = .false.
        logical :: lit = .false.
        ! Gesetzte Zeichen (WORLD_GLYPH_FLOATS je Zeichen), Maße in Zeilenhöhen und Werte der Schrift.
        real(c_float), allocatable :: glyphs(:, :)
        integer :: glyph_count = 0
        real(c_float) :: width = 0.0_c_float, height = 0.0_c_float
        real(c_float) :: range = 0.0_c_float, weight_texels = 0.0_c_float
        integer :: first = 0
    end type world_text

    type(world_text), save :: texts(MAX_WORLD_TEXTS)
    integer, save :: active = 0
    ! Ob die Zeichen aller Texte neu zusammenzulegen sind, und der Stand der zusammengelegten (für den Renderer).
    logical, save :: glyphs_dirty = .false.
    integer, save :: glyph_version = 0
    integer, save :: glyph_total = 0
    real(c_float), allocatable, target, save :: glyph_data(:)
    type(world_text_draw), allocatable, target, save :: draws(:)
    real(c_float), allocatable, save :: draw_distance(:)
    integer, allocatable, save :: draw_order_list(:), draw_scratch(:)

contains

    ! Platz der Kennung id (ab 1) oder 0. Ein Text, dessen Träger nicht mehr lebt, wird hier entfernt.
    function text_slot(id) result(slot)
        integer(c_int), intent(in) :: id
        integer :: slot

        slot = 0
        if (id < 0) return
        slot = mod(int(id), MAX_WORLD_TEXTS) + 1
        if (.not. texts(slot)%used .or. texts(slot)%generation /= int(id) / MAX_WORLD_TEXTS) then
            slot = 0
            return
        end if
        if (texts(slot)%carrier >= 0) then
            if (scene_entities%resolve(texts(slot)%carrier) < 0) then
                call free_slot(slot)
                slot = 0
            end if
        end if
    end function text_slot

    subroutine free_slot(slot)
        integer, intent(in) :: slot

        texts(slot)%used = .false.
        if (allocated(texts(slot)%glyphs)) deallocate (texts(slot)%glyphs)
        if (allocated(texts(slot)%text)) deallocate (texts(slot)%text)
        texts(slot)%glyph_count = 0
        if (texts(slot)%generation >= LAST_GENERATION) then
            texts(slot)%retired = .true.
        else
            texts(slot)%generation = texts(slot)%generation + 1
        end if
        active = active - 1
        glyphs_dirty = .true.
    end subroutine free_slot

    ! Setzt den Text des Platzes slot neu (nach Text, Schrift oder Anker). Fehlende Zeichen holt die Seite erst.
    subroutine relayout(slot)
        integer, intent(in) :: slot

        type(type_face) :: face
        integer, allocatable :: codes(:)
        integer :: room
        logical :: cut

        associate (t => texts(slot))
            t%glyph_count = 0
            t%width = 0.0_c_float
            t%height = 0.0_c_float
            glyphs_dirty = .true.
            if (.not. allocated(t%text)) return
            call hud%ensure_font_text(t%font, t%text)
            if (.not. hud%sdf_face(t%font, face)) return
            codes = utf8_to_codes(t%text)
            room = min(size(codes), MAX_TEXT_GLYPHS)
            if (allocated(t%glyphs)) then
                if (size(t%glyphs, 2) < room) deallocate (t%glyphs)
            end if
            if (.not. allocated(t%glyphs)) allocate (t%glyphs(WORLD_GLYPH_FLOATS, max(room, 1)))
            call layout_world_glyphs(face, codes, t%anchor, t%glyphs, t%glyph_count, t%width, t%height, cut)
            if (cut) call limit_miss("Zeichen je Welttext", size(codes) - t%glyph_count, MAX_TEXT_GLYPHS)
            t%range = face%sdf_range
            t%weight_texels = sdf_weight_texels(face, t%weight)
        end associate
    end subroutine relayout

    ! Legt einen Welttext in der SDF-Schrift font an (an der Stelle 0, 0, 0, fest, 1 Meter je Zeile, weiß); -1, wenn
    ! font keine SDF-Schrift ist oder kein Platz mehr ist.
    function api_world_text_create(font, text) result(id)
        integer(c_int), intent(in) :: font
        character(len=*), intent(in) :: text
        integer(c_int) :: id

        type(type_face) :: face
        integer :: slot, i

        id = -1
        if (.not. hud%sdf_face(int(font), face)) then
            print '(a, i0, a)', "world-text: Schrift ", font, " ist keine SDF-Schrift (font-sdf)"
            return
        end if
        slot = 0
        do i = 1, MAX_WORLD_TEXTS
            if (.not. texts(i)%used .and. .not. texts(i)%retired) then
                slot = i
                exit
            end if
        end do
        if (slot == 0) then
            call limit_miss("Welttexte", 1, MAX_WORLD_TEXTS)
            return
        end if
        associate (t => texts(slot))
            i = t%generation
            t = world_text()
            t%generation = i
            t%used = .true.
            t%font = int(font)
            t%text = text
        end associate
        active = active + 1
        call relayout(slot)
        id = int((slot - 1) + texts(slot)%generation * MAX_WORLD_TEXTS, c_int)
    end function api_world_text_create

    subroutine api_world_text_remove(id)
        integer(c_int), intent(in) :: id
        integer :: slot

        slot = text_slot(id)
        if (slot > 0) call free_slot(slot)
    end subroutine api_world_text_remove

    subroutine api_world_text_set_text(id, text)
        integer(c_int), intent(in) :: id
        character(len=*), intent(in) :: text
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (allocated(texts(slot)%text)) then
            if (texts(slot)%text == text .and. len(texts(slot)%text) == len(text)) return
        end if
        texts(slot)%text = text
        call relayout(slot)
    end subroutine api_world_text_set_text

    ! Eine andere SDF-Schrift; eine andere Art von Schrift wird mit einer Zeile abgewiesen.
    subroutine api_world_text_set_font(id, font)
        integer(c_int), intent(in) :: id, font
        type(type_face) :: face
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. hud%sdf_face(int(font), face)) then
            print '(a, i0, a)', "world-text: Schrift ", font, " ist keine SDF-Schrift (font-sdf)"
            return
        end if
        if (texts(slot)%font == font) return
        texts(slot)%font = int(font)
        call relayout(slot)
    end subroutine api_world_text_set_font

    subroutine api_world_text_set_size(id, size)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: size
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. ieee_is_finite(size) .or. size <= 0.0_c_float) return
        texts(slot)%size = size
    end subroutine api_world_text_set_size

    subroutine api_world_text_set_color(id, red, green, blue, alpha)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: red, green, blue, alpha
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. all(ieee_is_finite([red, green, blue, alpha]))) return
        texts(slot)%color = [max(red, 0.0_c_float), max(green, 0.0_c_float), max(blue, 0.0_c_float), &
                             min(max(alpha, 0.0_c_float), 1.0_c_float)]
    end subroutine api_world_text_set_color

    subroutine api_world_text_set_brightness(id, brightness)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: brightness
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. ieee_is_finite(brightness)) return
        texts(slot)%brightness = max(brightness, 0.0_c_float)
    end subroutine api_world_text_set_brightness

    subroutine api_world_text_set_position(id, x, y, z)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y, z
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. all(ieee_is_finite([x, y, z]))) return
        texts(slot)%place = [x, y, z]
    end subroutine api_world_text_set_position

    subroutine api_world_text_set_rotation(id, x, y, z)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y, z
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. all(ieee_is_finite([x, y, z]))) return
        texts(slot)%turn = [x, y, z]
    end subroutine api_world_text_set_rotation

    ! 0 fest im Raum, 1 zur Kamera gedreht, 2 aufrecht, 3 in fester Bildgröße (Größe dann in Bildpunkten je Zeile);
    ! anderes wird übergangen.
    subroutine api_world_text_set_mode(id, mode)
        integer(c_int), intent(in) :: id, mode
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (mode < WORLD_TEXT_FIXED .or. mode > WORLD_TEXT_SCREEN) return
        texts(slot)%mode = int(mode)
    end subroutine api_world_text_set_mode

    ! Hängt den Text an die Entity entity (Kennung); der Ort gilt danach im Raum der Entity. Eine Kennung, die es nicht
    ! gibt (auch -1), löst ihn wieder (der Ort gilt dann in der Welt). Wahr, wenn er danach an der Entity hängt.
    function api_world_text_set_entity(id, entity) result(attached)
        integer(c_int), intent(in) :: id, entity
        logical(c_bool) :: attached
        integer :: slot

        attached = .false._c_bool
        slot = text_slot(id)
        if (slot == 0) return
        if (scene_entities%resolve(int(entity)) < 0) then
            texts(slot)%carrier = -1
            return
        end if
        texts(slot)%carrier = int(entity)
        attached = .true._c_bool
    end function api_world_text_set_entity

    subroutine api_world_text_set_anchor(id, x, y)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. all(ieee_is_finite([x, y]))) return
        if (all(texts(slot)%anchor == [x, y])) return
        texts(slot)%anchor = [x, y]
        call relayout(slot)
    end subroutine api_world_text_set_anchor

    subroutine api_world_text_set_weight(id, weight)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: weight
        type(type_face) :: face
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. ieee_is_finite(weight)) return
        texts(slot)%weight = weight
        if (hud%sdf_face(texts(slot)%font, face)) texts(slot)%weight_texels = sdf_weight_texels(face, weight)
    end subroutine api_world_text_set_weight

    subroutine api_world_text_set_through_walls(id, on)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: on
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        texts(slot)%through = logical(on)
    end subroutine api_world_text_set_through_walls

    ! Beleuchtet: Farbe mal Helligkeit mal dem groben Licht der Partikel; aus ist die Vorgabe.
    subroutine api_world_text_set_lit(id, on)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: on
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        texts(slot)%lit = logical(on)
    end subroutine api_world_text_set_lit

    ! Ausblenden nach der Entfernung zur Kamera: ab near Meter linear bis far, dahinter nichts; far <= near schaltet ab.
    subroutine api_world_text_set_fade(id, near, far)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: near, far
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        if (.not. all(ieee_is_finite([near, far]))) return
        texts(slot)%fade = [max(near, 0.0_c_float), max(far, 0.0_c_float)]
    end subroutine api_world_text_set_fade

    subroutine api_world_text_set_visible(id, visible)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: visible
        integer :: slot

        slot = text_slot(id)
        if (slot == 0) return
        texts(slot)%visible = logical(visible)
    end subroutine api_world_text_set_visible

    ! Zahl der lebenden Welttexte (ohne die, deren Träger nicht mehr lebt).
    function api_world_text_count() result(n)
        integer(c_int) :: n
        integer :: slot, id

        do slot = 1, MAX_WORLD_TEXTS
            if (.not. texts(slot)%used) cycle
            id = (slot - 1) + texts(slot)%generation * MAX_WORLD_TEXTS
            if (text_slot(int(id, c_int)) == 0) cycle
        end do
        n = int(active, c_int)
    end function api_world_text_count

    ! Breite der längsten Zeile und Höhe des Blocks in Metern (mit der jetzigen Größe; in fester Bildgröße in
    ! Bildpunkten); -1 bei ungültiger Kennung.
    function api_world_text_width(id) result(width)
        integer(c_int), intent(in) :: id
        real(c_float) :: width
        integer :: slot

        width = -1.0_c_float
        slot = text_slot(id)
        if (slot == 0) return
        width = texts(slot)%width * texts(slot)%size
    end function api_world_text_width

    function api_world_text_height(id) result(height)
        integer(c_int), intent(in) :: id
        real(c_float) :: height
        integer :: slot

        height = -1.0_c_float
        slot = text_slot(id)
        if (slot == 0) return
        height = texts(slot)%height * texts(slot)%size
    end function api_world_text_height

    ! Alle entfernen (clear-world, Ende der Engine); die Generationen zählen weiter.
    subroutine clear_world_texts()
        integer :: slot

        do slot = 1, MAX_WORLD_TEXTS
            if (texts(slot)%used) call free_slot(slot)
        end do
        active = 0
    end subroutine clear_world_texts

    ! Legt die Zeichen aller Texte hintereinander in glyph_data (nur nach einer Änderung) und neuen Stand.
    subroutine gather_glyphs()
        integer :: slot, total, n
        real(c_float), allocatable :: grown(:)

        total = 0
        do slot = 1, MAX_WORLD_TEXTS
            if (texts(slot)%used) total = total + texts(slot)%glyph_count
        end do
        if (.not. allocated(glyph_data)) allocate (glyph_data(WORLD_GLYPH_FLOATS * max(total, 64)))
        if (size(glyph_data) < WORLD_GLYPH_FLOATS * total) then
            allocate (grown(WORLD_GLYPH_FLOATS * max(total, 2 * size(glyph_data) / WORLD_GLYPH_FLOATS)))
            call move_alloc(grown, glyph_data)
        end if
        total = 0
        do slot = 1, MAX_WORLD_TEXTS
            associate (t => texts(slot))
                if (.not. t%used) cycle
                t%first = total
                n = t%glyph_count
                if (n > 0) glyph_data(WORLD_GLYPH_FLOATS * total + 1:WORLD_GLYPH_FLOATS * (total + n)) = &
                    reshape(t%glyphs(:, :n), [WORLD_GLYPH_FLOATS * n])
                total = total + n
            end associate
        end do
        glyph_total = total
        glyph_version = glyph_version + 1
        glyphs_dirty = .false.
    end subroutine gather_glyphs

    ! Je Bild aus engine_collect_scene, nachdem die Matrizen der Entities (gemischt, samt Anhängen an Knoten) stehen:
    ! Ort und Achsen jedes sichtbaren Texts und die Reihenfolge von hinten nach vorn (nach der Entfernung des Orts zur
    ! Kamera; gleich weit: in der Folge der Plätze). eye und target: die Kamera dieses Bildes.
    subroutine collect_world_texts(scene, eye, target)
        type(frame_scene), intent(inout) :: scene
        real(c_float), intent(in) :: eye(3), target(3)

        real(c_float) :: forward(3), origin(3), right(3), up(3), carrier(4, 4), length
        integer :: slot, entity, n, cut, i
        logical :: carried
        type(world_text_draw), allocatable :: listed(:)

        if (active == 0) return
        do slot = 1, MAX_WORLD_TEXTS
            if (.not. texts(slot)%used .or. texts(slot)%carrier < 0) cycle
            if (scene_entities%resolve(texts(slot)%carrier) < 0) call free_slot(slot)
        end do
        if (active == 0) return
        if (glyphs_dirty) call gather_glyphs()
        if (.not. allocated(draws)) then
            allocate (draws(64), draw_distance(64), draw_order_list(64), draw_scratch(64))
        end if
        if (size(draws) < active) then
            deallocate (draws, draw_distance, draw_order_list, draw_scratch)
            allocate (draws(2 * active), draw_distance(2 * active), draw_order_list(2 * active), draw_scratch(2 * active))
        end if
        forward = target - eye
        length = norm2(forward)
        if (length < 1.0e-12_c_float) then
            forward = [0.0_c_float, 0.0_c_float, -1.0_c_float]
        else
            forward = forward / length
        end if
        n = 0
        cut = 0
        carrier = 0.0_c_float
        do slot = 1, MAX_WORLD_TEXTS
            associate (t => texts(slot))
                if (.not. t%used .or. .not. t%visible .or. t%glyph_count <= 0) cycle
                if (t%color(4) <= 0.0_c_float) cycle
                carried = t%carrier >= 0
                if (carried) then
                    entity = scene_entities%resolve(t%carrier)
                    if (.not. scene_entities%in_world(entity + 1)) cycle
                    carrier = matrices(:, :, entity + 1)
                end if
                if (t%first + t%glyph_count > MAX_WORLD_GLYPHS) then
                    cut = cut + t%glyph_count
                    cycle
                end if
                call orient_world_text(t%mode, t%place, t%turn, carried, carrier, eye, forward, t%size, origin, right, up)
                n = n + 1
                draws(n)%texture = hud%face_texture(t%font)
                draws(n)%first = t%first
                draws(n)%count = t%glyph_count
                draws(n)%kind = merge(0, 1, t%mode == WORLD_TEXT_FIXED)
                if (t%through) draws(n)%kind = 2
                ! Viertes Feld des Orts: 1 rechnet der Vertex-Shader die Ecken in Bildpunkten (feste Bildgröße).
                draws(n)%place = [origin, merge(1.0_c_float, 0.0_c_float, t%mode == WORLD_TEXT_SCREEN)]
                draws(n)%right = [right, 0.0_c_float]
                draws(n)%up = [up, 0.0_c_float]
                draws(n)%color = [t%color(1:3) * t%brightness, t%color(4)]
                draws(n)%shape = [t%range, t%weight_texels, merge(1.0_c_float, 0.0_c_float, t%lit), 0.0_c_float]
                draws(n)%fade = [t%fade, 0.0_c_float, 0.0_c_float]
                draw_distance(n) = norm2(origin - eye)
            end associate
        end do
        if (cut > 0) call limit_miss("Zeichen der Welttexte im Bild", cut, MAX_WORLD_GLYPHS)
        if (n == 0) return
        do i = 1, n
            draw_order_list(i) = i
        end do
        call sort_stable(draw_order_list(:n), draw_scratch(:n), draw_distance(:n), descending=.true.)
        allocate (listed(n))
        listed = draws(draw_order_list(:n))
        draws(:n) = listed
        scene%world_glyph_data => glyph_data(:WORLD_GLYPH_FLOATS * max(glyph_total, 1))
        scene%world_glyph_count = glyph_total
        scene%world_glyph_version = glyph_version
        scene%world_texts => draws(:n)
    end subroutine collect_world_texts

end module api_world_texts
