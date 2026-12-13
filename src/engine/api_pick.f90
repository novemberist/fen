! Skript-API: Strahl aus dem Zeiger, Auswahl in der Szene und Hervorheben.
! Die Abfrage rechnet auf der CPU in festen Schritten und wiederholbar: erst die Körperwelt (die vorhandenen Strahlen),
! dann für Entities ohne Körper die Dreiecke ihres Modells (Hüllquader als Grobphase). Keine Tabellen, keine
! Allokation je Abfrage.
module api_pick
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_int32_t, c_loc, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: engine_billboards, only: turn_to_camera
    use :: engine_world, only: view_camera, billboard_mode
    use :: bodies, only: BODY_NONE, ray_pass
    use :: engine_world, only: ENTITY_CAPACITY, camera, canvas_width, highlight, highlight_used, physics, scene_entities, &
        viewport_active, viewport_camera, viewport_rect, mouse_values, model_files
    use :: models, only: model_record => model
    use :: renderer, only: camera_look, camera_matrix, camera_view, viewport_pixels
    use :: pixel_canvas, only: pixel_extent, pixel_rectangle,snap_camera
    use :: engine_world, only: window_pixels, scene_pixels,smooth_scroll
    use :: math3d, only: inverse_affine, normalize
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: pick_geometry, only: ray_box, ray_triangle, view_ray_direction, view_ray_ortho, viewport_at
    implicit none
    private
    public :: api_view_ray, api_scene_pick, api_pick_entities, api_pick_hits, api_pick_parts, &
        api_pick_kinds, api_pick_capacity, api_pick_box, api_set_entity_highlight, api_entity_highlight, pick_highlight_color
    ! Für die Griffe: dieselbe Wahl von Kamera und Rechteck wie beim Strahl aus dem Zeiger.
    public :: pick_camera_of, api_scene_pick_at

    ! So viele Treffer hält eine Abfrage; darüber bleiben die nächsten.
    integer, parameter, public :: MAX_PICK_HITS = 64
    ! So viele Durchgänge der Körperwelt werden angesehen; je Körper bleibt der erste (nächste).
    integer, parameter :: MAX_BODY_PASSES = 512
    ! So viele Entities hält eine Rechteckauswahl.
    integer, parameter, public :: MAX_BOX_HITS = 1024
    ! Bis zu dieser Dreieckszahl wird ein Modell ohne Körper genau geprüft; darüber gilt nur sein Hüllquader.
    integer, parameter, public :: PICK_TRIANGLE_LIMIT = 65536
    ! Farben des Hervorhebens (linear); Wert 0 heißt aus, mehr als 8 nimmt die achte.
    integer, parameter, public :: HIGHLIGHT_COLORS = 8
    real(c_float), parameter :: HIGHLIGHT_PALETTE(4, HIGHLIGHT_COLORS) = reshape([ &
        1.0_c_float, 0.78_c_float, 0.18_c_float, 1.0_c_float, &
        0.35_c_float, 0.75_c_float, 1.0_c_float, 1.0_c_float, &
        0.45_c_float, 0.95_c_float, 0.45_c_float, 1.0_c_float, &
        1.0_c_float, 0.35_c_float, 0.35_c_float, 1.0_c_float, &
        0.90_c_float, 0.50_c_float, 1.0_c_float, 1.0_c_float, &
        1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float, &
        1.0_c_float, 0.60_c_float, 0.20_c_float, 1.0_c_float, &
        0.60_c_float, 1.0_c_float, 0.90_c_float, 1.0_c_float], [4, HIGHLIGHT_COLORS])

    ! Ergebnisse des letzten Aufrufs (feste Adressen für die Skripte).
    real(c_float), target, save :: ray_values(7) = 0.0_c_float
    real(c_float), target, save :: pick_hit_data(7 * MAX_PICK_HITS) = 0.0_c_float
    integer(c_int32_t), target, save :: pick_entity_data(MAX_BOX_HITS) = -1
    integer(c_int32_t), target, save :: pick_part_data(MAX_PICK_HITS) = 0
    integer(c_int32_t), target, save :: pick_kind_data(MAX_PICK_HITS) = 0
    integer, save :: pick_count = 0
    type(ray_pass), save :: body_passes(MAX_BODY_PASSES)

contains

    ! Farbe einer Markierung, oder 0 für aus.
    pure function highlight_color(value) result(color)
        integer, intent(in) :: value
        real(c_float) :: color(4)

        integer :: slot

        slot = min(max(value, 0), HIGHLIGHT_COLORS)
        color = 0.0_c_float
        if (slot >= 1) color = HIGHLIGHT_PALETTE(:, slot)
    end function highlight_color

    ! Kamera, Rechteck und Seitenverhältnis für einen Strahl: space 0 nimmt das aktive viewport-Rechteck, sonst das
    ! ganze Fenster. Das Rechteck steht in Einheiten der Zeichenfläche (720 hoch, y nach unten).
    subroutine camera_of(space, cam, rect, aspect)
        integer, intent(in) :: space
        type(camera_view), intent(out) :: cam
        real(c_float), intent(out) :: rect(4), aspect

        logical :: use_viewport
        integer :: place

        place = viewport_at(viewport_rect, viewport_active, mouse_values(6), mouse_values(7))
        if (place == 0) place = 1
        use_viewport = space == 0
        if (use_viewport) use_viewport = viewport_active(place)
        if (use_viewport) use_viewport = viewport_rect(3, place) > 0.0_c_float .and. viewport_rect(4, place) > 0.0_c_float
        if (use_viewport) then
            cam = viewport_camera(place)
            rect = viewport_rect(:, place)
        else
            cam = camera
            rect = [0.0_c_float, 0.0_c_float, max(canvas_width, 1.0_c_float), CANVAS_HEIGHT]
        end if
        aspect = rect(3) / max(rect(4), 1.0e-6_c_float)
    end subroutine camera_of

    ! Dasselbe für andere Abfragen: space 0 nimmt das aktive viewport-Rechteck, sonst das ganze Fenster.
    subroutine pick_camera_of(space, cam, rect, aspect, x, y)
        integer, intent(in) :: space
        type(camera_view), intent(out) :: cam
        real(c_float), intent(out) :: rect(4), aspect

        real(c_float), optional, intent(in) :: x, y
        integer :: place, area(4), box(4), extent(2), target(2)
        real(c_float) :: scale,look(4,4),rest(2)

        place=1
        if (space==0) place=max(1,viewport_at(viewport_rect,viewport_active,mouse_values(6),mouse_values(7)))
        call camera_of(space, cam, rect, aspect)
        if (space == 0 .and. present(x) .and. present(y)) then
            place = viewport_at(viewport_rect, viewport_active, x, y)
            if (place > 0) then
                cam = viewport_camera(place)
                rect = viewport_rect(:, place)
                aspect = rect(3) / rect(4)
            end if
        end if
        if (scene_pixels(3) > 0) then
            scale = max(window_pixels, 1.0_c_float) / CANVAS_HEIGHT
            target = max(1, nint([canvas_width, CANVAS_HEIGHT] * scale))
            area = viewport_pixels(rect, target(1), target(2))
            extent = pixel_extent(scene_pixels, area(3:4))
            box = pixel_rectangle(extent, area(3:4), scene_pixels(3))
            if (cam%ortho .and. place<=1 .and. .not.smooth_scroll) then
                look=camera_look(cam)
                call snap_camera(cam%eye,cam%target,look(1:2,1:3),cam%ortho_height,extent,rest)
            end if
            rect = real([area(1:2) + box(1:2), box(3:4)], c_float) / scale
            aspect = real(extent(1), c_float) / extent(2)
        end if
    end subroutine pick_camera_of

    ! Strahl aus einem Punkt der Zeichenfläche (wie mouse-values) durch die Kamera. Liefert Standort, Richtung (Länge
    ! 1) und ob der Punkt im Rechteck der Kamera lag. space 0 nimmt das aktive viewport-Rechteck, 1 das ganze
    ! Fenster. Gültig bis zum nächsten Aufruf.
    function api_view_ray(x, y, space) result(address)
        real(c_float), intent(in) :: x, y
        integer(c_int), intent(in) :: space
        type(c_ptr) :: address

        type(camera_view) :: cam

        address = c_loc(ray_values)
        call screen_ray(x, y, space, cam, ray_values)
    end function api_view_ray

    subroutine screen_ray(x, y, space, cam, ray)
        real(c_float), intent(in) :: x, y
        integer(c_int), intent(in) :: space
        type(camera_view), intent(out) :: cam
        real(c_float), intent(out) :: ray(7)
        real(c_float) :: rect(4), aspect, nx, ny, direction(3), inside

        ray = 0.0_c_float
        if (.not. ieee_is_finite(x) .or. .not. ieee_is_finite(y)) return
        call pick_camera_of(int(space), cam, rect, aspect, x, y)
        if (rect(3) <= 0.0_c_float .or. rect(4) <= 0.0_c_float) return
        nx = 2.0_c_float * (x - rect(1)) / rect(3) - 1.0_c_float
        ny = 1.0_c_float - 2.0_c_float * (y - rect(2)) / rect(4)
        inside = 0.0_c_float
        if (nx >= -1.0_c_float .and. nx <= 1.0_c_float .and. ny >= -1.0_c_float .and. ny <= 1.0_c_float) &
            inside = 1.0_c_float
        ray(1:3) = cam%eye
        if (cam%ortho) then
            call view_ray_ortho(cam%eye, cam%target, cam%roll, cam%ortho_height, cam%near, &
                                aspect, nx, ny, ray(1:3), direction, up_hint=cam%up)
        else
            call view_ray_direction(cam%eye, cam%target, cam%fov_y, cam%roll, aspect, nx, ny, direction, &
                cam%up)
        end if
        ray(4:6) = direction
        ray(7) = inside
    end subroutine screen_ray

    ! Abfrage gegen die Szene entlang eines Strahls. Liefert die Zahl der Treffer (höchstens MAX_PICK_HITS), nach
    ! Entfernung geordnet, bei gleicher Entfernung nach Platz. ignore ist eine Entity, die nicht zählt (-1: keine).
    function api_scene_pick(origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance, ignore) &
        result(count)
        real(c_float), intent(in) :: origin_x, origin_y, origin_z, direction_x, direction_y, direction_z, max_distance
        integer(c_int), intent(in) :: ignore
        integer(c_int) :: count

        count = pick_ray([origin_x, origin_y, origin_z], [direction_x, direction_y, direction_z], &
                         max_distance, ignore, view_camera)
    end function api_scene_pick

    function api_scene_pick_at(x, y, space, max_distance, ignore) result(count)
        real(c_float), intent(in) :: x, y, max_distance
        integer(c_int), intent(in) :: space, ignore
        integer(c_int) :: count
        type(camera_view) :: cam
        real(c_float) :: ray(7)

        call screen_ray(x, y, space, cam, ray)
        count = pick_ray(ray(1:3), ray(4:6), max_distance, ignore, cam)
    end function api_scene_pick_at

    function pick_ray(origin, heading, max_distance, ignore, cam) result(count)
        real(c_float), intent(in) :: origin(3), heading(3), max_distance
        integer(c_int), intent(in) :: ignore
        type(camera_view), intent(in) :: cam
        integer(c_int) :: count
        real(c_float) :: direction(3), length
        integer :: ignored, pass_count, p, slot, slots, model, entity
        integer(c_int32_t) :: handle

        pick_count = 0
        pick_entity_data = -1
        pick_part_data = 0
        pick_kind_data = 0
        direction = heading
        count = 0
        if (.not. ieee_is_finite(max_distance)) return
        if (max_distance <= 0.0_c_float) return
        if (.not. all(ieee_is_finite(origin))) return
        if (.not. all(ieee_is_finite(direction))) return
        length = norm2(direction)
        if (length < 1.0e-9_c_float) return
        direction = direction / length
        ignored = scene_entities%resolve(int(ignore))
        ! Erst die Körperwelt: die vorhandenen Strahlen, je Körper der erste Durchgang.
        call scene_entities%raycast_bodies_all(physics, origin, direction, max_distance, ignored, body_passes, pass_count)
        do p = 1, min(pass_count, MAX_BODY_PASSES)
            entity = body_passes(p)%entity
            if (entity < 0) cycle
            slot = entity + 1
            if (.not. scene_entities%in_world(slot)) cycle
            if (entity == ignored) cycle
            if (already_hit(entity)) cycle
            handle = scene_entities%handle_of(entity)
            call add_hit(handle, entity, body_passes(p)%distance, body_passes(p)%point, body_passes(p)%normal, 0, 1)
        end do
        ! Dann die Entities ohne Körper: Modellrahmen mit Dreiecken.
        slots = scene_entities%slot_count()
        do slot = 0, slots - 1
            if (.not. scene_entities%in_world(slot + 1)) cycle
            if (slot == ignored) cycle
            model = scene_entities%model_of(slot + 1)
            if (model < 1) cycle
            if (physics%kind(slot + 1) == BODY_NONE) call pick_model(slot, model, origin, direction, max_distance, cam)
        end do
        ! add_hit nimmt schon in der richtigen Folge auf.
        count = int(pick_count, c_int)
    end function pick_ray

    ! Ob die Entity (Nummer ab 0) schon in der Trefferliste steht.
    logical function already_hit(entity) result(found)
        integer, intent(in) :: entity
        integer :: i

        found = .false.
        do i = 1, pick_count
            if (int(pick_entity_data(i)) == int(scene_entities%handle_of(entity))) then
                found = .true.
                return
            end if
        end do
    end function already_hit

    ! Entity ohne Körper: erst sein Rahmen, dann die Dreiecke des Modells (bis PICK_TRIANGLE_LIMIT); darüber und bei
    ! bewegten Modellen ohne Dreiecke auf der CPU gilt der Hüllquader.
    subroutine pick_model(slot, model, origin, direction, max_distance, cam)
        integer, intent(in) :: slot, model
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        type(camera_view), intent(in) :: cam

        type(model_record), pointer :: shape
        real(c_float) :: matrix(4, 4), inverse(4, 4), o_local(3), d_local(3), point_local(3), normal_local(3)
        real(c_float) :: point(3), normal(3), normal_world(3), t, best, part_normal(3), entry, exit_distance, box_normal(3)
        integer :: triangle, triangles, best_part
        logical :: starts_inside, box_hit, tri_hit, precise

        shape => model_files%loaded_model(model)
        if (.not. associated(shape)) return
        matrix = shown_matrix(slot, cam)
        inverse = inverse_affine(matrix)
        o_local = matmul(inverse(1:3, 1:3), origin) + inverse(1:3, 4)
        d_local = matmul(inverse(1:3, 1:3), direction)
        call ray_box(o_local, d_local, shape%low, shape%high, max_distance, entry, exit_distance, box_normal, &
                     starts_inside, box_hit)
        if (.not. box_hit) return
        best = huge(best)
        best_part = 0
        normal_local = 0.0_c_float
        precise = .false.
        if (allocated(shape%collision_points)) then
            if (allocated(shape%collision_indices)) then
                triangles = size(shape%collision_indices) / 3
                if (triangles <= PICK_TRIANGLE_LIMIT) then
                    precise = .true.
                    do triangle = 1, triangles
                        call ray_triangle(o_local, d_local, &
                                          shape%collision_points(:, shape%collision_indices(3 * triangle - 2) + 1), &
                                          shape%collision_points(:, shape%collision_indices(3 * triangle - 1) + 1), &
                                          shape%collision_points(:, shape%collision_indices(3 * triangle) + 1), &
                                          max_distance, t, part_normal, tri_hit)
                        if (.not. tri_hit) cycle
                        if (t >= best) cycle
                        best = t
                        normal_local = part_normal
                        best_part = part_of_triangle(shape, 3 * triangle)
                    end do
                end if
            end if
        end if
        if (best == huge(best)) then
            if (precise) return
            ! Hüllquader: Eintrittspunkt und Flächennormale (nur, wenn die Dreiecke nicht auf der CPU liegen).
            if (starts_inside) return
            best = entry
            normal_local = box_normal
            best_part = 0
        end if
        point_local = o_local + d_local * best
        point = matmul(matrix(1:3, 1:3), point_local) + matrix(1:3, 4)
        normal_world = matmul(transpose(inverse(1:3, 1:3)), normal_local)
        if (norm2(normal_world) < 1.0e-9_c_float) return
        normal = normalize(normal_world)
        if (dot_product(normal, direction) > 0.0_c_float) normal = -normal
        call add_hit(scene_entities%handle_of(slot), slot, best, point, normal, best_part, 2)
    end subroutine pick_model

    ! Weltmatrix der Entity (slot ab 0), wie das Bild sie zeigt: Billboards (upright, full, view) der Kamera cam
    ! zugedreht, wie face_camera es beim Zusammenstellen tut. Ohne Billboard die Weltmatrix unverändert. Knoten mit
    ! eigener Ausrichtung (rig%billboard) kennt die Auswahl nicht; sie trifft das Modell in seiner Ruhelage.
    function shown_matrix(slot, cam) result(matrix)
        integer, intent(in) :: slot
        type(camera_view), intent(in) :: cam
        real(c_float) :: matrix(4, 4)

        matrix = scene_entities%world_matrix(slot + 1)
        if (billboard_mode(slot) /= 0) call turn_to_camera(matrix, int(billboard_mode(slot)), cam)
    end function shown_matrix

    ! Modellteil, zu dem eine Indexstelle (ab 1) gehört; 0, wenn keiner passt.
    pure integer function part_of_triangle(shape, position) result(part)
        type(model_record), intent(in) :: shape
        integer, intent(in) :: position
        integer :: k

        part = 0
        if (.not. allocated(shape%parts)) return
        do k = 1, size(shape%parts)
            if (position > shape%parts(k)%original_first) then
                if (position <= shape%parts(k)%original_first + shape%parts(k)%original_count) then
                    part = k
                    return
                end if
            end if
        end do
    end function part_of_triangle

    ! Nimmt einen Treffer auf, nach Entfernung und dann Platz geordnet; mehr als MAX_PICK_HITS bleiben die nächsten.
    subroutine add_hit(handle, slot, distance, point, normal, part, kind)
        integer(c_int32_t), intent(in) :: handle
        integer, intent(in) :: slot, part, kind
        real(c_float), intent(in) :: distance, point(3), normal(3)

        integer :: at, i, first

        if (distance <= 0.0_c_float) return
        if (pick_count >= MAX_PICK_HITS) then
            if (distance >= pick_hit_data(7 * (pick_count - 1) + 1)) return
            pick_count = pick_count - 1
        end if
        at = pick_count + 1
        do i = 1, pick_count
            first = 7 * (i - 1) + 1
            if (distance < pick_hit_data(first)) then
                at = i
                exit
            end if
            if (distance == pick_hit_data(first)) then
                if (slot < slot_of(pick_entity_data(i))) then
                    at = i
                    exit
                end if
            end if
        end do
        do i = pick_count, at, -1
            pick_hit_data(7 * i + 1:7 * i + 7) = pick_hit_data(7 * (i - 1) + 1:7 * (i - 1) + 7)
            pick_entity_data(i + 1) = pick_entity_data(i)
            pick_part_data(i + 1) = pick_part_data(i)
            pick_kind_data(i + 1) = pick_kind_data(i)
        end do
        pick_hit_data(7 * (at - 1) + 1) = distance
        pick_hit_data(7 * (at - 1) + 2:7 * (at - 1) + 4) = point
        pick_hit_data(7 * (at - 1) + 5:7 * (at - 1) + 7) = normal
        pick_entity_data(at) = int(handle, c_int32_t)
        pick_part_data(at) = int(part, c_int32_t)
        pick_kind_data(at) = int(kind, c_int32_t)
        pick_count = pick_count + 1
    end subroutine add_hit

    ! Platz einer Kennung (untere Bits), für den Gleichstand bei gleicher Entfernung.
    pure integer function slot_of(handle) result(slot)
        integer(c_int32_t), intent(in) :: handle

        slot = iand(int(handle), ENTITY_CAPACITY - 1)
    end function slot_of

    ! Rechteckauswahl über die projizierten Hüllquader der sichtbaren Entities. Liefert die Zahl der Kennungen
    ! (höchstens MAX_BOX_HITS); sie stehen in pick_entities. x0/y0 und x1/y1 in Einheiten der Zeichenfläche (720
    ! hoch, y nach unten), wie mouse-values; space 0 nimmt das aktive viewport-Rechteck.
    function api_pick_box(x0, y0, x1, y1, space) result(count)
        real(c_float), intent(in) :: x0, y0, x1, y1
        integer(c_int), intent(in) :: space
        integer(c_int) :: count

        type(camera_view) :: cam
        real(c_float) :: rect(4), aspect, view_projection(4, 4), low(3), high(3), matrix(4, 4)
        real(c_float) :: left, right, top, bottom, screen_left, screen_right, screen_top, screen_bottom
        real(c_float) :: sx, sy, point(3)
        type(model_record), pointer :: shape
        integer :: slot, slots, model, corner
        logical :: ok, any_front, any_behind, intersects

        pick_entity_data = -1
        count = 0
        if (.not. ieee_is_finite(x0) .or. .not. ieee_is_finite(y0)) return
        if (.not. ieee_is_finite(x1) .or. .not. ieee_is_finite(y1)) return
        call pick_camera_of(int(space), cam, rect, aspect, x0, y0)
        view_projection = camera_matrix(cam, aspect)
        left = (min(x0, x1) - rect(1)) / rect(3)
        right = (max(x0, x1) - rect(1)) / rect(3)
        top = (min(y0, y1) - rect(2)) / rect(4)
        bottom = (max(y0, y1) - rect(2)) / rect(4)
        slots = scene_entities%slot_count()
        do slot = 0, slots - 1
            if (.not. scene_entities%in_world(slot + 1)) cycle
            model = scene_entities%model_of(slot + 1)
            if (model < 1) cycle
            shape => model_files%loaded_model(model)
            low = shape%low
            high = shape%high
            matrix = shown_matrix(slot, cam)
            any_front = .false.
            any_behind = .false.
            screen_left = huge(screen_left)
            screen_right = -huge(screen_right)
            screen_top = huge(screen_top)
            screen_bottom = -huge(screen_bottom)
            do corner = 0, 7
                point = [merge(high(1), low(1), btest(corner, 0)), merge(high(2), low(2), btest(corner, 1)), &
                         merge(high(3), low(3), btest(corner, 2))]
                point = matmul(matrix(1:3, 1:3), point) + matrix(1:3, 4)
                call project(view_projection, point, sx, sy, ok)
                if (.not. ok) then
                    any_behind = .true.
                    cycle
                end if
                any_front = .true.
                screen_left = min(screen_left, sx)
                screen_right = max(screen_right, sx)
                screen_top = min(screen_top, sy)
                screen_bottom = max(screen_bottom, sy)
            end do
            if (.not. any_front) cycle
            intersects = .true.
            if (.not. any_behind) then
                if (screen_right < left) intersects = .false.
                if (screen_left > right) intersects = .false.
                if (screen_bottom < top) intersects = .false.
                if (screen_top > bottom) intersects = .false.
            end if
            if (.not. intersects) cycle
            if (count >= MAX_BOX_HITS) exit
            count = count + 1
            pick_entity_data(count) = scene_entities%handle_of(slot)
        end do
    end function api_pick_box

    ! Bildpunkt eines Weltpunkts in normierten Bildkoordinaten (0 links/oben, 1 rechts/unten); ok falsch hinter der
    ! Kamera.
    pure subroutine project(view_projection, point, x, y, ok)
        real(c_float), intent(in) :: view_projection(4, 4), point(3)
        real(c_float), intent(out) :: x, y
        logical, intent(out) :: ok

        real(c_float) :: clip(4)

        clip = matmul(view_projection, [point, 1.0_c_float])
        ok = clip(4) > 1.0e-5_c_float
        x = 0.0_c_float
        y = 0.0_c_float
        if (.not. ok) return
        x = 0.5_c_float + 0.5_c_float * clip(1) / clip(4)
        y = 0.5_c_float - 0.5_c_float * clip(2) / clip(4)
    end subroutine project

    ! Endgültige Reihenfolge des Aufrufs: Die Aufnahme hält die Ordnung nach Entfernung bereits ein; gleiche
    ! Entfernungen bleiben in der Folge der Plätze (die Körper kommen zuerst, dann steigende Plätze).
    function api_pick_capacity() result(capacity)
        integer(c_int) :: capacity

        capacity = int(MAX_PICK_HITS, c_int)
    end function api_pick_capacity

    function api_pick_entities() result(address)
        type(c_ptr) :: address

        address = c_loc(pick_entity_data)
    end function api_pick_entities

    function api_pick_hits() result(address)
        type(c_ptr) :: address

        address = c_loc(pick_hit_data)
    end function api_pick_hits

    function api_pick_parts() result(address)
        type(c_ptr) :: address

        address = c_loc(pick_part_data)
    end function api_pick_parts

    function api_pick_kinds() result(address)
        type(c_ptr) :: address

        address = c_loc(pick_kind_data)
    end function api_pick_kinds

    ! Markierung einer Entity für das Hervorheben: 0 aus, 1 bis 8 eine Farbe (api_pick%HIGHLIGHT_PALETTE).
    subroutine api_set_entity_highlight(entity_handle, value)
        integer(c_int), intent(in) :: entity_handle, value
        integer :: entity, wanted

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. allocated(highlight)) return
        wanted = min(max(int(value), 0), HIGHLIGHT_COLORS)
        if (highlight(entity) /= 0 .and. wanted == 0) highlight_used = max(highlight_used - 1, 0)
        if (highlight(entity) == 0 .and. wanted /= 0) highlight_used = highlight_used + 1
        highlight(entity) = int(wanted, c_int32_t)
    end subroutine api_set_entity_highlight

    function api_entity_highlight(entity_handle) result(value)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: value
        integer :: entity

        value = 0
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (.not. allocated(highlight)) return
        value = int(highlight(entity), c_int)
    end function api_entity_highlight

    ! Die Farbe einer Markierung (linear); 0 für aus. Für das Zeichnen in engine_highlight.
    function pick_highlight_color(value) result(color)
        integer, intent(in) :: value
        real(c_float) :: color(4)

        color = highlight_color(value)
    end function pick_highlight_color

end module api_pick
