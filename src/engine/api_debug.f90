! Skript-API und Engine-Seite der Debug-Ansichten: Linien im Bild, mit denen man beim Entwickeln sieht, was sonst
! unsichtbar ist (Rechenkern: debug_lines, Zeichnen: line_overlay), und die Zeiten des Bildes für eine Anzeige.
! Die Prozeduren api_<name> setzen api/script_api.txt um; sie dürfen keine Lua-Fehler auslösen.
!
! Zwei Quellen von Linien: Skripte zeichnen selbst (draw_line und Verwandte; eine Strecke lebt einen Schritt der
! Spiellogik oder so viele Sekunden, wie verlangt), und die Engine zeichnet eingeschaltete Ansichten je Bild aus
! ihrem eigenen Zustand (collect_debug_lines, am Ende von engine_collect_scene). Ansichten haben Nummern (VIEW_*);
! die mit VIEW_PATHS zeichnet nicht die Engine, sondern die Skriptschicht, die danach fragt.
! Ist nichts eingeschaltet und nichts verlangt, entsteht keine Strecke, und das Bild ist dasselbe wie ohne.
module api_debug
    use, intrinsic :: iso_c_binding, only: c_bool, c_f_pointer, c_float, c_int, c_int32_t, c_loc, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64, compiler_version, compiler_options
    use :: animation, only: quaternion_matrix
    use :: physics_diagnostics, only: LIMIT_LINES
    use :: bodies, only: BODY_DYNAMIC, BODY_NONE, BODY_STATIC, JOINT_NONE, SHAPE_BOX, SHAPE_CAPSULE, SHAPE_MESH, SHAPE_SPHERE
    use :: engine_world, only: MAX_MODELS, model_far, model_instances
    use :: engine_world, only: batches, cut_frames, LIMIT_KINDS, limit_missed, shadow_batches
    use :: engine_world, only: batch_count, contacts, debug_held, debug_range, debug_shown, debug_views, frame_counts, &
        frame_times, last_visible, light_buried, light_color, light_cone, light_count, light_direction, &
        light_grid, light_on, light_position, light_range, matrices, model_files, navigation, particles, physics, &
        scatter_shown, stream_stats, scene_entities, shadow_batch_count, shadow_stats, TICK, time_running, TIME_SECTIONS, view_camera, &
        worst_cursor, worst_frames, zone_world
    use :: math3d, only: inverse_affine
    use :: api_meshes, only: mesh_edit_bytes
    use :: meshes, only: resident_mesh_bytes
    use :: prefetch, only: prefetch_pending
    use :: textures, only: resident_texture_bytes, resident_textures
    use :: pipelines, only: SHADOW_CASCADES
    use :: renderer, only: frame_scene, camera_draw_counts
    use :: zones, only: ZONE_BOX, ZONE_MESH, ZONE_SPHERE
    use :: engine_area_environment, only: area_world
    use :: engine_world, only: occlusion_hidden, occlusion_rastered, occlusion_triangles, light_card
    use :: runtime_limits, only: limit_miss
    use :: engine_world, only: shared_text
    use :: platform, only: gpu_description
    use :: build_version, only: FEN_VERSION
    implicit none
    private

    public :: api_draw_line, api_draw_box, api_draw_sphere, api_draw_point, api_draw_cone, api_set_debug_view, &
        api_debug_view, api_set_debug_range, api_set_debug_nav_area, api_frame_times, api_frame_counts, api_stream_stats, api_shadow_counts, &
        api_system_info
    public :: collect_debug_lines, expire_debug_lines, engine_note_time, engine_close_times

    ! Rückgabe von frame_counts: die 22 Zahlen des Bildes, dahinter die Netzaufrufe der Hauptkamera und der
    ! Nebenansicht.
    integer(c_int32_t), target, save :: camera_frame_counts(28) = 0

    ! Ansichten: feste Körper (mit Leitern und Gelenken), Zonen, Gitter der Wegfindung, Messpunkte des indirekten
    ! Lichts, Lampen, Schattenstufen der Sonne, Kontakte; Wege der NPCs zeichnen die Skripte. Die Nummern 7, 9 und 10
    ! sind frei.
    integer, parameter, public :: VIEW_BODIES = 1, VIEW_ZONES = 2, VIEW_NAV = 3, VIEW_PROBES = 4, VIEW_LIGHTS = 5, &
                                  VIEW_SHADOWS = 6, VIEW_PATHS = 8, VIEW_CONTACTS = 11
    integer, parameter, public :: VIEW_COUNT = 11
    ! Abschnitte eines Bildes für engine_note_time: das ganze Bild, feste Körper und Berührungen, Skript, Szene
    ! aufbereiten, Hochladen und Zeichnen (mit VSync samt Warten auf den Bildaufbau), davon der Schattendurchgang
    ! (die Abgabe seiner Zeichenaufrufe; was die Grafikkarte daran rechnet, steckt nicht darin).
    integer, parameter, public :: TIME_FRAME = 1, TIME_PHYSICS = 2, TIME_SCRIPT = 3, TIME_SCENE = 4, TIME_DRAW = 5, &
                                  TIME_SHADOWS = 6

    ! Dreiecke von Netz-Körpern nur in dieser Nähe zur Kamera und höchstens so viele je Bild: Ein Level hat
    ! Hunderttausende.
    real(c_float), parameter :: MESH_RANGE = 10.0_c_float
    integer, parameter :: MESH_TRIANGLES = 6000
    ! Gitter der Wegfindung und Messpunkte nur so viele Zellen weit um die Kamera.
    integer, parameter :: NAV_CELLS = 40, PROBE_CELLS = 8
    ! Bereich des Gitters, den set_debug_nav_area wählt (Vorschau des Editors): um einen festen Punkt statt um das Auge,
    ! höchstens so viele Zellen je Richtung (161 × 161 Zellen bleiben mit zwei Strecken je Zelle unter dem Vorrat von
    ! 65.536 Strecken); was darüber hinausgeht, begrenzt ein weißer Doppelrahmen (nicht gezeigt, nicht: nicht begehbar).
    integer, parameter :: NAV_AREA_CELLS = 80
    real(c_float), parameter :: NAV_EDGE_COLOR(4) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]
    ! Gewählter Bereich: Mitte (x, Höhe des Rahmens, z) und Reichweite in Metern; 0 heißt um das Auge.
    real(c_float), save :: nav_area_center(3) = 0.0_c_float, nav_area_reach = 0.0_c_float
    ! Wie stark neue Zeiten in den geglätteten Wert eingehen.
    real(c_float), parameter :: TIME_BLEND = 0.1_c_float

    real(c_float), parameter :: STATIC_COLOR(4) = [0.55_c_float, 0.62_c_float, 0.75_c_float, 1.0_c_float]
    real(c_float), parameter :: AWAKE_COLOR(4) = [0.25_c_float, 1.0_c_float, 0.35_c_float, 1.0_c_float]
    real(c_float), parameter :: ASLEEP_COLOR(4) = [0.25_c_float, 0.5_c_float, 1.0_c_float, 1.0_c_float]
    real(c_float), parameter :: FIGURE_COLOR(4) = [1.0_c_float, 0.9_c_float, 0.15_c_float, 1.0_c_float]
    real(c_float), parameter :: GUIDED_COLOR(4) = [1.0_c_float, 0.5_c_float, 0.1_c_float, 1.0_c_float]
    real(c_float), parameter :: MESH_COLOR(4) = [0.6_c_float, 0.6_c_float, 0.7_c_float, 0.55_c_float]
    real(c_float), parameter :: LADDER_COLOR(4) = [0.9_c_float, 0.4_c_float, 0.9_c_float, 1.0_c_float]
    real(c_float), parameter :: JOINT_COLOR(4) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]
    real(c_float), parameter :: ZONE_COLOR(4) = [0.1_c_float, 0.9_c_float, 0.9_c_float, 1.0_c_float]
    ! Zonen mit Umgebung (Bereiche) in eigener Farbe, damit man sie unter den übrigen erkennt.
    real(c_float), parameter :: AREA_COLOR(4) = [1.0_c_float, 0.55_c_float, 0.95_c_float, 1.0_c_float]
    real(c_float), parameter :: NAV_COLOR(4) = [0.2_c_float, 0.85_c_float, 0.45_c_float, 0.8_c_float]
    real(c_float), parameter :: BLOCKED_COLOR(4) = [0.9_c_float, 0.25_c_float, 0.2_c_float, 0.7_c_float]
    real(c_float), parameter :: OPEN_COLOR(4) = [0.3_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]
    real(c_float), parameter :: SHUT_COLOR(4) = [1.0_c_float, 0.2_c_float, 0.6_c_float, 1.0_c_float]
    real(c_float), parameter :: HIT_COLOR(4) = [1.0_c_float, 0.35_c_float, 0.3_c_float, 1.0_c_float]
    real(c_float), parameter :: CASCADE_COLORS(4, 4) = reshape([1.0_c_float, 0.3_c_float, 0.3_c_float, 1.0_c_float, &
                                                                1.0_c_float, 0.8_c_float, 0.2_c_float, 1.0_c_float, &
                                                                0.3_c_float, 1.0_c_float, 0.4_c_float, 1.0_c_float, &
                                                                0.3_c_float, 0.6_c_float, 1.0_c_float, 1.0_c_float], [4, 4])

contains

    subroutine api_draw_line(from_x, from_y, from_z, to_x, to_y, to_z, red, green, blue, seconds)
        real(c_float), intent(in) :: from_x, from_y, from_z, to_x, to_y, to_z, red, green, blue, seconds

        integer :: before

        call ready()
        before = debug_held%dropped
        call debug_held%line([from_x, from_y, from_z], [to_x, to_y, to_z], [red, green, blue, 1.0_c_float], seconds)
        call limit_miss("Debug-Strecken", debug_held%dropped - before, 65536)
    end subroutine api_draw_line

    subroutine api_draw_box(x, y, z, half_x, half_y, half_z, yaw, red, green, blue, seconds)
        real(c_float), intent(in) :: x, y, z, half_x, half_y, half_z, yaw, red, green, blue, seconds

        integer :: before

        call ready()
        before = debug_held%dropped
        call debug_held%box([x, y, z], [half_x, half_y, half_z], [red, green, blue, 1.0_c_float], yaw_axes(yaw), seconds)
        call limit_miss("Debug-Strecken", debug_held%dropped - before, 65536)
    end subroutine api_draw_box

    subroutine api_draw_sphere(x, y, z, radius, red, green, blue, seconds)
        real(c_float), intent(in) :: x, y, z, radius, red, green, blue, seconds

        integer :: before

        call ready()
        before = debug_held%dropped
        call debug_held%sphere([x, y, z], radius, [red, green, blue, 1.0_c_float], seconds)
        call limit_miss("Debug-Strecken", debug_held%dropped - before, 65536)
    end subroutine api_draw_sphere

    subroutine api_draw_point(x, y, z, size, red, green, blue, seconds)
        real(c_float), intent(in) :: x, y, z, size, red, green, blue, seconds

        integer :: before

        call ready()
        before = debug_held%dropped
        call debug_held%point([x, y, z], size, [red, green, blue, 1.0_c_float], seconds)
        call limit_miss("Debug-Strecken", debug_held%dropped - before, 65536)
    end subroutine api_draw_point

    subroutine api_draw_cone(x, y, z, direction_x, direction_y, direction_z, length, half_angle, red, green, blue, seconds)
        real(c_float), intent(in) :: x, y, z, direction_x, direction_y, direction_z, length, half_angle, red, green, blue, seconds

        real(c_float) :: direction(3), size
        integer :: before

        direction = [direction_x, direction_y, direction_z]
        size = norm2(direction)
        if (size < 1.0e-6_c_float) return

        call ready()
        before = debug_held%dropped
        call debug_held%cone([x, y, z], direction / size, length, half_angle, [red, green, blue, 1.0_c_float], seconds)
        call limit_miss("Debug-Strecken", debug_held%dropped - before, 65536)
    end subroutine api_draw_cone

    subroutine api_set_debug_view(view, on)
        integer(c_int), intent(in) :: view
        logical(c_bool), intent(in) :: on

        if (view < 1 .or. view > VIEW_COUNT) return
        if (on) then
            if (view == VIEW_CONTACTS) call physics%diagnostics%enable(.true., size(physics%candidate_a))
            debug_views = ibset(debug_views, view)
        else
            debug_views = ibclr(debug_views, view)
        end if
    end subroutine api_set_debug_view

    function api_debug_view(view) result(on)
        integer(c_int), intent(in) :: view
        logical(c_bool) :: on

        on = .false._c_bool
        if (view >= 1 .and. view <= VIEW_COUNT) on = logical(btest(debug_views, view), c_bool)
    end function api_debug_view

    subroutine api_set_debug_range(range)
        real(c_float), intent(in) :: range

        debug_range = max(1.0_c_float, range)
    end subroutine api_set_debug_range

    ! Bereich der Ansicht des Gitters der Wegfindung: um (x, z) bis reach Meter, unabhängig von der Entfernung zur
    ! Kamera; y ist die Höhe des Rahmens, der zeigt, wo die Anzeige endet. reach 0 (oder weniger) stellt die Vorgabe her.
    subroutine api_set_debug_nav_area(x, y, z, reach)
        real(c_float), intent(in) :: x, y, z, reach

        nav_area_center = [x, y, z]
        nav_area_reach = 0.0_c_float
        if (reach > 0.0_c_float) nav_area_reach = reach
    end subroutine api_set_debug_nav_area

    ! Angaben über das System; 1 bis 3 Grafikkarte und Treiber, wie SDL sie beim Öffnen des Geräts meldet
    ! (platform), 4 der Compiler, mit dem die Engine übersetzt ist, 5 seine Optionen (daraus das Profil), 6 die Fassung
    ! der Engine (version in fpm.toml, wie fen --version). Leer, wenn unbekannt.
    function api_system_info(kind) result(address)
        integer(c_int), intent(in) :: kind
        type(c_ptr) :: address

        if (kind == 4) then
            address = shared_text(compiler_version())
        else if (kind == 5) then
            address = shared_text(compiler_options())
        else if (kind == 6) then
            address = shared_text(FEN_VERSION)
        else
            address = shared_text(gpu_description(int(kind)))
        end if
    end function api_system_info

    function api_frame_times() result(address)
        type(c_ptr) :: address

        address = c_loc(frame_times)
    end function api_frame_times

    ! Füllt die Zahlen des letzten Bildes und liefert ihre Adresse.
    function api_frame_counts() result(address)
        type(c_ptr) :: address

        frame_counts = 0
        frame_counts(1) = int(scene_entities%count(), c_int32_t)
        frame_counts(2) = int(last_visible, c_int32_t)
        frame_counts(3) = int(batch_count, c_int32_t)
        frame_counts(4) = int(shadow_batch_count, c_int32_t)
        frame_counts(5) = int(physics%dynamic_count, c_int32_t)
        frame_counts(6) = int(physics%active_count, c_int32_t)
        frame_counts(7) = int(count(light_on(:light_count)), c_int32_t)
        frame_counts(8) = int(particles%count, c_int32_t)
        frame_counts(9) = int(scatter_shown, c_int32_t)
        frame_counts(10) = int(debug_shown%count, c_int32_t)
        frame_counts(11) = int(contacts, c_int32_t)
        frame_counts(12) = int(physics%pair_count, c_int32_t)
        frame_counts(13) = int(debug_shown%dropped, c_int32_t)
        ! Was im letzten Bild fehlte, weil ein Vorrat voll war (engine_limits), je Art; dann die Zahl der Bilder
        ! seit dem Start, in denen etwas fehlte, und die Größe der beiden Vorräte an Zeichenaufträgen.
        frame_counts(14:13 + LIMIT_KINDS) = int(limit_missed, c_int32_t)
        frame_counts(20) = int(cut_frames, c_int32_t)
        frame_counts(21) = int(size(batches), c_int32_t)
        frame_counts(22) = int(size(shadow_batches), c_int32_t)
        camera_frame_counts(:22) = frame_counts(:22)
        camera_frame_counts(23:28) = int(reshape(camera_draw_counts, [6]), c_int32_t)
        address = c_loc(camera_frame_counts)
    end function api_frame_counts

    ! Zahlen zum Speicher, für Welten, die nachladen: Modelle im Cache, Texturen, Megabyte der Netze und der Texturen
    ! auf der Grafikkarte, wie oft das Hauptprogramm eine Modelldatei selbst lesen musste (seit dem Start), offene
    ! Aufträge des Ladens im Hintergrund, Megabyte Hauptspeicher des Prozesses; zuletzt die Megabyte, die die Schicht
    ! bearbeitbarer Netze hält (Zähler der Engine, für Leckproben).
    function api_stream_stats() result(address)
        type(c_ptr) :: address

        real(c_float), parameter :: MEGABYTE = 1048576.0_c_float
        integer(int64) :: pages, resident
        integer, allocatable :: depth(:)
        real(c_float) :: shown
        integer :: unit, status, models, pass, m, far

        stream_stats = 0.0_c_float
        stream_stats(1) = real(model_files%resident_count(), c_float)
        stream_stats(2) = real(resident_textures, c_float)
        stream_stats(3) = real(resident_mesh_bytes, c_float) / MEGABYTE
        stream_stats(4) = real(resident_texture_bytes, c_float) / MEGABYTE
        stream_stats(5) = real(model_files%sync_read_count(), c_float)
        stream_stats(6) = real(prefetch_pending(), c_float)
        ! Linux nennt die belegten Seiten des Prozesses in /proc/self/statm (zweite Zahl; eine Seite hat 4096 Bytes).
        open (newunit=unit, file="/proc/self/statm", status="old", action="read", iostat=status)
        if (status == 0) then
            read (unit, *, iostat=status) pages, resident
            close (unit)
            if (status == 0) stream_stats(7) = real(resident, c_float) * 4096.0_c_float / MEGABYTE
        end if
        ! Dreiecke der Entities im letzten Bild (ohne Schattenkarte, Bewuchs und Partikel): alle, dann je Stufe.
        ! Die Stufe eines Modells ist die Nummer seiner automatischen Stufe, bei Fernfassungen von Hand seine Tiefe
        ! in deren Kette.
        models = min(model_files%count(), MAX_MODELS)
        allocate (depth(models))
        do m = 1, models
            depth(m) = min(model_files%level_of(m), 3)
        end do
        do pass = 1, 3
            do m = 1, models
                far = model_far(m)
                if (far < 1 .or. far > models) cycle
                ! Eine automatische Stufe kennt ihre Nummer selbst (die Kette kann eine überspringen).
                if (model_files%level_of(far) > 0) cycle
                depth(far) = max(depth(far), min(depth(m) + 1, 3))
            end do
        end do
        do m = 1, models
            if (model_instances(m) == 0) cycle
            shown = real(model_instances(m), c_float) * real(model_files%triangles_of(m), c_float)
            stream_stats(8) = stream_stats(8) + shown
            if (depth(m) > 0) then
                stream_stats(8 + depth(m)) = stream_stats(8 + depth(m)) + shown
            else
                stream_stats(12) = stream_stats(12) + shown
            end if
        end do
        ! Dreiecke in der Schattenkarte im letzten Bild, alle Ansichten zusammen.
        stream_stats(13) = sum(real(shadow_stats(3, :), c_float))
        stream_stats(14) = real(occlusion_hidden, c_float)
        stream_stats(15) = real(occlusion_rastered, c_float)
        stream_stats(16) = real(occlusion_triangles, c_float)
        ! Bytes, die die Schicht bearbeitbarer Netze hält (für Leckproben; der Hauptspeicher des Prozesses taugt dafür
        ! im Profil sanitize nicht, weil der Address-Sanitizer Freigegebenes behält).
        stream_stats(17) = real(mesh_edit_bytes(), c_float) / MEGABYTE
        address = c_loc(stream_stats)
    end function api_stream_stats

    ! Adresse der Kennzahlen der Schattenkarte im letzten Bild: je Ansicht (1 bis 4 die Stufen der Sonne, 5 bis 8
    ! die Strahler) drei Zahlen hintereinander: Aufträge, Exemplare, Dreiecke.
    function api_shadow_counts() result(address)
        type(c_ptr) :: address

        address = c_loc(shadow_stats)
    end function api_shadow_counts

    ! Rechnet seconds dem Abschnitt section des laufenden Bildes an (ein Abschnitt kann je Bild mehrmals laufen).
    subroutine engine_note_time(section, seconds)
        integer, intent(in) :: section
        real(c_float), intent(in) :: seconds

        if (section < 1 .or. section > TIME_SECTIONS) return
        time_running(section) = time_running(section) + 1000.0_c_float * seconds
    end subroutine engine_note_time

    ! Am Ende jedes Bildes: übernimmt die gesammelten Zeiten geglättet in frame_times und merkt sich das längste
    ! Bild der letzten Zeit.
    subroutine engine_close_times()
        frame_times(:TIME_SECTIONS) = frame_times(:TIME_SECTIONS) + TIME_BLEND * (time_running - frame_times(:TIME_SECTIONS))
        worst_cursor = mod(worst_cursor, size(worst_frames)) + 1
        worst_frames(worst_cursor) = time_running(TIME_FRAME)
        frame_times(TIME_SECTIONS + 1) = maxval(worst_frames)
        time_running = 0.0_c_float
    end subroutine engine_close_times

    ! Zu Beginn jedes Schritts der Spiellogik: Was Skripte im vorigen Schritt gezeichnet haben, vergeht, wenn es
    ! nicht länger leben soll.
    subroutine expire_debug_lines()
        if (allocated(debug_held%values)) call debug_held%expire(TICK)
    end subroutine expire_debug_lines

    ! Stellt die Linien dieses Bildes zusammen: erst die eingeschalteten Ansichten der Engine, dann, was Skripte
    ! verlangt haben. Nach dem Rechnen der Matrizen und Posen aufrufen.
    subroutine collect_debug_lines(scene)
        type(frame_scene), intent(inout) :: scene

        logical :: held

        scene%line_count = 0
        nullify (scene%line_data)
        held = .false.
        if (allocated(debug_held%values)) held = debug_held%count > 0
        ! Nur die Bits der Ansichten, die die Engine selbst zeichnet.
        if (iand(debug_views, ior(2**(VIEW_SHADOWS + 1) - 2, 2**VIEW_CONTACTS)) == 0 .and. .not. held) then
            if (allocated(debug_shown%values)) debug_shown%count = 0
            return
        end if
        call debug_shown%clear()
        if (btest(debug_views, VIEW_BODIES)) call show_bodies()
        if (btest(debug_views, VIEW_ZONES)) call show_zones()
        if (btest(debug_views, VIEW_NAV)) call show_nav()
        if (btest(debug_views, VIEW_PROBES)) call show_probes()
        if (btest(debug_views, VIEW_LIGHTS)) call show_lights()
        if (btest(debug_views, VIEW_SHADOWS) .and. scene%shadows) call show_shadows(scene%shadow_matrix(:, :, :SHADOW_CASCADES))
        if (btest(debug_views, VIEW_CONTACTS)) call show_contacts()
        if (held) call debug_shown%append(debug_held)
        if (btest(debug_views, VIEW_CONTACTS)) then
            if (debug_shown%dropped > 0) call physics%diagnostics%overflow(LIMIT_LINES)
        end if
        scene%line_data => debug_shown%values
        scene%line_count = debug_shown%count
        call limit_miss("Debug-Strecken im Bild", debug_shown%dropped, 65536)
    end subroutine collect_debug_lines

    ! Punkt gelb, Richtung vom ersten zum zweiten Körper rot, Normaldruck grün (1 m = 100 N).
    ! Nur die letzte gelöste Mannigfaltigkeit je Paar; kein zusätzlicher Geometrie- oder Löseraufruf.
    subroutine show_contacts()
        integer :: candidate, point
        real(c_float) :: at(3), normal(3), pressure
        real(c_float), parameter :: POINT_COLOR(4) = [1.0_c_float, 0.9_c_float, 0.1_c_float, 1.0_c_float]
        if (.not. physics%diagnostics%enabled) return
        do candidate = 1, physics%diagnostics%sample_count
            associate (sample => physics%diagnostics%pairs(candidate))
                normal = sample%normal
                do point = 1, sample%count
                    at = sample%points(:, point)
                    if (norm2(at - view_camera%eye) > debug_range) cycle
                    pressure = min(sample%loads(point) / max(physics%step_h, tiny(1.0_c_float)) * 0.01_c_float, 2.0_c_float)
                    call debug_shown%point(at, 0.04_c_float, POINT_COLOR)
                    call debug_shown%line(at, at + normal * 0.2_c_float, HIT_COLOR)
                    call debug_shown%line(at, at - normal * pressure, AWAKE_COLOR)
                end do
            end associate
        end do
    end subroutine show_contacts

    subroutine ready()
        if (.not. allocated(debug_held%values)) call debug_held%clear()
    end subroutine ready

    ! Achsen eines Quaders, der um angle (Bogenmaß) um die Hochachse gedreht steht, wie in der Körperwelt.
    pure function yaw_axes(angle) result(axes)
        real(c_float), intent(in) :: angle
        real(c_float) :: axes(3, 3)

        axes(:, 1) = [cos(angle), 0.0_c_float, -sin(angle)]
        axes(:, 2) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        axes(:, 3) = [sin(angle), 0.0_c_float, cos(angle)]
    end function yaw_axes

    ! Feste Körper in der Form, in der sie kollidieren, farbig nach ihrer Art: unbeweglich grau, wach grün,
    ! schlafend blau, Spielfiguren gelb, vom Skript geführte (ohne Masse) orange. Von Netzen nur die Dreiecke nahe
    ! der Kamera. Dazu Leitern und Gelenke.
    subroutine show_bodies()
        real(c_float), pointer :: sizes(:)
        real(c_float) :: place(3), half(3), color(4), low(3), high(3), spin(4, 4), other(3), anchor(3), axes(3, 3)
        integer, allocatable :: found(:)
        integer :: slot, slots, count, t, shown_triangles, joint

        slots = scene_entities%slot_count()
        if (.not. allocated(physics%kind) .or. slots == 0) return
        call c_f_pointer(scene_entities%array_address(6), sizes, [slots])
        allocate (found(MESH_TRIANGLES))
        shown_triangles = 0
        do slot = 1, min(slots, size(physics%kind))
            if (physics%kind(slot) == BODY_NONE) cycle
            if (.not. scene_entities%is_alive(slot - 1)) cycle
            if (physics%shape(slot) == SHAPE_MESH) then
                if (physics%mesh_index(slot) <= 0 .or. shown_triangles >= MESH_TRIANGLES) cycle
                associate (mesh => physics%meshes(physics%mesh_index(slot)))
                    low = view_camera%eye - min(MESH_RANGE, debug_range)
                    high = view_camera%eye + min(MESH_RANGE, debug_range)
                    if (any(mesh%low > high) .or. any(mesh%high < low)) cycle
                    call mesh%triangles_in_box(low, high, found(:MESH_TRIANGLES - shown_triangles), count)
                    do t = 1, count
                        call debug_shown%triangle(mesh%corner(:, 1, found(t)), mesh%corner(:, 2, found(t)), &
                                                  mesh%corner(:, 3, found(t)), MESH_COLOR)
                    end do
                    shown_triangles = shown_triangles + count
                end associate
                cycle
            end if
            ! Formversatz: die Form um die Mitte, nicht um den Ort der Entity (bodies_offsets.f90).
            place = matrices(1:3, 4, slot) + physics%offset_in_world(slot, physics%yaw(slot), sizes(slot))
            half = physics%half(:, slot) * sizes(slot)
            if (norm2(place - view_camera%eye) - norm2(half) > debug_range) cycle
            color = STATIC_COLOR
            if (physics%kind(slot) == BODY_DYNAMIC) then
                color = merge(ASLEEP_COLOR, AWAKE_COLOR, physics%asleep(slot))
                if (physics%inverse_mass(slot) <= 0.0_c_float) color = GUIDED_COLOR
                if (physics%character(slot)) color = FIGURE_COLOR
            end if
            select case (physics%shape(slot))
            case (SHAPE_BOX)
                if (physics%turns(slot)) then
                    spin = quaternion_matrix(physics%spin(:, slot))
                    axes = spin(1:3, 1:3)
                    call debug_shown%box(place, half, color, axes)
                else if (physics%kind(slot) == BODY_STATIC .or. physics%inverse_mass(slot) <= 0.0_c_float) then
                    call debug_shown%box(place, half, color, yaw_axes(physics%yaw(slot)))
                else
                    call debug_shown%box(place, half, color)
                end if
            case (SHAPE_SPHERE)
                call debug_shown%sphere(place, half(1), color)
            case (SHAPE_CAPSULE)
                if (physics%turns(slot)) then
                    spin = quaternion_matrix(physics%spin(:, slot))
                    axes = spin(1:3, 1:3)
                    call debug_shown%capsule(place, half(1), half(2), color, axes=axes)
                else
                    call debug_shown%capsule(place, half(1), half(2), color)
                end if
            end select
        end do
        do slot = 1, physics%ladder_count
            low = physics%ladder_low(:, slot)
            high = physics%ladder_high(:, slot)
            if (any(high < low)) cycle
            call debug_shown%box(0.5_c_float * (low + high), 0.5_c_float * (high - low), LADDER_COLOR)
        end do
        ! Gelenke: der Ankerpunkt am ersten Körper und eine Strecke zum anderen Körper (oder nur der Punkt, wenn das
        ! Gelenk an der Welt hängt).
        do joint = 1, physics%joint_count
            if (physics%joint_kind(joint) == JOINT_NONE) cycle
            slot = physics%joint_a(joint)
            if (slot < 1 .or. slot > slots) cycle
            place = matrices(1:3, 4, slot) + physics%offset_in_world(slot, physics%yaw(slot), sizes(slot))
            anchor = physics%joint_at_a(:, joint)
            if (physics%turns(slot)) then
                spin = quaternion_matrix(physics%spin(:, slot))
                anchor = matmul(spin(1:3, 1:3), anchor)
            end if
            anchor = place + anchor
            if (norm2(anchor - view_camera%eye) > debug_range) cycle
            call debug_shown%point(anchor, 0.15_c_float, JOINT_COLOR)
            call debug_shown%line(place, anchor, JOINT_COLOR)
            if (physics%joint_b(joint) >= 1 .and. physics%joint_b(joint) <= slots) then
                other = matrices(1:3, 4, physics%joint_b(joint)) + &
                        physics%offset_in_world(physics%joint_b(joint), physics%yaw(physics%joint_b(joint)), &
                                                sizes(physics%joint_b(joint)))
                call debug_shown%line(anchor, other, JOINT_COLOR)
            end if
        end do
    end subroutine show_bodies

    subroutine show_zones()
        integer :: zone, k
        real(c_float) :: color(4)

        do zone = 0, zone_world%highest
            if (zone_world%shape(zone) == 0) cycle
            if (norm2(zone_world%center(:, zone) - view_camera%eye) - norm2(zone_world%half(:, zone)) > debug_range) cycle
            color = ZONE_COLOR
            if (area_world%count > 0) then
                if (area_world%slot_of(zone) > 0) color = AREA_COLOR
            end if
            if (zone_world%shape(zone) == ZONE_BOX) then
                ! Die Zone hält Kosinus und Sinus ihrer Drehung um die Hochachse.
                call debug_shown%box(zone_world%center(:, zone), zone_world%half(:, zone), color, &
                                     yaw_axes(atan2(zone_world%sine(zone), zone_world%cosine(zone))))
            else if (zone_world%shape(zone) == ZONE_SPHERE) then
                call debug_shown%sphere(zone_world%center(:, zone), zone_world%half(1, zone), color)
            else if (zone_world%shape(zone) == ZONE_MESH) then
                ! Die Kanten der Teile (ohne die Diagonalen in einer Fläche).
                do k = 1, size(zone_world%meshes(zone)%outline, 2)
                    call debug_shown%line(zone_world%meshes(zone)%outline(1:3, k), zone_world%meshes(zone)%outline(4:6, k), &
                                          color)
                end do
            end if
        end do
    end subroutine show_zones

    ! Das Gitter der Wegfindung um die Kamera: je begehbarem Boden eine Strecke zu jedem Nachbarn, zu dem es
    ! weitergeht (nach +x und +z, die Gegenrichtung zeichnet der Nachbar); Böden, auf denen keine Figur stehen kann,
    ! als rote Marke; Türen in ihrer eigenen Farbe, je nachdem, ob sie offen sind.
    subroutine show_nav()
        real(c_float) :: here(3), there(3), reach, center(3), low(2), high(2)
        integer :: i, j, l, direction, target, first_i, last_i, first_j, last_j, k
        integer, parameter :: AHEAD_I(2) = [1, 0], AHEAD_J(2) = [0, 1], AHEAD(2) = [1, 3]
        integer, parameter :: STEP_I(4) = [1, -1, 0, 0], STEP_J(4) = [0, 0, 1, -1]

        associate (nav => navigation)
            if (nav%nx <= 0 .or. .not. allocated(nav%count)) return
            if (nav_area_reach > 0.0_c_float) then
                center = nav_area_center
                reach = min(nav_area_reach, NAV_AREA_CELLS * nav%cell)
            else
                center = view_camera%eye
                reach = min(debug_range, NAV_CELLS * nav%cell)
            end if
            first_i = max(1, floor((center(1) - reach - nav%corner(1)) / nav%cell) + 1)
            last_i = min(nav%nx, floor((center(1) + reach - nav%corner(1)) / nav%cell) + 1)
            first_j = max(1, floor((center(3) - reach - nav%corner(2)) / nav%cell) + 1)
            last_j = min(nav%nz, floor((center(3) + reach - nav%corner(2)) / nav%cell) + 1)
            do j = first_j, last_j
                do i = first_i, last_i
                    do l = 1, nav%count(i, j)
                        here = spot(i, j, l)
                        if (.not. nav%walkable(l, i, j)) then
                            call debug_shown%line(here, here + [0.0_c_float, 0.25_c_float * nav%cell, 0.0_c_float], BLOCKED_COLOR)
                            cycle
                        end if
                        do direction = 1, 2
                            target = int(nav%link(AHEAD(direction), l, i, j))
                            if (target <= 0) cycle
                            if (i + AHEAD_I(direction) > nav%nx .or. j + AHEAD_J(direction) > nav%nz) cycle
                            if (.not. nav%walkable(target, i + AHEAD_I(direction), j + AHEAD_J(direction))) cycle
                            there = spot(i + AHEAD_I(direction), j + AHEAD_J(direction), target)
                            call debug_shown%line(here, there, NAV_COLOR)
                        end do
                    end do
                end do
            end do
            do k = 1, nav%door_link_count
                associate (entry => nav%door_links(:, k))
                    i = entry(4)
                    j = entry(5)
                    if (i < first_i .or. i > last_i .or. j < first_j .or. j > last_j) cycle
                    target = int(nav%door_target(entry(2), entry(3), i, j))
                    if (target <= 0) cycle
                    here = spot(i, j, entry(3)) + [0.0_c_float, 0.1_c_float, 0.0_c_float]
                    there = spot(i + STEP_I(entry(2)), j + STEP_J(entry(2)), target) + [0.0_c_float, 0.1_c_float, 0.0_c_float]
                    call debug_shown%line(here, there, merge(OPEN_COLOR, SHUT_COLOR, nav%opened(entry(1))))
                end associate
            end do
            ! Gewählter Bereich, der das Gitter nicht ganz zeigt: Rahmen um das Gezeigte, damit außerhalb nicht wie
            ! unbegehbar aussieht.
            if (nav_area_reach > 0.0_c_float .and. first_i <= last_i .and. first_j <= last_j) then
                if (first_i > 1 .or. first_j > 1 .or. last_i < nav%nx .or. last_j < nav%nz) then
                    low = [nav%corner(1) + real(first_i - 1, c_float) * nav%cell, &
                           nav%corner(2) + real(first_j - 1, c_float) * nav%cell]
                    high = [nav%corner(1) + real(last_i, c_float) * nav%cell, nav%corner(2) + real(last_j, c_float) * nav%cell]
                    ! Doppelt (eine Zelle Abstand nach außen), damit der Rand neben den Strecken der Zellen auffällt.
                    do k = 0, 1
                        low = low - real(k, c_float) * nav%cell
                        high = high + real(k, c_float) * nav%cell
                        call debug_shown%line([low(1), center(2), low(2)], [high(1), center(2), low(2)], NAV_EDGE_COLOR)
                        call debug_shown%line([high(1), center(2), low(2)], [high(1), center(2), high(2)], NAV_EDGE_COLOR)
                        call debug_shown%line([high(1), center(2), high(2)], [low(1), center(2), high(2)], NAV_EDGE_COLOR)
                        call debug_shown%line([low(1), center(2), high(2)], [low(1), center(2), low(2)], NAV_EDGE_COLOR)
                    end do
                end if
            end if
        end associate

    contains

        ! Mitte des Bodens l der Zelle (i, j), knapp über ihm.
        pure function spot(i, j, l) result(place)
            integer, intent(in) :: i, j, l
            real(c_float) :: place(3)

            place = [navigation%corner(1) + (real(i, c_float) - 0.5_c_float) * navigation%cell, &
                     navigation%height(l, i, j) + 0.05_c_float, &
                     navigation%corner(2) + (real(j, c_float) - 0.5_c_float) * navigation%cell]
        end function spot

    end subroutine show_nav

    ! Die Messpunkte des indirekten Lichts um die Kamera als kleine Kreuze in der Farbe ihres Lichts (über die sechs
    ! Richtungen gemittelt); steckende rot. Rechnet die Grafikkarte das Licht, zeigt die Farbe den letzten Stand
    ! im Hauptspeicher, nicht den auf der Karte.
    subroutine show_probes()
        real(c_float) :: place(3), color(4)
        integer :: x, y, z, low(3), high(3)

        if (.not. light_grid%loaded .or. .not. allocated(light_grid%values)) return
        ! Nach einem Rücken steht der Spiegel der Karte an den alten Plätzen; erst ihren Stand zurückholen. Das
        ! kostet je Bild ein Rücklesen (rund 10 ms im 2-m-Fenster); als Debugansicht hingenommen.
        if (light_card%prepared) call light_card%fetch(light_grid, light_buried)
        low = max(1, floor((view_camera%eye - light_grid%origin) / light_grid%spacing) + 1 - PROBE_CELLS)
        high = min(light_grid%counts, floor((view_camera%eye - light_grid%origin) / light_grid%spacing) + 1 + PROBE_CELLS)
        do z = low(3), high(3)
            do y = low(2), high(2)
                do x = low(1), high(1)
                    place = light_grid%origin + real([x, y, z] - 1, c_float) * light_grid%spacing
                    if (norm2(place - view_camera%eye) > debug_range) cycle
                    color(1:3) = sum(light_grid%values(:, :, x, y, z), dim=2) / 6.0_c_float
                    ! Auf den darstellbaren Bereich gestaucht, mit einem Sockel, damit auch dunkle zu sehen sind.
                    color(1:3) = 0.15_c_float + 0.85_c_float * color(1:3) / (1.0_c_float + color(1:3))
                    color(4) = 1.0_c_float
                    if (allocated(light_buried)) then
                        if (light_buried(x, y, z)) color = BLOCKED_COLOR
                    end if
                    call debug_shown%point(place, 0.2_c_float * minval(light_grid%spacing), color)
                end do
            end do
        end do
    end subroutine show_probes

    ! Punktlichter und Strahler: ein Kreuz am Ort in der Farbe des Lichts, ein waagerechter Kreis mit seiner
    ! Reichweite, bei Strahlern der äußere Kegel.
    subroutine show_lights()
        real(c_float) :: color(4), direction(3)
        integer :: light

        do light = 1, light_count
            if (.not. light_on(light)) cycle
            if (norm2(light_position(:, light) - view_camera%eye) - light_range(light) > debug_range) cycle
            color(1:3) = light_color(:, light) / max(1.0_c_float, maxval(light_color(:, light)))
            color(4) = 1.0_c_float
            call debug_shown%point(light_position(:, light), 0.3_c_float, color)
            if (light_cone(2, light) > 0.0_c_float .and. norm2(light_direction(:, light)) > 1.0e-6_c_float) then
                direction = light_direction(:, light) / norm2(light_direction(:, light))
                call debug_shown%cone(light_position(:, light), direction, light_range(light), &
                                      acos(min(1.0_c_float, light_cone(2, light))), color)
            else
                call debug_shown%circle(light_position(:, light), light_range(light), [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                                        [0.0_c_float, 0.0_c_float, 1.0_c_float], color)
            end if
        end do
    end subroutine show_lights

    ! Die Quader der Schattenstufen der Sonne, von der schärfsten (rot) zur weitesten (blau).
    subroutine show_shadows(shadow_matrix)
        real(c_float), intent(in) :: shadow_matrix(:, :, :)

        real(c_float) :: back(4, 4), corners(3, 0:7), corner(4)
        integer :: cascade, c, axis, other

        do cascade = 1, min(size(shadow_matrix, 3), 4)
            ! Die Ansicht der Sonne ist ohne Fluchtpunkt; ihre Umkehrung bringt den Einheitsquader des Bildraums
            ! (x und y von -1 bis 1, Tiefe von 0 bis 1) in die Welt.
            back = inverse_affine(shadow_matrix(:, :, cascade))
            do c = 0, 7
                corner = [merge(1.0_c_float, -1.0_c_float, btest(c, 0)), merge(1.0_c_float, -1.0_c_float, btest(c, 1)), &
                          merge(1.0_c_float, 0.0_c_float, btest(c, 2)), 1.0_c_float]
                corner = matmul(back, corner)
                corners(:, c) = corner(1:3)
            end do
            do c = 0, 7
                do axis = 0, 2
                    other = ibset(c, axis)
                    if (other /= c) call debug_shown%line(corners(:, c), corners(:, other), CASCADE_COLORS(:, cascade))
                end do
            end do
        end do
    end subroutine show_shadows

end module api_debug
