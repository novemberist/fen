! Skript-API der weltzugehörigen Ansichten (view), bis MAX_VIEWS zugleich. Die Kennung nennt Platz und Generation
! des Platzes: (Generation - 1) * MAX_VIEWS + Platz, kein Entityplatz; die erste Ansicht auf Platz 1 heißt also 1.
! GPU-Freigaben werden vor der nächsten Ausgabe abgeholt; CPU und HUD werden sofort invalidiert.
module api_views
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_f_pointer, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: api_animation, only: api_node_matrix, api_node_matrix_values
    use :: engine_world, only: scene_entities, window_pixels
    use :: renderer, only: camera_view, scene_renderer, MAX_VIEWS, view_sets_made
    use :: engine_world, only: gpu_device, hud, LIMIT_BATCHES, LIMIT_INSTANCES, LIMIT_POSES, LIMIT_DECALS, LIMIT_SCATTER
    use :: engine_views, only: views_configure, views_release, views_set_visible, views_remember, view_camera_now, &
        view_request, visible_total, pose_used, scatter_shown, shortages, view_slots, views_swap, slot_exists, &
        slot_generation, slot_shown, slot_size
    use :: engine_views, only: stage_lighting, views_set_stage, view_lighting, slot_stage, member_count
    use :: api_capture, only: capture_request_view, capture_view_state
    implicit none
    private
    public :: api_view_create, api_remove_view, api_view_set_camera, api_view_set_camera_up, api_view_set_lens, &
        api_view_set_roll, api_view_set_size, api_view_set_visible, api_view_values, api_view_count, &
        api_box_set_view, api_box_set_viewport, api_views_clear, views_gpu_pending, views_sync_gpu, api_view_follow, &
        api_view_follow_step, views_follow, view_following, views_fit_boxes, view_place
    public :: api_view_set_stage, api_view_stage, api_view_set_light, api_view_save, api_view_save_state
    public :: api_view_set_samples, api_view_samples
    ! Größe einer Ansicht, deren Größe dem Kasten folgt, solange noch kein Kasten sie zeigt.
    integer, parameter :: FIT_START(2) = [320, 180]
    integer, parameter :: SIZE_LEAST = 16, SIZE_MOST = 2048
    ! Ob vor der nächsten Ausgabe GPU-Sätze freizugeben sind (je Platz in gpu_pending).
    logical, save :: views_gpu_pending = .false.
    logical, save :: gpu_pending(MAX_VIEWS) = .false.
    ! Ob irgendeine Ansicht einer Entity folgt (engine_frame fragt es je Schritt).
    logical, save :: view_following = .false.
    type :: follow_binding
        logical :: on = .false.
        integer(c_int) :: source = -1
        character(len=:), allocatable :: node
        real(c_float) :: shift(3) = 0.0_c_float, pitch = 0.0_c_float, yaw = 0.0_c_float
    end type follow_binding
    type(follow_binding), save :: follows(MAX_VIEWS)
    ! Ob die Kamera eines Platzes schon einmal gesetzt wurde (das erste Setzen springt ohne Zwischenlage).
    logical, save :: camera_set(MAX_VIEWS) = .false.
    ! Ob die Größe des Platzes dem ersten sichtbaren Kasten folgt, der ihn zeigt (view 0 0; Vorgabe im Skript).
    logical, save :: fit_box(MAX_VIEWS) = .false.
    logical, save :: headless_noted = .false., rejected_noted = .false., full_noted = .false.
    logical, save :: light_world_noted = .false., samples_world_noted = .false.
    real(c_float), parameter :: RADIANS = acos(-1.0_c_float) / 180.0_c_float
contains
    ! Platz der Ansicht mit der Kennung id, 0 ohne eine solche (auch nach Entfernen: die Generation stimmt nicht mehr).
    integer function view_place(id) result(place)
        integer(c_int), intent(in) :: id
        integer :: candidate, generation
        place = 0
        if (id <= 0) return
        candidate = mod(int(id) - 1, MAX_VIEWS) + 1
        generation = (int(id) - 1) / MAX_VIEWS + 1
        if (.not. slot_exists(candidate)) return
        if (slot_generation(candidate) /= generation) return
        place = candidate
    end function view_place

    ! Die Kamera des Platzes, wie das Skript sie zuletzt gesetzt hat.
    function camera_of(place) result(camera)
        integer, intent(in) :: place
        type(camera_view) :: camera
        if (place == 1) then
            camera = view_camera_now
        else
            camera = view_slots(place)%now
        end if
    end function camera_of

    function api_view_create(width, height) result(id)
        integer(c_int), intent(in) :: width, height
        integer(c_int) :: id
        type(camera_view) :: initial
        integer :: place, chosen, size(2)
        logical :: ok
        id = -1
        if (.not. c_associated(gpu_device)) then
            if (.not. headless_noted) print '(a)', 'Nebenansicht: ohne GPU wirkungslos'
            headless_noted = .true.
            return
        end if
        chosen = 0
        do place = 1, MAX_VIEWS
            if (slot_exists(place)) cycle
            if (slot_generation(place) > (huge(id) - MAX_VIEWS) / MAX_VIEWS) cycle
            chosen = place
            exit
        end do
        if (chosen == 0) then
            if (.not. full_noted) print '(a, i0, a)', 'Nebenansicht: schon ', MAX_VIEWS, &
                ' Ansichten (oder Kennungen erschöpft); eine entfernen'
            full_noted = .true.
            return
        end if
        ! 0 × 0: Die Größe folgt dem Kasten; bis einer sie zeigt, gilt FIT_START.
        size = [int(width), int(height)]
        if (width == 0 .and. height == 0) size = FIT_START
        call views_swap(chosen)
        ok = views_configure(initial, size(1), size(2))
        call views_swap(chosen)
        if (.not. ok) then
            call rejected()
            return
        end if
        camera_set(chosen) = .false.
        fit_box(chosen) = width == 0 .and. height == 0
        follows(chosen)%on = .false.
        id = int((slot_generation(chosen) - 1) * MAX_VIEWS + chosen, c_int)
    end function api_view_create

    subroutine rejected()
        if (.not. rejected_noted) print '(a)', 'Nebenansicht: ungültige Kamera, Linse oder Größe; alter Stand bleibt'
        rejected_noted = .true.
    end subroutine rejected

    ! Prüft den gesamten Kandidaten atomar für den Platz place. Keine Teiländerung, auch nicht bei NaN/Unendlich.
    logical function configure(place, candidate, width, height) result(ok)
        integer, intent(in) :: place
        type(camera_view), intent(in) :: candidate
        integer, intent(in) :: width, height
        call views_swap(place)
        ok = views_configure(candidate, width, height)
        call views_swap(place)
        if (.not. ok) call rejected()
    end function configure

    ! Wie configure mit der jetzigen Größe des Platzes.
    logical function reconfigure(place, candidate) result(ok)
        integer, intent(in) :: place
        type(camera_view), intent(in) :: candidate
        integer :: size(2)
        size = slot_size(place)
        ok = configure(place, candidate, size(1), size(2))
    end function reconfigure

    ! Das erste Setzen der Kamera springt: Der Stand vor dem Schritt wird der neue.
    subroutine remember_first(place)
        integer, intent(in) :: place
        if (camera_set(place)) return
        if (place == 1) then
            call views_remember()
        else
            view_slots(place)%before = view_slots(place)%now
        end if
        camera_set(place) = .true.
    end subroutine remember_first

    subroutine api_view_set_camera(id, ex, ey, ez, tx, ty, tz)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: ex, ey, ez, tx, ty, tz
        type(camera_view) :: candidate
        integer :: place
        place = view_place(id)
        if (place == 0) return
        candidate = camera_of(place)
        candidate%eye = [ex, ey, ez]
        candidate%target = [tx, ty, tz]
        if (reconfigure(place, candidate)) call remember_first(place)
    end subroutine api_view_set_camera

    ! Oben-Vektor der Ansicht; lauter Nullen nimmt ihn zurück. Erst mit ihm nimmt die Ansicht auch einen Blick auf
    ! der Weltsenkrechten an.
    subroutine api_view_set_camera_up(id, up_x, up_y, up_z)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: up_x, up_y, up_z
        type(camera_view) :: candidate
        integer :: place
        logical :: ok
        place = view_place(id)
        if (place == 0) return
        if (.not. all(ieee_is_finite([up_x, up_y, up_z]))) then
            call rejected()
            return
        end if
        candidate = camera_of(place)
        candidate%up = [up_x, up_y, up_z]
        ok = reconfigure(place, candidate)
    end subroutine api_view_set_camera_up

    subroutine api_view_set_lens(id, degrees, near, far)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: degrees, near, far
        type(camera_view) :: candidate
        integer :: place
        logical :: ok
        place = view_place(id)
        if (place == 0) return
        candidate = camera_of(place)
        candidate%fov_y = degrees * RADIANS
        candidate%near = near
        candidate%far = far
        ok = reconfigure(place, candidate)
    end subroutine api_view_set_lens

    subroutine api_view_set_roll(id, angle)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: angle
        type(camera_view) :: candidate
        integer :: place
        logical :: ok
        place = view_place(id)
        if (place == 0) return
        if (.not. ieee_is_finite(angle)) then
            call rejected()
            return
        end if
        candidate = camera_of(place)
        candidate%roll = angle
        if (abs(angle) > acos(-1.0_c_float)) &
            candidate%roll = modulo(angle + acos(-1.0_c_float), 2.0_c_float * acos(-1.0_c_float)) - acos(-1.0_c_float)
        ok = reconfigure(place, candidate)
    end subroutine api_view_set_roll

    ! Feste Größe 16..2048 je Seite; 0 × 0 lässt die Größe wieder dem Kasten folgen (ab dem nächsten Bild).
    subroutine api_view_set_size(id, width, height)
        integer(c_int), intent(in) :: id, width, height
        integer :: place
        place = view_place(id)
        if (place == 0) return
        if (width == 0 .and. height == 0) then
            fit_box(place) = .true.
            return
        end if
        if (resize(place, int(width), int(height))) fit_box(place) = .false.
    end subroutine api_view_set_size

    ! Neue Größe des Platzes; das alte Bild verlässt die Kästen sofort, der GPU-Satz geht vor der nächsten Ausgabe.
    logical function resize(place, width, height) result(ok)
        integer, intent(in) :: place, width, height
        integer :: size(2)
        size = slot_size(place)
        ok = configure(place, camera_of(place), width, height)
        if (ok .and. (width /= size(1) .or. height /= size(2))) then
            call hud%set_view_image(place, c_null_ptr)
            gpu_pending(place) = .true.
            views_gpu_pending = .true.
        end if
    end function resize

    ! Vor dem Sammeln eines Bildes: Jede Ansicht, deren Größe dem Kasten folgt, bekommt die Größe des ersten
    ! sichtbaren Kastens, der sie zeigt, in Bildpunkten des Fensters (aus dem letzten Bild: ein Bild Verzug beim Ziehen).
    ! Ohne solchen Kasten bleibt die Größe; außerhalb 16..2048 wird sie begrenzt.
    subroutine views_fit_boxes()
        integer :: place, pixels(2), size(2)
        logical :: ok
        do place = 1, MAX_VIEWS
            if (.not. fit_box(place)) cycle
            if (.not. slot_exists(place)) cycle
            pixels = hud%view_box_pixels(place, nint(window_pixels))
            if (any(pixels <= 0)) cycle
            pixels = min(max(pixels, SIZE_LEAST), SIZE_MOST)
            size = slot_size(place)
            if (all(pixels == size)) cycle
            ok = resize(place, pixels(1), pixels(2))
        end do
    end subroutine views_fit_boxes

    subroutine api_view_set_visible(id, on)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: on
        integer :: place
        place = view_place(id)
        if (place == 0) return
        call views_swap(place)
        call views_set_visible(logical(on))
        call views_swap(place)
        if (.not. on) call hud%set_view_image(place, c_null_ptr)
    end subroutine api_view_set_visible

    ! ui2a: Ein Kasten zeigt die Ansicht id statt seines Bilds (ui :view); -1 löst die Bindung und stellt Bild und
    ! Filter wieder her. Der Kasten trägt danach die Textur dieser Ansicht, die der Renderer je Bild setzt.
    subroutine api_box_set_view(box, id)
        integer(c_int), intent(in) :: box, id

        integer :: slot, place

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        if (id < 0) then
            call hud%boxes%set_box_view(slot, 0)
            return
        end if
        place = view_place(id)
        if (place > 0) call hud%boxes%set_box_view(slot, place)
    end subroutine api_box_set_view

    ! Ein Kasten zeigt das fertige Bild eines 3D-Rechtecks (Platz 1 bis 4); -1 löst die Bindung und stellt
    ! Bild und Filter wieder her. Der Renderer kopiert das Bild dann nicht ins Ziel, sondern der Kasten zeichnet es an
    ! seiner Stelle in der Reihenfolge der Oberfläche (gelöstes Szenenfenster des Editors).
    subroutine api_box_set_viewport(box, place)
        integer(c_int), intent(in) :: box, place

        integer :: slot

        slot = hud%boxes%box_slot(int(box))
        if (slot == 0) return
        call hud%boxes%set_box_viewport(slot, max(int(place), 0))
    end subroutine api_box_set_viewport

    subroutine api_remove_view(id)
        integer(c_int), intent(in) :: id
        integer :: place
        place = view_place(id)
        if (place > 0) call release_place(place)
    end subroutine api_remove_view

    ! Entfernt die Ansicht des Platzes samt Bindungen; die Generation des Platzes rückt weiter.
    subroutine release_place(place)
        integer, intent(in) :: place
        follows(place)%on = .false.
        follows(place)%source = -1
        if (allocated(follows(place)%node)) deallocate(follows(place)%node)
        view_following = any(follows%on)
        call hud%clear_views(place)
        call hud%set_view_premultiplied(place, .false.)
        call views_swap(place)
        call views_release()
        call views_swap(place)
        fit_box(place) = .false.
        camera_set(place) = .false.
        gpu_pending(place) = .true.
        views_gpu_pending = .true.
        rejected_noted = .false.
        full_noted = .false.
    end subroutine release_place

    ! Weltleeren: alle Ansichten.
    subroutine api_views_clear()
        integer :: place
        do place = 1, MAX_VIEWS
            if (slot_exists(place)) call release_place(place)
        end do
    end subroutine api_views_clear

    subroutine views_sync_gpu(renderer)
        type(scene_renderer), intent(inout) :: renderer
        integer :: place
        do place = 1, MAX_VIEWS
            if (.not. gpu_pending(place)) cycle
            call hud%set_view_image(place, c_null_ptr)
            call renderer%release_secondary(place)
            gpu_pending(place) = .false.
        end do
        views_gpu_pending = .false.
    end subroutine views_sync_gpu

    ! Bindung einmal anlegen; die Kamera folgt nach dem Nachführen angehängter Entities am Schrittende.
    subroutine api_view_follow(entity, id, node, right, up, ahead, pitch, yaw)
        integer(c_int), intent(in) :: entity, id
        character(len=*), intent(in) :: node
        real(c_float), intent(in) :: right, up, ahead, pitch, yaw
        integer :: place
        place = view_place(id)
        if (place == 0) return
        if (entity < 0) then
            follows(place)%on = .false.
            follows(place)%source = -1
            view_following = any(follows%on)
            return
        end if
        if (.not. all(ieee_is_finite([right, up, ahead, pitch, yaw]))) then
            call rejected()
            return
        end if
        follows(place)%source = entity
        follows(place)%node = node
        follows(place)%shift = [right, up, ahead]
        follows(place)%pitch = pitch
        follows(place)%yaw = yaw
        follows(place)%on = .true.
        view_following = .true.
        call follow_place(place)
    end subroutine api_view_follow

    subroutine api_view_follow_step(id)
        integer(c_int), intent(in) :: id
        integer :: place
        place = view_place(id)
        if (place == 0) return
        if (follows(place)%on) call follow_place(place)
    end subroutine api_view_follow_step

    ! Am Schrittende: jede gebundene Kamera in Folge der Plätze.
    subroutine views_follow()
        integer :: place
        do place = 1, MAX_VIEWS
            if (follows(place)%on) call follow_place(place)
        end do
        view_following = any(follows%on)
    end subroutine views_follow

    subroutine follow_place(place)
        integer, intent(in) :: place
        type(camera_view) :: candidate
        real(c_float) :: matrix(4, 4), origin(3), right(3), above(3), ahead(3), direction(3), horizontal(3)
        real(c_float), pointer :: node_values(:)
        integer :: entity
        if (.not. follows(place)%on .or. .not. slot_exists(place)) return
        associate (bound => follows(place))
            entity = scene_entities%resolve(int(bound%source))
            if (entity < 0) then
                call hide(place)
                bound%on = .false.
                return
            end if
            matrix = scene_entities%matrix_of(entity)
            origin = matrix(1:3, 4)
            if (len(bound%node) > 0) then
                if (.not. api_node_matrix(bound%source, bound%node)) then
                    call hide(place)
                    return
                end if
                call c_f_pointer(api_node_matrix_values(), node_values, [16])
                origin = node_values(13:15)
            end if
            if (any([norm2(matrix(1:3, 1)), norm2(matrix(1:3, 2)), norm2(matrix(1:3, 3))] < 1.0e-6_c_float)) return
            right = matrix(1:3, 1) / norm2(matrix(1:3, 1))
            above = matrix(1:3, 2) / norm2(matrix(1:3, 2))
            ahead = matrix(1:3, 3) / norm2(matrix(1:3, 3))
            horizontal = right * sin(bound%yaw) + ahead * cos(bound%yaw)
            direction = horizontal * cos(bound%pitch) + above * sin(bound%pitch)
            candidate = camera_of(place)
            candidate%eye = origin + right * bound%shift(1) + above * bound%shift(2) + direction * bound%shift(3)
            candidate%target = candidate%eye + direction
        end associate
        if (reconfigure(place, candidate)) call remember_first(place)
    end subroutine follow_place

    subroutine hide(place)
        integer, intent(in) :: place
        call views_swap(place)
        call views_set_visible(.false.)
        call views_swap(place)
        call hud%set_view_image(place, c_null_ptr)
    end subroutine hide

    ! Stellt die Ansicht auf die Bühne stage (1..15; 0 zeigt wieder die Welt). Ein Wechsel löst das alte Bild aus den
    ! Kästen; der Renderer legt den Satz der anderen Art vor der nächsten Ausgabe neu an.
    function api_view_set_stage(id, stage) result(ok)
        integer(c_int), intent(in) :: id, stage
        logical(c_bool) :: ok
        integer :: place, before
        ok = .false.
        place = view_place(id)
        if (place == 0) return
        before = slot_stage(place)
        call views_swap(place)
        ok = logical(views_set_stage(int(stage)), c_bool)
        call views_swap(place)
        ! Der Kasten mischt das Bild einer Bühne vormultipliziert und zeigt ohne Bild nichts (statt Schwarz), auch
        ! solange die Ansicht ausgeschaltet ist.
        if (ok) call hud%set_view_premultiplied(place, stage > 0)
        if (ok .and. before /= stage) then
            call hud%set_view_image(place, c_null_ptr)
            gpu_pending(place) = .true.
            views_gpu_pending = .true.
        end if
    end function api_view_set_stage

    ! Abtastungen einer Bühnenansicht, 1 oder 4 (Kantenglättung des durchsichtigen Rands). An einer Weltansicht
    ! meldet es einmal und wirkt nicht (Weltansichten zeichnen mit einer). Ein Wechsel löst das alte Bild aus den Kästen;
    ! der Renderer legt den Satz vor der nächsten Ausgabe neu an.
    function api_view_set_samples(id, samples) result(ok)
        integer(c_int), intent(in) :: id, samples
        logical(c_bool) :: ok
        integer :: place, before
        ok = .false.
        place = view_place(id)
        if (place == 0) return
        if (samples /= 1 .and. samples /= 4) return
        if (slot_stage(place) == 0) then
            if (.not. samples_world_noted) print '(a)', 'set-view-samples: wirkt nur an einer Ansicht mit Bühne (:stage)'
            samples_world_noted = .true.
            return
        end if
        call views_swap(place)
        before = view_request%samples
        view_request%samples = int(samples)
        call views_swap(place)
        if (before /= samples) then
            call hud%set_view_image(place, c_null_ptr)
            gpu_pending(place) = .true.
            views_gpu_pending = .true.
        end if
        ok = .true.
    end function api_view_set_samples

    ! Gewünschte Abtastungen der Ansicht (1 oder 4); -1 ohne Ansicht.
    function api_view_samples(id) result(samples)
        integer(c_int), intent(in) :: id
        integer(c_int) :: samples
        integer :: place
        samples = -1
        place = view_place(id)
        if (place == 0) return
        call views_swap(place)
        samples = int(view_request%samples, c_int)
        call views_swap(place)
    end function api_view_samples

    ! Bühne der Ansicht (0 die Welt); -1 ohne Ansicht.
    function api_view_stage(id) result(stage)
        integer(c_int), intent(in) :: id
        integer(c_int) :: stage
        integer :: place
        stage = -1
        place = view_place(id)
        if (place == 0) return
        stage = int(slot_stage(place), c_int)
    end function api_view_stage

    ! Ein Teil des Lichts einer Bühnenansicht: 1 Richtung zum Sonnenlicht, 2 dessen Farbe, 3 Umgebungslicht,
    ! 4/5/6 Himmelsfarben Zenit/Horizont/Boden (schalten sie ein: Umgebungslicht und Glanz aus ihnen, gezeichnet wird
    ! kein Himmel), 7 Belichtung (x), 8 Himmelsfarben aus. Andere Teile bleiben. An einer Weltansicht meldet es einmal
    ! und wirkt nicht (deren Licht ist das der Welt).
    function api_view_set_light(id, part, x, y, z) result(ok)
        integer(c_int), intent(in) :: id, part
        real(c_float), intent(in) :: x, y, z
        logical(c_bool) :: ok
        type(stage_lighting) :: lighting
        integer :: place
        ok = .false.
        place = view_place(id)
        if (place == 0) return
        if (slot_stage(place) == 0) then
            if (.not. light_world_noted) print '(a)', 'set-view-light: wirkt nur an einer Ansicht mit Bühne (:stage)'
            light_world_noted = .true.
            return
        end if
        if (.not. all(ieee_is_finite([x, y, z]))) return
        if (place == 1) then
            lighting = view_lighting
        else
            lighting = view_slots(place)%lighting
        end if
        select case (part)
        case (1)
            if (norm2([x, y, z]) < 1.0e-6_c_float) return
            lighting%sun_direction = [x, y, z]
        case (2)
            lighting%sun_color = max([x, y, z], 0.0_c_float)
        case (3)
            lighting%ambient = max([x, y, z], 0.0_c_float)
        case (4)
            lighting%sky_zenith = max([x, y, z], 0.0_c_float)
            lighting%sky = .true.
        case (5)
            lighting%sky_horizon = max([x, y, z], 0.0_c_float)
            lighting%sky = .true.
        case (6)
            lighting%sky_ground = max([x, y, z], 0.0_c_float)
            lighting%sky = .true.
        case (7)
            if (x <= 0.0_c_float) return
            lighting%exposure = x
        case (8)
            lighting%sky = .false.
        case default
            return
        end select
        if (place == 1) then
            view_lighting = lighting
        else
            view_slots(place)%lighting = lighting
        end if
        ok = .true.
    end function api_view_set_light

    ! Speichert das fertige Bild der Ansicht nach dem Bild des Schritts als PNG unter dem Verzeichnis der
    ! Bildschirmfotos (Name wie bei screenshot); eine Bühne mit ihrer Deckung im Alpha (gerade Farben). Ohne Warten
    ! auf die Karte; liefert die Nummer für api_view_save_state oder 0.
    function api_view_save(id, name) result(ticket)
        integer(c_int), intent(in) :: id
        character(len=*), intent(in) :: name
        integer(c_int) :: ticket
        integer :: place
        ticket = 0
        place = view_place(id)
        if (place == 0) return
        ticket = int(capture_request_view(name, place, int(id), 'view-save'), c_int)
    end function api_view_save

    ! Stand eines Bilds aus api_view_save (1 vorgemerkt, 2 unterwegs, 3 geschrieben, 4 gescheitert, 0 unbekannt).
    function api_view_save_state(ticket) result(state)
        integer(c_int), intent(in) :: ticket
        integer(c_int) :: state
        state = int(capture_view_state(int(ticket)), c_int)
    end function api_view_save_state

    ! Mehrfachwerte ohne Tabelle: Ort, Ziel, Linse (Grad/nah/fern), Roll, Größe, Sichtbarkeit, Existenz.
    function api_view_values(id) result(address)
        integer(c_int), intent(in) :: id
        type(c_ptr) :: address
        real(c_float), target, save :: report(14)
        type(camera_view) :: camera
        integer :: place, size(2)
        report = 0.0_c_float
        place = view_place(id)
        if (place > 0) then
            camera = camera_of(place)
            size = slot_size(place)
            report = [camera%eye, camera%target, camera%fov_y / RADIANS, camera%near, camera%far, camera%roll, &
                real(size(1), c_float), real(size(2), c_float), merge(1.0_c_float, 0.0_c_float, slot_shown(place)), &
                1.0_c_float]
        end if
        address = c_loc(report)
    end function api_view_values

    function api_view_count(id, kind) result(count)
        integer(c_int), intent(in) :: id, kind
        integer(c_int) :: count
        integer :: i, place
        count = 0
        place = view_place(id)
        if (place == 0) return
        call views_swap(place)
        select case (kind)
        case (0)
            count = int(visible_total, c_int)
        case (1)
            if (associated(view_request%scene%batches)) count = int(size(view_request%scene%batches), c_int)
        case (2)
            if (associated(view_request%scene%batches)) then
                do i = 1, size(view_request%scene%batches)
                    count = count + int(view_request%scene%batches(i)%index_count / 3 * &
                        view_request%scene%batches(i)%instance_count, c_int)
                end do
            end if
        case (3)
            count = int(pose_used, c_int)
        case (4)
            count = int(scatter_shown, c_int)
        case (5)
            count = int(shortages%missed(LIMIT_BATCHES), c_int)
        case (6)
            count = int(shortages%missed(LIMIT_INSTANCES), c_int)
        case (7)
            count = int(shortages%missed(LIMIT_POSES), c_int)
        case (8)
            count = int(shortages%missed(LIMIT_DECALS), c_int)
        case (9)
            count = int(shortages%missed(LIMIT_SCATTER), c_int)
        case (10)
            count = int(shortages%cut, c_int)
        case (11)
            ! Mitglieder der Bühne im letzten Bild (0 an einer Weltansicht).
            count = int(member_count, c_int)
        case (12)
            ! Matrizen, die das letzte Bild hochlud (bei einer Bühne die dichte Reihe).
            if (associated(view_request%scene%transforms)) count = int(size(view_request%scene%transforms, 3), c_int)
        case (13)
            ! Wie oft der Renderer den GPU-Satz dieses Platzes angelegt hat (seit dem Start, über Entfernen).
            count = int(view_sets_made(place), c_int)
        end select
        call views_swap(place)
    end function api_view_count
end module api_views
