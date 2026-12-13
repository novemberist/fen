! Skript-API: Zustand der Engine als Text, für den Abzug (scripts/reports.fnl).
! Was die Engine über eine Entity, ein Gelenk, ein Licht, eine Zone, ein Fahrzeug und die Welt als Ganzes weiß,
! kommt hier als Zeilen der Form „schlüssel wert …“ heraus; die Skriptschicht setzt Kopfzeilen und Einrückung
! dazu und ergänzt, was nur sie weiß (Typ, Zustand einer Wache, Weg eines NPC).
! Regeln für den Text: Zahlen mit drei Stellen hinter dem Punkt, „-0.000“ gibt es nicht, Zeilen sind durch
! Zeilenumbrüche getrennt, am Ende steht keiner. Derselbe Zustand ergibt Byte für Byte denselben Text: Es steht
! nichts darin, was von Lauf zu Lauf schwankt (Zeiten, Speicher, Adressen).
! Die Funktionen lesen nur und kosten nichts, solange niemand sie ruft; einzig note_step zählt je Schritt der
! Spiellogik eine Zahl hoch, damit ein Abzug den Schritt nennen kann, in dem er entstand.
! Die Prozeduren api_<name> setzen api/script_api.txt um; sie dürfen keine Lua-Fehler auslösen.
module api_report
    use, intrinsic :: iso_c_binding, only: c_bool, c_f_pointer, c_float, c_int, c_ptr
    use :: audio_mixer, only: MAX_VOICES, MAX_HEARD, FALLOFF_LINEAR
    use :: audio_output, only: voices, sounds, output_stage, audio_voice_level
    use :: effects, only: MAX_EMITTERS, MAX_PARTICLES
    use :: scatter, only: MAX_LAYERS
    use :: project, only: asset_path
    use :: engine_world, only: greenery, scatter_shown, SCATTER_VISIBLE, model_first, model_instances, matrices, order
    use :: animation, only: quaternion_matrix, rig
    use :: engine_poses, only: reach_gap, REACH_CIRCLE, REACH_HELD, REACH_LEADS
    use :: engine_world, only: reach_count, reach_facing, reach_head, reach_middle, reach_next, reach_offset, reach_pole, &
        reach_root, reach_target, reach_target_node, reach_tip, reach_weight
    use :: bodies, only: BODY_DYNAMIC, BODY_NONE, BODY_STATIC, JOINT_BALL, JOINT_CONE, JOINT_HINGE, JOINT_NONE, &
        SHAPE_BOX, SHAPE_CAPSULE, SHAPE_MESH, SHAPE_SPHERE
    use :: engine_world, only: animation_clip, animation_duration, animation_fade, animation_fade_length, animation_from, &
        animation_loop, animation_speed, animation_time, animations_used, billboard_mode, contacts, drive_count, &
        drive_owner, held_index, light_color, light_cone, light_count, light_direction, light_on, light_position, &
        light_range, light_shadow, light_used, model_draw_distance, model_far, model_far_distance, model_files, &
        MAX_MODELS, navigation, particles, paused, physics, scene_entities, shared_text, view_camera, zone_world
    use :: entity_lights, only: entity_light_owners
    use :: light_cells, only: MAX_LIGHTS, light_tube_on, light_tube_ends, light_wave_on, light_wave_values, light_baked_on
    use :: prefetch, only: prefetch_cancelled
    use :: renderer, only: camera_draw_counts, camera_counts_known
    use :: zones, only: ZONE_BOX, ZONE_MESH, ZONE_SPHERE
    use :: runtime_limits, only: runtime_limits_text
    use :: api_decals, only: unheld_decal_maps
    implicit none
    private

    public :: api_step_number, api_entity_report, api_entity_model, api_joint_report, api_light_report, api_zone_report, &
        api_vehicle_report, api_world_report, api_attached_pairs, api_entity_revision, api_light_owners
    public :: api_particles_report, api_sound_report, api_greenery_report, api_report_model_loaded
    public :: note_step

    ! Schritte der Spiellogik seit dem Start; dieselbe Zählung wie in Fehlermeldungen („Schritt n“), bei
    ! --screenshot-at und in Drehbüchern (tick). Das Leeren der Welt setzt sie nicht zurück.
    integer :: logic_steps = 0
    ! So viele Gelenke nennt der Abzug einer Entity einzeln.
    integer, parameter :: JOINT_LINES = 16
    character(len=1), parameter :: NEWLINE = new_line("a")

contains

    ! Einmal je Schritt der Spiellogik (engine_begin_frame).
    subroutine note_step()
        logic_steps = logic_steps + 1
    end subroutine note_step

    function api_step_number() result(step)
        integer(c_int) :: step

        step = int(logic_steps, c_int)
    end function api_step_number

    ! Zähler der Änderungen am Bestand der Entities (Anlegen, Entfernen, Anhängen, Lösen,
    ! Modellwechsel); wächst nur.
    function api_entity_revision() result(count)
        integer(c_int) :: count

        count = int(scene_entities%revision_count(), c_int)
    end function api_entity_revision

    ! Je angehängter Entity eine Zeile „Kind Eltern“ (Kennungen), Eltern vor ihren Kindern; leer
    ! ohne Anhängen. Ein Durchgang über die Liste der Anhängungen (facts_of je Entity wäre bei vielen quadratisch).
    function api_attached_pairs() result(address)
        type(c_ptr) :: address

        character(len=:), allocatable :: text
        character(len=48) :: line
        integer :: i, at, length, count, child, parent

        count = scene_entities%attachment_count()
        allocate (character(len=48 * max(1, count)) :: text)
        at = 0
        do i = 1, count
            call scene_entities%attachment_handles(i, child, parent)
            write (line, '(i0, a, i0)') child, " ", parent
            length = len_trim(line)
            text(at + 1:at + length + 1) = line(:length) // NEWLINE
            at = at + length + 1
        end do
        address = shared_text(text(:at))
    end function api_attached_pairs

    ! Die Kennungen der lebenden Entities, denen ein Licht gehört (Szene oder set_entity_light), mit
    ! Leerzeichen getrennt; leer ohne. Ein Durchgang über die Lichtplätze (light_of je Entity sucht jedes Mal alle ab).
    function api_light_owners() result(address)
        type(c_ptr) :: address

        integer :: owners(MAX_LIGHTS)
        character(len=:), allocatable :: text
        character(len=16) :: word
        integer :: i, at, length, count

        call entity_light_owners(owners, count)
        allocate (character(len=16 * max(1, count)) :: text)
        at = 0
        do i = 1, count
            write (word, '(i0)') owners(i)
            length = len_trim(word)
            text(at + 1:at + length + 1) = word(:length) // " "
            at = at + length + 1
        end do
        address = shared_text(text(:at))
    end function api_light_owners

    ! Pfad des Modells der Entity; leer, wenn es sie nicht gibt.
    function api_entity_model(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) then
            address = shared_text("")
        else
            address = shared_text(model_path(scene_entities%model_of(entity + 1)))
        end if
    end function api_entity_model

    ! Alles, was die Engine zu einer Entity weiß, als Zeilen; leer, wenn es sie nicht gibt.
    function api_entity_report(entity_handle) result(address)
        integer(c_int), intent(in) :: entity_handle
        type(c_ptr) :: address

        character(len=:), allocatable :: text
        integer :: entity, slot, model, levels, far, parent, children, drives, i, joint, shown, more
        real(c_float) :: place(3), turn(3), stretch(3), scale, radius
        logical :: visible, casts, receives

        text = ""
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) then
            address = shared_text(text)
            return
        end if
        slot = entity + 1
        ! Die Arrays der Entities (Nummern wie in entity_array).
        place = [value_of(0, slot), value_of(1, slot), value_of(2, slot)]
        turn = [value_of(3, slot), value_of(4, slot), value_of(5, slot)]
        scale = value_of(6, slot)
        radius = value_of(7, slot)
        stretch = [value_of(8, slot), value_of(9, slot), value_of(10, slot)]
        call scene_entities%facts_of(slot, visible, casts, receives, parent, children)

        ! Modell, Detailstufen von Hand oder automatisch (die Kette der Fernfassungen), Sichtbarkeit, Schatten.
        model = scene_entities%model_of(slot)
        levels = 0
        far = model
        do while (far >= 1 .and. far <= MAX_MODELS .and. levels < 8)
            if (model_far(far) < 1) exit
            far = model_far(far)
            levels = levels + 1
        end do
        call add(text, "model " // model_path(model) // "  Stufen " // whole(levels))
        if (model >= 1 .and. model <= MAX_MODELS) then
            if (levels > 0) text = text // " ab " // num(model_far_distance(model))
            if (model_draw_distance(model) > 0.0_c_float) text = text // "  Sichtweite " // num(model_draw_distance(model))
        end if
        text = text // "  sichtbar " // yes(visible) // "  Schatten wirft " // yes(casts) // " empfängt " // yes(receives)
        if (allocated(billboard_mode)) then
            ! billboard_mode zählt ab 0 wie die Entity-Nummer.
            if (billboard_mode(entity) /= 0) text = text // "  billboard " // whole(int(billboard_mode(entity)))
        end if

        text = text // drawn_detail(entity, model)

        call add(text, "position " // triple(place) // "  yaw " // num(turn(2)) // "  scale " // num(scale))
        if (turn(1) /= 0.0_c_float .or. turn(3) /= 0.0_c_float) text = text // "  rotation " // triple(turn)
        if (any(stretch /= 1.0_c_float)) text = text // "  stretch " // triple(stretch)
        if (radius > 0.0_c_float) text = text // "  radius " // num(radius)
        text = text // "  Kamera " // num(norm2(place - view_camera%eye))

        call add(text, body_line(slot))
        if (allocated(physics%kind)) then
            if (physics%kind(slot) == BODY_DYNAMIC) then
                call add(text, "velocity " // triple([physics%velocity_x(slot), physics%velocity_y(slot), physics%velocity_z(slot)]) &
                         // "  Tempo " // num(norm2([physics%velocity_x(slot), physics%velocity_y(slot), physics%velocity_z(slot)])))
                if (physics%turns(slot) .or. physics%rolls(slot)) text = text // "  angular " // triple(physics%angular(:, slot))
            end if
        end if

        if (animations_used) call add_animation(text, entity, model)

        ! Anhängen: woran sie hängt und wie viele an ihr hängen.
        if (parent > 0) then
            call add(text, "attached an entity " // whole(scene_entities%handle_of(parent - 1)) // "  Kinder " // whole(children))
        else if (children > 0) then
            call add(text, "attached nein  Kinder " // whole(children))
        end if

        ! Gehaltene Pose (eine liegende Gliederpuppe) und Knoten, die Gliedern folgen.
        drives = count(drive_owner(:drive_count) == int(entity_handle))
        if (allocated(held_index)) then
            if (held_index(entity) > 0 .or. drives > 0) then
                call add(text, "pose gehalten " // yes(held_index(entity) > 0) // "  Knoten geführt " // whole(drives))
            end if
        end if

        ! Geführte Ketten (reach): die Hand an einem Punkt.
        call add_reaches(text, entity, model)

        ! Gelenke, an denen ihr Körper hängt, und ein Fahrzeug, dessen Aufbau sie ist.
        if (allocated(physics%kind)) then
            shown = 0
            more = 0
            do joint = 1, physics%joint_count
                if (physics%joint_kind(joint) == JOINT_NONE) cycle
                if (physics%joint_a(joint) /= slot .and. physics%joint_b(joint) /= slot) cycle
                if (shown < JOINT_LINES) then
                    shown = shown + 1
                    call add(text, joint_line(joint))
                else
                    more = more + 1
                end if
            end do
            if (more > 0) call add(text, "joint und " // whole(more) // " weitere")
            do i = 1, physics%vehicle_count
                if (.not. physics%vehicles(i)%used) cycle
                if (physics%vehicles(i)%body == slot) call add(text, vehicle_line(i))
            end do
        end if
        address = shared_text(text)
    end function api_entity_report

    function api_joint_report(joint) result(address)
        integer(c_int), intent(in) :: joint
        type(c_ptr) :: address

        address = shared_text("")
        if (joint < 0 .or. joint >= huge(joint)) return
        address = shared_text(joint_line(int(joint) + 1))
    end function api_joint_report

    ! Eine Zeile zum Licht mit dieser Nummer (ab 0); leer, wenn es das nicht gibt.
    function api_light_report(light) result(address)
        integer(c_int), intent(in) :: light
        type(c_ptr) :: address

        character(len=:), allocatable :: text
        integer :: id
        real(c_float) :: start(3), finish(3), values(6)
        logical :: tube

        text = ""
        if (light < 0 .or. light >= huge(light)) then
            address = shared_text(text)
            return
        end if
        id = int(light) + 1
        if (id >= 1 .and. id <= light_count) then
            if (light_used(id)) then
                text = "light " // whole(id - 1) // "  an " // yes(light_on(id)) // "  position " // triple(light_position(:, id)) &
                       // "  range " // num(light_range(id)) // "  color " // triple(light_color(:, id))
                ! Ein Strahler: Kosinus des inneren und des äußeren Kegelwinkels (äußerer 0: Punktlicht).
                if (light_cone(2, id) /= 0.0_c_float) &
                    text = text // "  Kegel " // num(light_cone(1, id)) // " " // num(light_cone(2, id)) // "  Richtung " &
                           // triple(light_direction(:, id))
                ! Eine Röhre nennt ihre Strecke statt des Orts.
                if (light_tube_on(id)) then
                    call light_tube_ends(id, start, finish, tube)
                    text = text // "  Röhre " // triple(start) // " " // triple(finish)
                end if
                ! Die Lichtwelle, wenn eine eingestellt ist.
                if (light_wave_on(id)) then
                    call light_wave_values(id, values)
                    text = text // "  Welle " // num(values(1)) // " " // num(values(2)) // " " // num(values(3)) // " " &
                           // num(values(4)) // " " // num(values(5)) // " " // num(values(6))
                end if
                ! Nur wenn das Licht als gebacken gekennzeichnet ist (sonst bleibt die Zeile ohne Zusatz).
                if (light_baked_on(id)) text = text // "  gebacken true"
                text = text // "  Schatten " // yes(light_shadow(id))
            end if
        end if
        address = shared_text(text)
    end function api_light_report

    ! Eine Zeile zur Zone mit dieser Nummer (ab 0); leer, wenn es sie nicht gibt.
    function api_zone_report(zone) result(address)
        integer(c_int), intent(in) :: zone
        type(c_ptr) :: address

        character(len=:), allocatable :: text
        integer :: id, i, inside

        text = ""
        id = int(zone)
        if (id >= 0 .and. id <= zone_world%highest) then
            if (zone_world%shape(id) /= 0) then
                inside = 0
                do i = 1, zone_world%watched_count
                    inside = inside + count(zone_world%inside(:zone_world%inside_count(i), i) == id)
                end do
                if (zone_world%shape(id) == ZONE_SPHERE) then
                    text = "zone " // whole(id) // "  sphere r " // num(zone_world%half(1, id))
                else if (zone_world%shape(id) == ZONE_BOX) then
                    text = "zone " // whole(id) // "  box half " // triple(zone_world%half(:, id)) // "  yaw " &
                           // num(atan2(zone_world%sine(id), zone_world%cosine(id)))
                else if (zone_world%shape(id) == ZONE_MESH) then
                    text = "zone " // whole(id) // "  mesh parts " // whole(size(zone_world%meshes(id)%part_last)) &
                           // " planes " // whole(size(zone_world%meshes(id)%planes, 2))
                else
                    text = "zone " // whole(id) // "  Form " // whole(zone_world%shape(id))
                end if
                text = text // "  center " // triple(zone_world%center(:, id)) // "  darin " // whole(inside) // " von " &
                       // whole(zone_world%watched_count) // " Beobachteten"
            end if
        end if
        address = shared_text(text)
    end function api_zone_report

    function api_vehicle_report(vehicle) result(address)
        integer(c_int), intent(in) :: vehicle
        type(c_ptr) :: address

        address = shared_text("")
        if (vehicle < 0 .or. vehicle >= huge(vehicle)) return
        address = shared_text(vehicle_line(int(vehicle) + 1))
    end function api_vehicle_report

    ! Die Welt in Zahlen: je Art eine Zeile, keine Liste.
    function api_world_report() result(address)
        type(c_ptr) :: address

        character(len=:), allocatable :: text
        integer :: slots, slot, fixed, moving, guided, figures, asleep, held, turning, joints, cars, groups, zone_count, i, &
                   walkable, lights_lit, lights_shading, hidden, attached, unheld

        slots = scene_entities%slot_count()
        call scene_entities%tally(hidden, attached)
        text = "entities " // whole(scene_entities%count()) // "  Plätze " // whole(slots) // " von " &
               // whole(scene_entities%capacity()) // "  ausgeblendet " // whole(hidden) // "  angehängt " // whole(attached)
        ! Nur wenn es welche gibt: Abzüge ohne Generationsüberlauf bleiben Byte für Byte, wie sie waren.
        if (scene_entities%retired_count() > 0) text = text // "  ausgemustert " // whole(scene_entities%retired_count())

        fixed = 0
        moving = 0
        guided = 0
        figures = 0
        asleep = 0
        held = 0
        turning = 0
        joints = 0
        cars = 0
        groups = 0
        if (allocated(physics%kind)) then
            do slot = 1, min(slots, size(physics%kind))
                if (.not. scene_entities%is_alive(slot - 1)) cycle
                if (physics%kind(slot) == BODY_STATIC) fixed = fixed + 1
                if (physics%kind(slot) /= BODY_DYNAMIC) cycle
                if (physics%inverse_mass(slot) <= 0.0_c_float) then
                    guided = guided + 1
                else
                    moving = moving + 1
                end if
                if (physics%character(slot)) figures = figures + 1
                if (physics%asleep(slot)) asleep = asleep + 1
                if (physics%held(slot)) held = held + 1
                if (physics%turns(slot)) turning = turning + 1
            end do
            joints = count(physics%joint_kind(:physics%joint_count) /= JOINT_NONE)
            cars = count(physics%vehicles(:physics%vehicle_count)%used)
            groups = count_groups(slots)
        end if
        call add(text, "bodies unbeweglich " // whole(fixed) // "  beweglich " // whole(moving) // "  geführt " // whole(guided) &
                 // "  Spielfiguren " // whole(figures) // "  frei drehend " // whole(turning))
        call add(text, "bodies schlafend " // whole(asleep) // "  festgehalten " // whole(held) // "  Gruppen " // whole(groups) &
                 // "  Pause " // yes(paused))
        if (allocated(physics%kind)) then
            call add(text, "joints " // whole(joints) // "  vehicles " // whole(cars) // "  ladders " // whole(physics%ladder_count) &
                     // "  Netze " // whole(physics%mesh_count))
            call add(text, "contacts Kugeln " // whole(contacts) // "  Körper " // whole(physics%pair_count))
        end if

        zone_count = count(zone_world%shape(0:zone_world%highest) /= 0)
        call add(text, "zones " // whole(zone_count) // "  beobachtet " // whole(zone_world%watched_count))

        lights_lit = count(light_on(:light_count) .and. light_used(:light_count))
        lights_shading = count(light_shadow(:light_count) .and. light_used(:light_count))
        call add(text, "lights " // whole(count(light_used(:light_count))) // "  an " // whole(lights_lit) // "  mit Schatten " &
                 // whole(lights_shading))

        if (navigation%nx > 0 .and. allocated(navigation%walkable)) then
            walkable = count(navigation%walkable)
            call add(text, "nav Zellen " // whole(navigation%nx) // " x " // whole(navigation%nz) // "  Kante " // num(navigation%cell) &
                     // "  begehbar " // whole(walkable) // "  Türen " // whole(navigation%door_count))
            if (navigation%door_count > 0 .and. allocated(navigation%opened)) then
                text = text // " (offen " // whole(count(navigation%opened(:navigation%door_count))) // ", verschlossen " &
                       // whole(navigation%locked_count) // ")"
            end if
            text = text // "  Leitern " // whole(navigation%ladder_count)
        else
            call add(text, "nav keine")
        end if

        call add(text, "models " // whole(model_files%count()) // "  particles " // whole(particles%count) // "  Posen gehalten " &
                 // whole(held_poses()) // "  Knoten geführt " // whole(drive_count))
        if (reach_count > 0) text = text // "  Ketten geführt " // whole(reach_count)
        if (prefetch_cancelled() > 0) text = text // "  Vorladeaufträge verworfen " // whole(prefetch_cancelled())
        do i = 1, 2
            if (.not. camera_counts_known(i)) cycle
            if (i == 1) then
                call add(text, "camera" // camera_count_text(i))
            else
                call add(text, "view" // camera_count_text(i))
            end if
        end do
        ! Nur wenn eine Karte fehlt; sonst bleibt der Abzug ohne diese Zeile.
        unheld = unheld_decal_maps()
        if (unheld > 0) call add(text, "decals Karten nicht gehalten " // whole(unheld))
        call add(text, runtime_limits_text())
        address = shared_text(text)
    end function api_world_report

    function camera_count_text(view) result(text)
        integer, intent(in) :: view
        character(len=:), allocatable :: text
        text = " Netzaufrufe " // whole(camera_draw_counts(1, view)) // "  vorher " &
            // whole(camera_draw_counts(2, view)) // "  zusammenfassbar " // whole(camera_draw_counts(3, view))
    end function camera_count_text

    ! Nur im Hauptthread geladene Modelle, niemals der zeitabhängige Stand des Vorladers.
    function api_report_model_loaded(path) result(loaded)
        character(len=*), intent(in) :: path
        logical(c_bool) :: loaded

        loaded = logical(model_files%has(asset_path(path)), c_bool)
    end function api_report_model_loaded

    function api_particles_report() result(address)
        type(c_ptr) :: address
        character(len=:), allocatable :: text
        integer :: source, living, i, alive(MAX_EMITTERS)

        text = "  Quellen " // whole(count(particles%emitters%used)) // " von " // whole(MAX_EMITTERS) &
            // "  lebende Teilchen " // whole(particles%count) // " von " // whole(MAX_PARTICLES)
        ! Lebende Teilchen je Quelle in einem Durchgang (je Quelle über alle Teilchen kostete bei 512 Quellen rund 5 ms).
        alive = 0
        if (allocated(particles%source)) then
            do i = 1, particles%count
                alive(particles%source(i)) = alive(particles%source(i)) + 1
            end do
        end if
        do source = 1, MAX_EMITTERS
            living = alive(source)
            ! Entfernte Quellen dürfen noch lebende Teilchen haben.
            if (.not. particles%emitters(source)%used .and. living == 0) cycle
            associate (emitter => particles%emitters(source))
                call add(text, "  source " // whole(source - 1) // "  aktiv " // yes(emitter%used) &
                    // "  lebend " // whole(living) // "  rate " // num(emitter%rate) // "  life " // num(emitter%life) &
                    // "  position " // triple(emitter%position) // "  box " // triple(emitter%box) &
                    // "  folgt Kamera " // yes(emitter%follow) // "  collide " // whole(emitter%collide) &
                    // "  Bild " // yes(emitter%imaged))
            end associate
        end do
        address = shared_text(text)
    end function api_particles_report

    function api_sound_report() result(address)
        type(c_ptr) :: address
        character(len=:), allocatable :: text, path
        integer :: slot, handle, sound

        text = "  Stimmen " // whole(count(voices%voices%sound /= 0)) // " von " // whole(MAX_VOICES) &
            // "  hörbare Grenze " // whole(MAX_HEARD) // "  master " // num(voices%master)
        call add(text, "  output Tiefpass " // num(real(output_stage%cutoff, c_float)) &
            // " Ziel " // num(output_stage%lowpass_goal()) // "  filtert " // yes(output_stage%filtering) &
            // "  Dämpfung " // num(output_stage%volume) // " Ziel " // num(output_stage%volume_goal))
        do slot = 1, MAX_VOICES
            associate (voice => voices%voices(slot))
                sound = voice%sound
                if (sound == 0) cycle
                handle = slot - 1 + voice%generation * MAX_VOICES
                path = "ohne Pfad"
                if (allocated(sounds)) then
                    if (sound <= size(sounds)) then
                        if (allocated(sounds(sound)%path)) path = sounds(sound)%path
                    end if
                end if
                call add(text, "  voice " // whole(handle) // "  sound " // whole(sound - 1) // " " // path &
                    // "  Pegel " // num(audio_voice_level(handle, 0.03_c_float)) // "  volume " // num(voice%volume) &
                    // "  gain " // num(voice%gain(1)) // " " // num(voice%gain(2)) &
                    // "  Tiefpass " // num(real(voice%stage%cutoff, c_float)) &
                    // " Ziel " // num(voice%stage%lowpass_goal()) // "  filtert " // yes(voice%stage%filtering) &
                    // "  Dämpfung " // num(voice%stage%volume) // " Ziel " // num(voice%stage%volume_goal) &
                    // "  räumlich " // yes(voice%spatial) // "  position " // triple(voice%position) &
                    // "  folgt entity " // whole(voice%follow) // "  range " // num(voice%reference) &
                    // " " // num(voice%maximum) // "  loop " // yes(voice%loop) // "  endet " // yes(voice%stopping))
                ! Nur bei angehaltenen Stimmen, damit der Abzug ohne Pause gleich bleibt.
                if (voice%paused) text = text // "  angehalten ja  Stelle " // whole(voice%cursor)
                ! Nur bei geradliniger Abfallkurve, damit der Abzug ohne Angabe gleich bleibt.
                if (voice%falloff == FALLOFF_LINEAR) text = text // "  Abfall geradlinig"
            end associate
        end do
        address = shared_text(text)
    end function api_sound_report

    function api_greenery_report() result(address)
        type(c_ptr) :: address
        character(len=:), allocatable :: text
        integer :: layer, stored, cells

        stored = 0
        cells = 0
        do layer = 1, MAX_LAYERS
            if (.not. greenery%layers(layer)%used) cycle
            stored = stored + greenery%layers(layer)%stored
            cells = cells + greenery%layers(layer)%cells
        end do
        text = "  Felder " // whole(count(greenery%layers%used)) // " von " // whole(MAX_LAYERS) &
            // "  Zellen " // whole(cells) // "  Exemplare " // whole(stored) &
            // "  gezeichnet Hauptsicht zuletzt " // whole(scatter_shown) // " von " // whole(SCATTER_VISIBLE)
        do layer = 1, MAX_LAYERS
            associate (field => greenery%layers(layer))
                if (.not. field%used) cycle
                call add(text, "  field " // whole(layer - 1) // "  model " // model_path(field%model) &
                    // "  Zellen " // whole(field%cells) // "  Exemplare " // whole(field%stored) // "  far " // num(field%far))
            end associate
        end do
        address = shared_text(text)
    end function api_greenery_report

    ! Sichtlisten des zuletzt zusammengestellten Hauptbilds: keine neue Entfernungs-/Sichtrechnung.
    ! Auch --headless stellt diese Listen zusammen; --report-at läuft vor dem nächsten Zusammenstellen.
    function drawn_detail(entity, model) result(text)
        integer, intent(in) :: entity, model
        character(len=:), allocatable :: text
        integer :: level, shown, entry, found
        real(c_float) :: packed, share

        text = "  gezeichnet Hauptsicht zuletzt keine"
        if (.not. allocated(order) .or. .not. allocated(matrices)) return
        if (entity + 1 > size(matrices, 3)) return
        shown = model
        found = 0
        do level = 0, 8
            if (shown < 1 .or. shown > MAX_MODELS) exit
            do entry = model_first(shown) + 1, model_first(shown) + model_instances(shown)
                if (entry > size(order)) exit
                if (order(entry) /= entity) cycle
                if (found == 0) then
                    text = "  gezeichnet Hauptsicht zuletzt Stufe " // whole(level)
                else
                    text = text // " + " // whole(level)
                end if
                found = found + 1
                exit
            end do
            shown = model_far(shown)
        end do
        if (found == 0) return
        packed = matrices(4, 3, entity + 1)
        share = packed - floor(packed)
        if (share > 0.0_c_float) then
            text = text // "  Überblendung feiner Anteil " // num(share)
            if (found == 1) text = text // " (Sichtweite)"
        else
            text = text // "  Überblendung keine"
        end if
    end function drawn_detail

    ! --- Bausteine ---

    ! Zahl der verschiedenen Gruppen unter den lebenden Körpern.
    function count_groups(slots) result(groups)
        integer, intent(in) :: slots
        integer :: groups

        integer, allocatable :: found(:)
        integer :: slot, group, used

        groups = 0
        if (.not. allocated(physics%clique)) return
        allocate (found(64))
        used = 0
        do slot = 1, min(slots, size(physics%clique))
            group = physics%clique(slot)
            if (group == 0) cycle
            if (.not. scene_entities%is_alive(slot - 1)) cycle
            if (used > 0) then
                if (any(found(:used) == group)) cycle
            end if
            if (used == size(found)) found = [found, found]
            used = used + 1
            found(used) = group
        end do
        groups = used
    end function count_groups

    function held_poses() result(held)
        integer :: held

        held = 0
        if (allocated(held_index)) held = count(held_index > 0)
    end function held_poses

    ! Ein Wert aus den Arrays der Entities: component wie in entity_array, slot ab 1.
    function value_of(component, slot) result(value)
        integer, intent(in) :: component, slot
        real(c_float) :: value

        real(c_float), pointer :: values(:)

        call c_f_pointer(scene_entities%array_address(component), values, [slot])
        value = values(slot)
    end function value_of

    ! Die Zeile zum Körper auf dem Platz slot.
    function body_line(slot) result(line)
        integer, intent(in) :: slot
        character(len=:), allocatable :: line

        real(c_float) :: half(3), size

        line = "body keiner"
        if (.not. allocated(physics%kind)) return
        if (slot > ubound(physics%kind, 1)) return
        if (physics%kind(slot) == BODY_NONE) return
        size = value_of(6, slot)
        half = physics%half(:, slot) * size
        select case (physics%shape(slot))
        case (SHAPE_SPHERE)
            line = "body sphere r " // num(half(1))
        case (SHAPE_BOX)
            line = "body box half " // triple(half)
        case (SHAPE_CAPSULE)
            line = "body capsule r " // num(half(1)) // " h " // num(2.0_c_float * (half(1) + half(2)))
        case (SHAPE_MESH)
            line = "body mesh"
            if (physics%mesh_index(slot) > 0) then
                if (allocated(physics%meshes(physics%mesh_index(slot))%normal)) &
                    line = line // " Dreiecke " // whole(size_of_mesh(physics%mesh_index(slot)))
            end if
        case default
            line = "body Form " // whole(physics%shape(slot))
        end select
        if (physics%kind(slot) == BODY_STATIC) then
            line = line // "  unbeweglich"
        else
            if (physics%character(slot)) then
                line = line // "  Spielfigur"
            else if (physics%inverse_mass(slot) <= 0.0_c_float) then
                line = line // "  geführt"
            else
                line = line // "  beweglich"
            end if
            if (physics%inverse_mass(slot) > 0.0_c_float) line = line // "  Masse " // num(1.0_c_float / physics%inverse_mass(slot))
            if (physics%held(slot)) then
                line = line // "  festgehalten"
            else if (physics%asleep(slot)) then
                line = line // "  schläft"
            else
                line = line // "  wach"
            end if
            if (physics%grounded(slot)) then
                line = line // "  am Boden ja (Untergrund " // whole(physics%ground_surface(slot)) // ")"
            else
                line = line // "  am Boden nein"
            end if
            if (physics%climbing(slot)) line = line // "  klettert"
            if (physics%turns(slot)) line = line // "  dreht frei"
            ! Betrieb mit Posezielen, mit ausstehendem Ziel.
            if (physics%posed(slot)) then
                line = line // "  Poseziele"
                if (physics%posed_pending(slot)) line = line // " (Ziel offen)"
            end if
            if (physics%rolls(slot)) line = line // "  rollt"
            if (physics%rides(slot)) line = line // "  Aufbau eines Fahrzeugs"
        end if
        if (physics%surface(slot) /= 0) line = line // "  Untergrund " // whole(physics%surface(slot))
        if (physics%clique(slot) /= 0) line = line // "  Gruppe " // whole(physics%clique(slot))
        if (physics%jointed(slot)) line = line // "  an Gelenken"
        if (physics%ccd(slot)) line = line // "  ccd an"
        if (any(physics%offset(:, slot) /= 0.0_c_float)) line = line // "  Versatz " // triple(physics%offset(:, slot))
    end function body_line

    function size_of_mesh(index) result(triangles)
        integer, intent(in) :: index
        integer :: triangles

        triangles = size(physics%meshes(index)%normal, 2)
    end function size_of_mesh

    ! Bewegungsablauf der Entity (ab 0) mit dem Modell model.
    subroutine add_animation(text, entity, model)
        character(len=:), allocatable, intent(inout) :: text
        integer, intent(in) :: entity, model

        integer :: clip

        clip = animation_clip(entity)
        if (clip /= 0) then
            call add(text, "animation " // whole(clip) // " " // clip_name(model, clip) // "  Zeit " // num(animation_time(entity)) &
                     // " von " // num(animation_duration(entity)) // "  Tempo " // num(animation_speed(entity)) // "  Schleife " &
                     // yes(animation_loop(entity)))
            if (animation_from(entity) /= 0) then
                text = text // "  blendet aus " // whole(animation_from(entity)) // " " // clip_name(model, animation_from(entity)) &
                       // " (" // num(animation_fade(entity)) // " von " // num(animation_fade_length(entity)) // ")"
            end if
        end if
    end subroutine add_animation

    ! Je geführter Kette der Entity (ab 0) mit dem Modell model eine Zeile: Endknoten, Kette, Gewicht, Ziel, was sie
    ! gerade tut und wie weit das Ende in diesem Schritt vom Ziel liegt.
    subroutine add_reaches(text, entity, model)
        character(len=:), allocatable, intent(inout) :: text
        integer, intent(in) :: entity, model

        character(len=:), allocatable :: line
        integer :: entry, state
        real(c_float) :: gap

        if (reach_count == 0) return
        if (model < 1 .or. model > model_files%count()) return
        associate (loaded => model_files%loaded_model(model))
            if (.not. allocated(loaded%skeleton)) return
            entry = reach_head(entity)
            do while (entry /= 0)
                call reach_gap(entity, loaded%skeleton, entry, gap, state)
                line = "reach " // node_name(loaded%skeleton, reach_tip(entry)) // "  Kette " &
                       // node_name(loaded%skeleton, reach_root(entry)) // " " // node_name(loaded%skeleton, reach_middle(entry)) &
                       // "  Gewicht " // num(reach_weight(entry))
                if (reach_target(entry) < 0) then
                    line = line // "  Ziel Welt " // triple(reach_offset(1:3, 4, entry))
                else
                    line = line // "  Ziel entity " // whole(reach_target(entry))
                    if (reach_target_node(entry) > 0) line = line // " Knoten " // whole(reach_target_node(entry))
                    line = line // " Versatz " // triple(reach_offset(1:3, 4, entry))
                end if
                if (any(reach_pole(:, entry) /= 0.0_c_float)) line = line // "  Pol " // triple(reach_pole(:, entry))
                if (reach_facing(entry) > 0.0_c_float) line = line // "  Drehung " // num(reach_facing(entry))
                select case (state)
                case (REACH_LEADS)
                    line = line // "  führt, Abstand " // num(gap)
                case (REACH_HELD)
                    line = line // "  ruht (Pose gehalten)"
                case (REACH_CIRCLE)
                    line = line // "  ruht (Ziel hängt an der Kette)"
                case default
                    line = line // "  ruht (Ziel fehlt)"
                end select
                call add(text, line)
                entry = reach_next(entry)
            end do
        end associate
    end subroutine add_reaches

    ! Name des Knotens node (ab 1) im Gerüst, in Anführungszeichen.
    function node_name(skeleton, node) result(name)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: node
        character(len=:), allocatable :: name

        name = '""'
        if (.not. allocated(skeleton%names)) return
        if (node >= 1 .and. node <= size(skeleton%names)) name = '"' // trim(skeleton%names(node)) // '"'
    end function node_name

    ! Name des Ablaufs clip (ab 1) im Modell, in Anführungszeichen; leer, wenn das Modell ihn nicht hat.
    function clip_name(model, clip) result(name)
        integer, intent(in) :: model, clip
        character(len=:), allocatable :: name

        name = '""'
        if (model < 1 .or. model > model_files%count() .or. clip < 1) return
        associate (loaded => model_files%loaded_model(model))
            if (.not. allocated(loaded%skeleton)) return
            if (.not. allocated(loaded%skeleton%clips)) return
            if (clip > size(loaded%skeleton%clips)) return
            if (allocated(loaded%skeleton%clips(clip)%name)) name = '"' // loaded%skeleton%clips(clip)%name // '"'
        end associate
    end function clip_name

    ! Die Zeile zum Gelenk mit dem Index joint (ab 1); leer, wenn es das nicht gibt. Die Lücke ist der Abstand der
    ! beiden Ankerpunkte in der Welt: was der Löser gerade nicht zusammenhält.
    function joint_line(joint) result(line)
        integer, intent(in) :: joint
        character(len=:), allocatable :: line

        integer :: a, b
        real(c_float) :: at_a(3), at_b(3)

        line = ""
        if (.not. allocated(physics%kind)) return
        if (joint < 1 .or. joint > physics%joint_count) return
        if (physics%joint_kind(joint) == JOINT_NONE) return
        a = physics%joint_a(joint)
        b = physics%joint_b(joint)
        line = "joint " // whole(joint - 1)
        select case (physics%joint_kind(joint))
        case (JOINT_BALL)
            line = line // " ball"
        case (JOINT_HINGE)
            line = line // " hinge"
        case (JOINT_CONE)
            line = line // " cone"
        end select
        line = line // "  entity " // whole(scene_entities%handle_of(a - 1))
        at_a = anchor_in_world(a, physics%joint_at_a(:, joint))
        if (b >= 1) then
            line = line // " mit " // whole(scene_entities%handle_of(b - 1))
            at_b = anchor_in_world(b, physics%joint_at_b(:, joint))
        else
            line = line // " mit Welt"
            at_b = physics%joint_at_b(:, joint)
        end if
        line = line // "  Anker " // triple(at_a) // "  Lücke " // num(norm2(at_a - at_b))
        if (physics%joint_kind(joint) == JOINT_CONE) then
            line = line // "  Schwenk " // num(physics%joint_swing(joint))
        end if
        if (physics%joint_kind(joint) /= JOINT_BALL .and. physics%joint_low(joint) <= physics%joint_high(joint)) then
            line = line // "  Anschlag " // num(physics%joint_low(joint)) // " bis " // num(physics%joint_high(joint))
        end if
        if (physics%joint_friction(joint) /= 0.0_c_float) line = line // "  Reibung " // num(physics%joint_friction(joint))
        if (physics%joint_stiffness(joint) /= 0.0_c_float) line = line // "  Feder " // num(physics%joint_stiffness(joint))
        if (physics%joint_torque(joint) /= 0.0_c_float) line = line // "  Antrieb " // num(physics%joint_speed(joint))
    end function joint_line

    ! Ein Punkt im Raum des Körpers auf dem Platz slot als Punkt der Welt.
    function anchor_in_world(slot, local) result(point)
        integer, intent(in) :: slot
        real(c_float), intent(in) :: local(3)
        real(c_float) :: point(3)

        real(c_float) :: spin(4, 4)

        point = local
        if (slot < 1 .or. slot > scene_entities%slot_count()) return
        if (physics%turns(slot)) then
            spin = quaternion_matrix(physics%spin(:, slot))
            point = matmul(spin(1:3, 1:3), local)
        end if
        point = point + scene_entities%body_center(physics, slot - 1)
    end function anchor_in_world

    ! Die Zeile zum Fahrzeug mit dem Index index (ab 1); leer, wenn es das nicht gibt.
    function vehicle_line(index) result(line)
        integer, intent(in) :: index
        character(len=:), allocatable :: line

        integer :: wheel
        real(c_float) :: speed

        line = ""
        if (.not. allocated(physics%kind)) return
        if (index < 1 .or. index > physics%vehicle_count) return
        associate (car => physics%vehicles(index))
            if (.not. car%used) return
            speed = 0.0_c_float
            if (car%body >= 1 .and. car%body <= ubound(physics%kind, 1)) &
                speed = norm2([physics%velocity_x(car%body), physics%velocity_y(car%body), physics%velocity_z(car%body)])
            line = "vehicle " // whole(index - 1) // "  entity " // whole(scene_entities%handle_of(car%body - 1)) // "  Tempo " &
                   // num(speed) // "  Gas " // num(car%throttle) // "  Lenkung " // num(car%steer) // "  Bremse " // num(car%brake) &
                   // "  Räder " // whole(car%wheels) // " am Boden"
            do wheel = 1, car%wheels
                line = line // " " // yes(car%grounded(wheel))
            end do
            line = line // "  Federn"
            do wheel = 1, car%wheels
                line = line // " " // num(car%length(wheel))
            end do
        end associate
    end function vehicle_line

    function model_path(model) result(path)
        integer, intent(in) :: model
        character(len=:), allocatable :: path

        path = "keines"
        if (model >= 1 .and. model <= model_files%count()) path = model_files%path_of(model)
    end function model_path

    ! Hängt eine Zeile an.
    subroutine add(text, line)
        character(len=:), allocatable, intent(inout) :: text
        character(len=*), intent(in) :: line

        if (len(line) == 0) return
        if (len(text) > 0) then
            text = text // NEWLINE // line
        else
            text = line
        end if
    end subroutine add

    pure function yes(flag) result(word)
        logical, intent(in) :: flag
        character(len=:), allocatable :: word

        if (flag) then
            word = "ja"
        else
            word = "nein"
        end if
    end function yes

    pure function whole(value) result(digits)
        integer, intent(in) :: value
        character(len=:), allocatable :: digits

        character(len=16) :: buffer

        write (buffer, '(i0)') value
        digits = trim(buffer)
    end function whole

    ! Eine Zahl mit drei Stellen hinter dem Punkt, immer mit einer Ziffer davor und nie als „-0.000“.
    pure function num(value) result(digits)
        real(c_float), intent(in) :: value
        character(len=:), allocatable :: digits

        character(len=48) :: buffer

        if (value /= value) then
            digits = "NaN"
            return
        end if
        if (abs(value) > 1.0e30_c_float) then
            digits = merge("-unendlich", "+unendlich", value < 0.0_c_float)
            return
        end if
        if (abs(value) < 0.0005_c_float) then
            digits = "0.000"
            return
        end if
        write (buffer, '(f0.3)') value
        digits = trim(adjustl(buffer))
        if (digits(1:1) == ".") then
            digits = "0" // digits
        else if (len(digits) > 1) then
            if (digits(1:2) == "-.") digits = "-0" // digits(2:)
        end if
        if (digits == "-0.000") digits = "0.000"
    end function num

    pure function triple(values) result(digits)
        real(c_float), intent(in) :: values(3)
        character(len=:), allocatable :: digits

        digits = num(values(1)) // " " // num(values(2)) // " " // num(values(3))
    end function triple

end module api_report
