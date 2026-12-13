! Was die Engine pro Frame tut: Start und Ende, der Schritt der Spiellogik (feste Körper, Berührungen, Eingabe),
! Bewegungsabläufe, Ton und das Neuladen geänderter Assets. Das Zusammenstellen der Szene für den Renderer steht in
! engine_scene.
module engine_frame
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_int, c_int32_t, c_ptr
    use :: platform, only: input_state
    use :: engine_reflection_probes, only: reflection_probes_release
    use :: api_ribbons, only: ribbon_look_sum
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: files, only: file_signature, forget_file_signature
    use :: model_reader, only: forget_model_files, KEEP_SECONDS
    use :: prefetch, only: prefetch_pending, prefetch_stop
    use :: models, only: report_scene_parts
    use :: scene_source, only: load_scene, scene_description
    use :: physics_diagnostics, only: LIMIT_ENTITY_OUTPUT
    use :: bodies, only: merge_pairs
    use :: audio_mixer, only: listener_view, MAX_VOICES
    use :: audio_output, only: audio_start, audio_stop, audio_update, voices
    use :: math3d, only: cross, normalize, roll_axes, hinted_axes
    use :: pipelines, only: SHADOW_VIEWS
    use :: text_overlay, only: CANVAS_HEIGHT
    use :: effects, only: MAX_PARTICLES, SPRITE_FLOATS
    use :: engine_world, only: particles, sprite_data, view_camera, gpu_device, debug_held, debug_views
    use :: lens_dirt, only: lens_dirt_mask
    use :: api_flares, only: flares_stop
    use :: api_videos, only: advance_videos, release_videos
    use :: api_cursor, only: close_cursor, follow_cursor
    use :: window_frame, only: frame_set_scale
    use :: api_gizmo, only: gizmo_step
    use :: api_input, only: input_step_begin, input_step_end, control_wheel_x_take
    use :: api_ui, only: step_ui_pointer
    use :: api_zones, only: hold_zones, update_zones
    use :: api_debug, only: expire_debug_lines
    use :: api_report, only: note_step
    use :: engine_point_shadows, only: point_shadows_step
    use :: api_uv_programs, only: advance_material_clocks
    use :: engine_world, only: air, cloud_wind_fixed, lights, world_clock
    use :: wind, only: advance, wind_at
    use :: engine_world, only: animation_count, animation_list, animation_listed
    use :: engine_world, only: animation_clip, animation_duration, animation_fade, animation_fade_length, animation_from, &
        animation_from_duration, animation_from_loop, animation_from_time, animation_loop, animation_speed, animation_time, &
        animations_used, batches, camera, canvas_width, window_pixels, display_scale, ui_scale, ui_units, scale_changed, &
        highlight, highlight_used, &
        typed_count, CONTACT_CAPACITY, contact_first, contact_second, contacts, &
        ENTITY_CAPACITY, FONT_ATLAS, hud, INSTANCE_CAPACITY, keys_before, keys_down, &
        keys_repeat, light_card, light_grid, light_on_card, matrices, &
        BATCH_START, batch_limit, MAX_MODELS, model_bounds, model_centers, model_files, mouse_before, mouse_now, mouse_values, order, orphans, &
        pad_before, pad_now, pad_present, pad_stick, paused, physics, POSE_CAPACITY, pose_job_entity, &
        pose_job_model, pose_slot, pose_stamp, previous_camera, previous_viewport_camera, scene_count, scene_entities, scene_origins, scenes, &
        shadow_batches, texture_files, TRANSFORM_CAPACITY, view_camera, viewport_active, viewport_camera, viewport_rect, &
        window_handle
    use :: api_entities, only: api_despawn, finish_preloads
    use :: api_models, only: renew_model_details
    use :: engine_world, only: fixed_steps, preload_frame_budget_ms, time_tools
    use :: engine_mix, only: advance_mix, mix_event_amount, mix_event_clip, mix_event_count, mix_event_entity, &
        mix_event_loop, mix_event_start, mix_slot, mix_used, prepare_mix_threads
    use :: engine_camera_attach, only: follow_camera
    use :: engine_poses, only: advance_held, clip_boundary, follow_limbs, follow_nodes, note_events, tidy_reaches
    use :: engine_world, only: event_count
    use :: models, only: model
    use :: engine_particles, only: particle_cover, particle_strikes
    use :: engine_world, only: scroll_clock
    use :: light_cells, only: light_wave_advance
    use, intrinsic :: iso_fortran_env, only: int8
    use :: engine_world, only: billboard_mode, node_mark_head, swap_marks
    use :: engine_world, only: drive_count, held_count, held_index, held_local, HELD_NODE_CAPACITY, held_used
    use :: engine_world, only: reach_head
    use :: engine_world, only: secondary_active
    use :: engine_views, only: views_remember_all
    use :: api_meshes, only: meshes_clear
    use :: api_views, only: api_views_clear, view_following, views_follow
    use :: engine_world, only: view_effect
    use :: runtime_limits, only: runtime_limits_close
    use :: engine_world, only: color_lut_files
    use :: process_control, only: process_shutdown
    use :: job_control, only: job_shutdown
    implicit none
    ! So viele Sekunden je Schritt darf das Fertigstellen im Hintergrund gelesener Modelle kosten.
    real, parameter :: PRELOAD_BUDGET = 0.006
    private

    public :: engine_advance_animations, engine_begin_frame, engine_end_frame, engine_reload_assets, engine_set_canvas, &
        engine_start, engine_set_window_pixels, engine_stop, engine_surface_size, engine_take_input, engine_update_audio, &
        engine_finish_preloads_without_step, &
        engine_refresh_hud, engine_settle_hud, engine_look_sum, engine_loading

    ! So schnell wandelt sich die Form der Wolken (Verschiebung der feinen Lagen des Rauschens je Sekunde).
    real(c_float), parameter :: CLOUD_CHANGE = 0.012_c_float
    ! So viel schneller als der Wind am Boden ziehen die Wolken.
    real(c_float), parameter :: CLOUD_WIND = 4.0_c_float
    real(real64) :: fixed_step_seconds=0.0_real64
    integer(int64) :: preload_step_started=0_int64, preload_clock_rate=0_int64
    logical :: preload_step_timed=.false.

contains

    ! device ist das GPU-Device, window das SDL-Fenster (für Funktionen wie den Fenstertitel); die Formate sind
    ! die der Ziele, in die der Renderer zeichnet (für die Textschicht).
    function engine_start(device, window, color_format, depth_format) result(ok)
        type(c_ptr), intent(in) :: device, window
        integer(c_int), intent(in) :: color_format, depth_format
        logical :: ok

        logical :: light_kernels

        preload_frame_budget_ms=0.0_c_float
        preload_step_timed=.false.
        window_handle = window
        fixed_step_seconds=0.0_real64
        gpu_device = device
        call scene_entities%init(ENTITY_CAPACITY)
        if (allocated(highlight)) deallocate (highlight)
        allocate (highlight(0:ENTITY_CAPACITY - 1))
        highlight = 0_c_int32_t
        highlight_used = 0
        call physics%init(ENTITY_CAPACITY, CONTACT_CAPACITY)
        ! order fasst zwei Listen: die aus Sicht der Kamera sichtbaren Entities und die aus Sicht der Sonne;
        ! dahinter die Listen für die Teile bewegter Modelle.
        allocate (matrices(4, 4, TRANSFORM_CAPACITY), order(INSTANCE_CAPACITY), batches(min(BATCH_START, batch_limit)))
        allocate (animation_clip(0:ENTITY_CAPACITY - 1), animation_time(0:ENTITY_CAPACITY - 1))
        allocate (animation_speed(0:ENTITY_CAPACITY - 1), animation_duration(0:ENTITY_CAPACITY - 1))
        allocate (animation_loop(0:ENTITY_CAPACITY - 1), pose_slot(0:ENTITY_CAPACITY - 1), pose_stamp(0:ENTITY_CAPACITY - 1))
        allocate (pose_job_entity(POSE_CAPACITY), pose_job_model(POSE_CAPACITY))
        animation_clip = 0
        call particles%init()
        if (.not. allocated(sprite_data)) allocate (sprite_data(MAX_PARTICLES * SPRITE_FLOATS))
        allocate (animation_from(0:ENTITY_CAPACITY - 1), animation_from_time(0:ENTITY_CAPACITY - 1), &
                  animation_from_duration(0:ENTITY_CAPACITY - 1), animation_fade(0:ENTITY_CAPACITY - 1), &
                  animation_fade_length(0:ENTITY_CAPACITY - 1), animation_from_loop(0:ENTITY_CAPACITY - 1))
        animation_from = 0
        allocate (animation_list(ENTITY_CAPACITY), animation_listed(0:ENTITY_CAPACITY - 1))
        animation_listed = .false.
        animation_count = 0
        allocate (billboard_mode(0:ENTITY_CAPACITY - 1))
        billboard_mode = 0_int8
        allocate (swap_marks(0:ENTITY_CAPACITY - 1))
        swap_marks = 0
        allocate (node_mark_head(0:ENTITY_CAPACITY - 1))
        node_mark_head = 0
        allocate (held_index(0:ENTITY_CAPACITY - 1), held_local(4, 4, HELD_NODE_CAPACITY))
        held_index = 0
        held_local = 0.0_c_float
        held_count = 0
        held_used = 0
        drive_count = 0
        allocate (reach_head(0:ENTITY_CAPACITY - 1))
        reach_head = 0
        animation_time = 0.0_c_float
        animation_speed = 1.0_c_float
        animation_duration = 0.0_c_float
        animation_loop = .true.
        pose_stamp = 0
        allocate (shadow_batches(SHADOW_VIEWS * min(BATCH_START, batch_limit)))
        allocate (contact_first(CONTACT_CAPACITY), contact_second(CONTACT_CAPACITY))
        ok = texture_files%init(device)
        if (ok) ok = model_files%init(device)
        if (ok) ok = hud%init(device, color_format, depth_format, texture_files%get(FONT_ATLAS))
        if (ok) ok = light_grid%init(device)
        ! Ohne die Kerne fürs indirekte Licht bleibt es stehen.
        if (ok) then
            call light_card%init(device, light_kernels)
            if (.not. light_kernels) light_on_card = .false.
        end if
        if (ok) call audio_start()
    end function engine_start

    ! Die Tiefe der Szene hat ein neues Format (Schablone angefordert); die Textschicht (Beschriftungen, Flächen,
    ! Menüs) legt ihre GPU-Objekte mit dem neuen Tiefenformat neu an. Ohne Gerät geschieht nichts.
    subroutine engine_refresh_hud(color_format, depth_format)
        integer(c_int), intent(in) :: color_format, depth_format

        if (.not. c_associated(gpu_device)) return
        call hud%refresh(gpu_device, color_format, depth_format)
    end subroutine engine_refresh_hud

    ! Ohne Gerät (--headless) gibt es kein prepare des Renderers. Das Hauptprogramm ruft das hier an derselben Stelle
    ! des Bildes auf wie mit Gerät, damit box-stat denselben Zeitraum zählt (Zähler :rebuilt und :patched).
    subroutine engine_settle_hud()
        call hud%settle_boxes()
    end subroutine engine_settle_hud

    ! Gibt Modelle und Texturen frei; vor game_window%close aufrufen.
    subroutine engine_stop()
        ! Netze aus dem Skript: Transferpuffer vor dem Gerät freigeben.
        call meshes_clear()
        call api_views_clear()
        call close_cursor()
        call release_videos()
        call audio_stop()
        call hud%destroy()
        call light_card%destroy()
        call light_grid%destroy()
        call prefetch_stop()
        call model_files%destroy()
        call reflection_probes_release()
        call texture_files%destroy()
        call color_lut_files%destroy()
        call lights%color%clear()
        call lens_dirt_mask%clear(gpu_device)
        lights%lens_dirt = 0.0_c_float
        call flares_stop()
        ! Ein gestarteter Kindprozess bleibt nicht zurück, wenn die Engine endet.
        call process_shutdown()
        ! Ein laufender Auftrag endet samt seiner Gruppe; kein Waise, kein Zombie.
        call job_shutdown()
    end subroutine engine_stop

    ! Zu Beginn jedes Frames vor dem Skript aufrufen: bewegt die festen Körper um dt Sekunden und bestimmt, welche
    ! Entities sich gerade berühren (Kugeln der Kollisionsprüfung, die sich überlappen, und feste Körper, die
    ! aneinanderstoßen).
    subroutine engine_begin_frame(dt)
        real(c_float), intent(in) :: dt

        integer :: i
        logical :: contact_overflow

        ! Nur im ausdrücklich gewählten Uhrweg: Physik und Skript teilen die
        ! Gesamtdauer mit der späteren Fertigstellung. Der feste FIFO-Weg bleibt frei davon.
        preload_step_timed=.false.
        if (preload_frame_budget_ms > 0.0_c_float) then
            if (.not. fixed_steps) then
                call system_clock(preload_step_started,preload_clock_rate)
                preload_step_timed=preload_clock_rate > 0_int64
            end if
        end if
        ! Die Nummer des Schritts, für Abzüge (api_report).
        fixed_step_seconds=real(dt,real64)
        call note_step()
        ! Auswahl der Punktlichter mit Schatten und Rampe, je fester Schritt (ohne set-point-shadows nichts).
        call point_shadows_step()
        if (world_clock%enabled) call world_clock%advance(real(dt, real64))
        call view_effect%advance(dt)
        ! Der Stand vor diesem Schritt, zwischen dem und dem neuen das Bild liegt.
        call scene_entities%remember()
        if (allocated(physics%kind)) call physics%remember_spin()
        previous_camera = camera
        previous_viewport_camera = viewport_camera
        if (secondary_active > 0) call views_remember_all()
        ! In der Pause stehen die festen Körper; das Skript läuft weiter (es bedient etwa das Menü).
        if (.not. paused) then
            physics%air = air
            call scene_entities%step_bodies(physics, dt)
        else
            if (allocated(physics%impacts)) call physics%impacts%begin_step()
        end if
        ! Entities, deren Knoten Gliedern folgen, stehen, wo ihr erstes Glied nach diesem Schritt ist.
        call follow_limbs()
        call scene_entities%find_contacts(contact_first, contact_second, contacts, contact_overflow)
        if (contact_overflow) call physics%diagnostics%overflow(LIMIT_ENTITY_OUTPUT)
        ! In der Pause gehört die alte Paarliste noch den Körpern des letzten Schritts.
        if (.not. paused .and. physics%pair_count > 0) then
            call merge_pairs(contact_first, contact_second, contacts, physics%pair_first(:physics%pair_count), &
                             physics%pair_second(:physics%pair_count), contact_overflow)
            if (contact_overflow) call physics%diagnostics%overflow(LIMIT_ENTITY_OUTPUT)
        end if
        ! Skripte bekommen Kennungen, keine Plätze.
        do i = 1, contacts
            contact_first(i) = int(scene_entities%handle_of(int(contact_first(i))), c_int32_t)
            contact_second(i) = int(scene_entities%handle_of(int(contact_second(i))), c_int32_t)
        end do
        ! Wer nach diesem Schritt in welcher Zone liegt; in der Pause eines Spiels niemand neu (Ereignisse kommen nach
        ! dem Fortsetzen, genau einmal).
        if (paused) then
            call hold_zones()
        else
            call update_zones()
        end if
        call expire_debug_lines()
    end subroutine engine_begin_frame

    ! Rückt die laufenden Bewegungsabläufe um dt Sekunden vor; einmal pro Frame vor dem Skript aufrufen.
    ! Vier Zahlen für alles, was die Szene ohne Eingabe verändert und die Engine selbst bemerkt: Lage und Aussehen der
    ! Entities, laufende Bewegungsabläufe, die Kamera, die gehaltenen Debug-Strecken. Zeichnen nur bei Änderung
    ! zeichnet, wenn sie sich von Durchgang zu Durchgang ändert. Nicht darin: Uhren, die immer laufen (Wolken, Wind),
    ! das indirekte Licht und Himmel; wer sie zeigt, ruft keep-awake.
    ! Ob Aufträge des Ladens im Hintergrund noch offen sind (angefordert, nicht abgeholt): Ihr Ergebnis ändert das Bild,
    ! ohne dass sich vorher etwas bewegt hat. Zeichnen nur bei Änderung zeichnet so lange weiter.
    function engine_loading() result(yes)
        logical :: yes

        yes = prefetch_pending() > 0
    end function engine_loading

    subroutine engine_look_sum(parts)
        real(real64), intent(out) :: parts(4)

        integer :: entity, line, base, place, listed
        real(real64) :: item, viewport_item

        parts = 0.0_real64
        parts(1) = scene_entities%look_sum()
        item = 0.0_real64
        do base = 1, 3
            item = item + real(camera%eye(base), real64) * (7.0_real64 + base) &
                   + real(camera%target(base), real64) * (31.0_real64 + base)
        end do
        parts(2) = item + real(camera%fov_y, real64) * 101.0_real64 + real(camera%roll, real64) * 103.0_real64 &
                   + real(camera%near, real64) * 107.0_real64 + real(camera%far, real64) * 109.0_real64
        if (camera%ortho) parts(2) = parts(2) + 277.0_real64 + real(camera%ortho_height, real64) * 271.0_real64
        ! Auch die Kamera des Rechtecks und das Rechteck selbst gehören dazu, aber nur die aktiven Plätze (die übrigen
        ! tragen Vorgabewerte). Sonst zeichnete redraw = on-demand nicht, wenn sich nur die Kamera eines Rechtecks
        ! bewegt, und der Blick spränge in einem Zug. Ohne aktives Rechteck ändert sich an der Summe nichts.
        do place = 1, 4
            if (.not. viewport_active(place)) cycle
            viewport_item = 0.0_real64
            do base = 1, 3
                viewport_item = viewport_item + real(viewport_camera(place)%eye(base), real64) * (211.0_real64 + base) &
                              + real(viewport_camera(place)%target(base), real64) * (223.0_real64 + base) &
                              + real(viewport_camera(place)%up(base), real64) * (239.0_real64 + base)
            end do
            viewport_item = viewport_item + real(viewport_camera(place)%fov_y, real64) * 251.0_real64 &
                          + real(viewport_camera(place)%roll, real64) * 257.0_real64 &
                          + real(viewport_camera(place)%near, real64) * 263.0_real64 &
                          + real(viewport_camera(place)%far, real64) * 269.0_real64 &
                          + real(viewport_camera(place)%ortho_height, real64) * 271.0_real64 &
                          + merge(1.0_real64, 0.0_real64, viewport_camera(place)%ortho) * 277.0_real64
            do base = 1, 4
                viewport_item = viewport_item + real(viewport_rect(base, place), real64) * real(281 + base, real64)
            end do
            parts(2) = parts(2) + viewport_item * real(place, real64)
        end do
        if (animations_used) then
            ! Nur Plätze mit laufendem Ablauf: Die übrigen ändern ihren Beitrag nicht (engine_animation_list).
            do listed = 1, animation_count
                entity = animation_list(listed)
                item = real(animation_time(entity), real64) + 3.0_real64 * real(animation_fade(entity), real64) &
                       + 5.0_real64 * real(animation_clip(entity), real64) + 7.0_real64 * real(animation_from(entity), real64)
                parts(3) = parts(3) + item * real(entity + 1, real64)
            end do
        end if
        parts(4) = real(debug_views, real64) * 13.0_real64 + real(debug_held%count, real64)
        ! Bänder zählen mit (jede Änderung erhöht ihren Stand).
        parts(4) = parts(4) + ribbon_look_sum()
        if (allocated(debug_held%values)) then
            do line = 1, debug_held%count * 12
                parts(4) = parts(4) + real(debug_held%values(line), real64) * real(line, real64)
            end do
        end if
    end subroutine engine_look_sum

    subroutine engine_advance_animations(dt)
        real(c_float), intent(in) :: dt

        integer :: entity, listed, kept
        type(model), pointer :: shown
        real(c_float) :: boundary, amount

        ! Videos laufen mit der Zeit des Bildes, auch in der Pause.
        call advance_videos(dt)
        ! Partikel gehören wie Bewegungsabläufe zum Bild und laufen mit dessen Zeit.
        if (.not. paused) then
            call advance(air, dt)
            call particle_cover(view_camera%eye)
            call particles%step(dt, view_camera%eye, wind_at(air, view_camera%eye))
            call particle_strikes(dt, view_camera%eye)
        end if
        ! Die Wolken ziehen mit dem Wind und ändern langsam ihre Form; auf lange Sicht bleibt die Zahl klein, damit
        ! das Rauschen im Shader genau bleibt.
        if (.not. paused .and. lights%cloud_cover > 0.0_c_float) then
            ! In der Höhe weht es kräftiger als am Boden.
            if (.not. cloud_wind_fixed) lights%cloud_wind = CLOUD_WIND * air%flow
            lights%cloud_drift(1:2) = modulo(lights%cloud_drift(1:2) - lights%cloud_wind * dt / max(lights%cloud_size, 1.0_c_float), &
                                             512.0_c_float)
            lights%cloud_drift(3) = modulo(lights%cloud_drift(3) + CLOUD_CHANGE * dt, 512.0_c_float)
        end if
        if (.not. paused) then
            scroll_clock = scroll_clock + real(dt, real64)
            ! Die Lichtwellen laufen mit der Zeit des Bildes wie die Uhren der Materialien.
            call light_wave_advance(dt)
            call advance_material_clocks(dt)
        end if
        ! Posen auf dem Weg vom gehaltenen Stand zurück zum Ablauf (eine Gliederpuppe steht auf).
        if (.not. paused) call advance_held(dt)
        ! Arbeitsfelder des Mischkerns je Thread (außerhalb paralleler Abschnitte angelegt).
        call prepare_mix_threads()
        if (.not. paused) call advance_programs()
        if (.not. animations_used .or. paused) return
        ! Nur die Plätze der dichten Liste, in Platzfolge (engine_animation_list). Wer nach dem Überblenden in die
        ! Ruhelage nichts mehr zu tun hat, fällt dabei heraus (kept zählt die Bleibenden).
        kept = 0
        do listed = 1, animation_count
            entity = animation_list(listed)
            kept = kept + 1
            animation_list(kept) = entity
            ! Mit Mischprogramm ruht der Grundablauf (rückt nicht vor und meldet nichts).
            if (mix_used > 0) then
                if (mix_slot(entity) > 0) cycle
            end if
            ! Der Ablauf, aus dem übergeblendet wird, läuft so lange mit.
            if (animation_from(entity) /= 0 .or. animation_fade(entity) < animation_fade_length(entity)) then
                animation_fade(entity) = animation_fade(entity) + dt
                if (animation_fade(entity) >= animation_fade_length(entity)) then
                    animation_from(entity) = 0
                    if (animation_clip(entity) == 0) then
                        kept = kept - 1
                        animation_listed(entity) = .false.
                    end if
                else
                    animation_from_time(entity) = advanced(animation_from_time(entity), animation_from_duration(entity), &
                                                           animation_from_loop(entity))
                end if
            end if
            if (animation_clip(entity) == 0) cycle
            boundary = clip_boundary(entity)
            if (boundary >= 0.0_c_float) then
                ! Nur der neue Weg: Ein letztes Teilstück bis zur Grenze, Ereignisse einschließlich des Endpunkts.
                ! Auch Bilder ohne Skriptschritt dürfen nicht über die Grenze laufen.
                amount = min(max(dt * animation_speed(entity), 0.0_c_float), &
                             max(boundary - animation_time(entity), 0.0_c_float))
                shown => model_files%loaded_model(scene_entities%model_of(entity + 1))
                if (allocated(shown%skeleton)) then
                    if (animation_clip(entity) <= size(shown%skeleton%clips)) &
                        call note_events(entity, shown%skeleton%clips(animation_clip(entity)), &
                                         animation_time(entity), amount, .false., stop_time=boundary)
                end if
                animation_time(entity) = min(animation_time(entity) + amount, boundary)
            else
                ! Ereignisse des laufenden Ablaufs; der, aus dem übergeblendet wird, meldet keine mehr.
                shown => model_files%loaded_model(scene_entities%model_of(entity + 1))
                if (allocated(shown%skeleton)) then
                    if (animation_clip(entity) <= size(shown%skeleton%clips)) &
                        call note_events(entity, shown%skeleton%clips(animation_clip(entity)), animation_time(entity), &
                                         dt * animation_speed(entity), animation_loop(entity))
                end if
                animation_time(entity) = advanced(animation_time(entity), animation_duration(entity), animation_loop(entity))
            end if
        end do
        animation_count = kept

    contains

        ! Spieler und Rampen der Mischprogramme; ihre Ereignisse in der Folge der Programme.
        subroutine advance_programs()
            integer :: job, owner

            call advance_mix(dt)
            do job = 1, mix_event_count
                owner = mix_event_entity(job)
                if (.not. scene_entities%is_alive(owner)) cycle
                shown => model_files%loaded_model(scene_entities%model_of(owner + 1))
                if (.not. allocated(shown%skeleton)) cycle
                if (mix_event_clip(job) > size(shown%skeleton%clips)) cycle
                call note_events(owner, shown%skeleton%clips(mix_event_clip(job)), mix_event_start(job), &
                                 mix_event_amount(job), mix_event_loop(job))
            end do
        end subroutine advance_programs


        ! Der Zeitpunkt im Ablauf nach diesem Frame: am Ende von vorn oder stehen bleiben.
        function advanced(now, duration, loop) result(time)
            real(c_float), intent(in) :: now, duration
            logical, intent(in) :: loop
            real(c_float) :: time

            time = now + dt * animation_speed(entity)
            if (duration <= 0.0_c_float) then
                time = 0.0_c_float
            else if (loop) then
                time = modulo(time, duration)
            else
                time = min(max(time, 0.0_c_float), duration)
            end if
        end function advanced

    end subroutine engine_advance_animations

    ! Einmal pro Frame nach dem Skript: Stimmen, die einer Entity folgen, übernehmen deren Ort; dann wird der Klang
    ! aus Sicht der Kamera gemischt. fixed_step, hold und advance: siehe audio_update.
    subroutine engine_update_audio(dt, fixed_step, hold, advance)
        real(c_float), intent(in) :: dt
        logical, intent(in) :: fixed_step
        logical, intent(in), optional :: hold, advance

        type(listener_view) :: listener
        real(c_float) :: forward(3), right(3), above(3)
        integer :: slot

        do slot = 1, MAX_VOICES
            associate (this => voices%voices(slot))
                if (this%sound == 0 .or. this%follow < 0) cycle
                if (scene_entities%resolve(this%follow) >= 0) then
                    this%position = scene_entities%position_of(scene_entities%resolve(this%follow))
                else
                    ! Die Entity gibt es nicht mehr: Ein einmaliger Klang klingt an ihrem letzten Ort aus, eine
                    ! Schleife endet (sie liefe sonst für immer).
                    this%follow = -1
                    if (this%loop) this%stopping = .true.
                end if
            end associate
        end do

        listener%position = view_camera%eye
        if (view_camera%ortho .and. .not. viewport_active(1)) listener%position(3) = 0.0_c_float
        forward = view_camera%target - view_camera%eye
        if (any(view_camera%up /= 0.0_c_float)) then
            ! Gesetzter Oben-Vektor, auch bei Blick entlang der Weltsenkrechten. Dieselbe Basis wie das Bild.
            call hinted_axes(normalize(forward), view_camera%up, right, above)
            if (view_camera%roll /= 0.0_c_float) call roll_axes(view_camera%roll, right, above)
            if (norm2(right) > 1.0e-6_c_float) listener%right = normalize(right)
        else
            right = cross(forward, [0.0_c_float, 1.0_c_float, 0.0_c_float])
            ! Blickt die Kamera senkrecht nach oben oder unten, gibt es kein Rechts; dann bleibt es bei +x.
            if (norm2(right) > 1.0e-6_c_float) then
                listener%right = normalize(right)
                ! Geneigte Kamera: Rechts des Hörers neigt sich mit.
                if (view_camera%roll /= 0.0_c_float) then
                    above = cross(listener%right, normalize(forward))
                    call roll_axes(view_camera%roll, listener%right, above)
                end if
            end if
        end if
        call audio_update(dt, fixed_step, listener, hold, advance)
    end subroutine engine_update_audio

    ! Breite der Zeichenfläche aus dem Seitenverhältnis des Fensters. Vor dem Start des Skripts, damit schon init
    ! sie kennt; danach setzt engine_take_input sie vor jedem Schritt neu.
    ! Höhe des Fensters in Bildpunkten vor dem ersten Skript: Sonst rechnete die Oberfläche in dp beim Start mit
    ! der Vorgabe 720, bis der erste Eingabeschritt die echten Maße setzt. Der erste Schritt (engine_take_input) führt
    ! den Wert weiter.
    subroutine engine_set_window_pixels(pixels)
        integer(c_int), intent(in) :: pixels
        if (pixels > 0) window_pixels = real(pixels, c_float)
    end subroutine

    subroutine engine_set_canvas(aspect)
        real(c_float), intent(in) :: aspect

        canvas_width = CANVAS_HEIGHT * aspect
    end subroutine engine_set_canvas

    ! Die Maße der Oberfläche aus dem Stand der Eingabe dieses Bildes. Das Hauptprogramm ruft sie nach dem
    ! Abarbeiten der Fensterereignisse in jedem Bild, auch wenn kein Schritt der Spiellogik läuft; ein Ziehen am
    ! Fensterrand kommt so im selben Bild an. engine_take_input ruft sie ebenfalls (dort ist sie schon gesetzt).
    subroutine engine_surface_size(input)
        type(input_state), intent(in) :: input

        if (input%window_size(2) > 0.0_c_float) then
            canvas_width = CANVAS_HEIGHT * input%window_size(1) / input%window_size(2)
            window_pixels = input%window_size(2)
        end if
        display_scale = input%display_scale
        if (input%scale_changed) scale_changed = .true.
        ! Eigene Fensterleiste: Die Zonen stehen in dp, SDL fragt in Punkten des Fensters (Bildpunkte durch Pixeldichte).
        if (input%mouse_density > 0.0_c_float) call frame_set_scale(display_scale * ui_scale / input%mouse_density)
    end subroutine engine_surface_size

    ! Vor jedem Schritt der Spiellogik: übernimmt Maus und Gamepad und verbraucht, was sich angesammelt hat.
    subroutine engine_take_input(input)
        type(input_state), intent(inout) :: input

        real(c_float) :: wheel_x

        mouse_now = input%mouse_down .or. input%mouse_went_down
        ! Der Ort der Maus zusätzlich in Einheiten der Zeichenfläche (720 hoch), für Menüs.
        mouse_values = [input%mouse_motion, input%mouse_position, input%wheel, &
                        input%mouse_position * CANVAS_HEIGHT / input%window_size(2)]
        ! Maße der Oberfläche und Bildschirmskalierung (dieselbe Stelle wie im Hauptprogramm je Bild).
        call engine_surface_size(input)
        call hud%set_ui_metrics(ui_units, display_scale * ui_scale)
        ! Der eigene Mauszeiger wächst mit dem Fenster.
        call follow_cursor()
        pad_present = input%pad_connected
        pad_now = input%pad_down .or. input%pad_went_down
        pad_stick = input%pad_axis
        ! Wiederholungen der gehaltenen Tasten, einmal je Schritt.
        keys_repeat = input%key_repeat
        input%key_repeat = .false.
        input%mouse_went_down = .false.
        input%pad_went_down = .false.
        input%mouse_motion = 0.0_c_float
        input%wheel = 0.0_c_float
        ! Was ein Drehbuch für diesen Schritt vorgetäuscht hat (press_input), kommt darüber.
        call input_step_begin()
        wheel_x = input%wheel_x + control_wheel_x_take()
        call step_ui_pointer(wheel_x, input%mouse_clicks)
        ! Was der Griff unter dem Zeiger hält, verbraucht die Maus und hat Vorrang vor der Szene.
        call gizmo_step()
        input%wheel_x = 0.0_c_float
        input%mouse_clicks = 0
    end subroutine engine_take_input

    ! Bilder ohne Simulationsschritt (hohe Bildrate, Pause, Zeitlupe). Im festen Weg nichts: Welche Plätze Modelle
    ! bekommen, hängt dort allein an den Schritten. Im Uhrweg, sobald set-preload-frame-budget eine Dauer setzt:
    ! Gerade dann fällt das Fertigstellen in Schritten mit viel Skriptarbeit weg, und Bilder ohne Schritt sind der
    ! Ausweg. Deren Dauer begrenzt dieselbe Einstellung (kein Schritt hat davon etwas verbraucht).
    subroutine engine_finish_preloads_without_step()
        if (fixed_steps) return
        if (preload_frame_budget_ms > 0.0_c_float) &
            call finish_preloads(min(PRELOAD_BUDGET, real(preload_frame_budget_ms) / 1000.0))
    end subroutine engine_finish_preloads_without_step

    ! Am Ende jedes Frames nach dem Skript aufrufen: merkt sich den Stand der Tasten für den nächsten Frame.
    subroutine engine_end_frame()
        integer :: orphan_count, i
        integer(int64) :: preload_now
        real(real64) :: remaining_seconds
        real :: preload_seconds

        ! Was das Laden im Hintergrund fertig gelesen hat, wird hochgeladen; die Zeit dafür ist begrenzt, damit die
        ! Bilder weiterlaufen.
        preload_seconds=PRELOAD_BUDGET
        if (preload_step_timed .and. preload_frame_budget_ms > 0.0_c_float) then
            call system_clock(preload_now)
            remaining_seconds=real(preload_frame_budget_ms,real64)/1000.0_real64 &
                - real(preload_now-preload_step_started,real64)/real(preload_clock_rate,real64)
            preload_seconds=real(max(0.0_real64,min(real(PRELOAD_BUDGET,real64),remaining_seconds)))
        end if
        preload_step_timed=.false.
        call finish_preloads(preload_seconds)
        ! Was beim Laden im Speicher gehalten wurde (große Szenendateien), wird wieder frei, wenn eine Weile nichts
        ! mehr daraus gelesen wurde. Solange noch im Hintergrund geladen wird, bleibt es: Sonst läse jeder Schritt
        ! die Datei neu. Die Kennzahlen der Dateien bleiben bis zum Neuladen bekannt (files%file_signature): Sie
        ! hier zu verwerfen, ließ jedes Nachladen einer Welt die ganze Datei im Hauptprogramm neu lesen.
        if (prefetch_pending() == 0) then
            call forget_model_files(KEEP_SECONDS)
            call report_scene_parts()
        end if
        ! Ereignisse in Abläufen und die Meldungen der Uhr hat das Skript in diesem Schritt gesehen.
        event_count = 0
        ! Getipptes hat das Skript in diesem Schritt gesehen.
        typed_count = 0
        keys_before = keys_down
        mouse_before = mouse_now
        pad_before = pad_now
        call input_step_end()
        ! Angehängte Entities folgen ihren Eltern; verwaiste verschwinden mit ihnen. Was an einem Knoten hängt,
        ! bekommt vorher dessen Lage.
        call follow_limbs()
        call follow_nodes()
        ! Was der Kamera folgt (attach_camera), steht an ihrer Lage dieses Schritts; vor dem Nachführen, damit
        ! Angehängtes mitgeht.
        call follow_camera()
        call scene_entities%update_attached(orphans, orphan_count)
        do i = 1, orphan_count
            call api_despawn(int(scene_entities%handle_of(orphans(i)), c_int))
        end do
        ! Geführte Ketten, deren Entity oder Ziel dabei ohne Abmelden verschwand.
        call tidy_reaches()
        ! Erst nach dem Nachführen der Modell-Entities: eine Helmkamera hinkt ihrer Kapsel keinen Schritt nach.
        if (view_following) call views_follow()
        call runtime_limits_close()
    end subroutine engine_end_frame

    ! Liest alle Modell- und Szenendateien neu, deren Inhalt sich seit dem Laden geändert hat. Modelle werden an Ort
    ! und Stelle ersetzt; bei Szenen steigt die Fassung, an der Skripte erkennen, dass sie neu aufzustellen sind.
    ! Liefert, wie viele Dateien betroffen waren.
    function engine_reload_assets() result(changed)
        integer :: changed

        type(scene_description) :: loaded
        character(len=:), allocatable :: error
        integer(int64) :: signature
        integer :: i

        if (.not. model_files%round_active) then
            call forget_model_files()
            call forget_file_signature()
        end if
        call model_files%reload_changed(texture_files, changed)
        if (changed > 0) call renew_model_details()
        do i = 1, scene_count
            signature = file_signature(scene_origins(i)%path)
            if (signature == scene_origins(i)%signature) cycle
            scene_origins(i)%signature = signature
            if (load_scene(scene_origins(i)%path, loaded, error)) then
                scenes(i) = loaded
                scene_origins(i)%version = scene_origins(i)%version + 1
                changed = changed + 1
                print '(3a, i0, a)', "Szene neu gelesen: ", scene_origins(i)%path, " (", size(loaded%nodes), " Knoten)"
            else
                print '(4a)', "Szene nicht neu ladbar (", scene_origins(i)%path, "), die alte bleibt: ", error
            end if
        end do
    end function engine_reload_assets

end module engine_frame
