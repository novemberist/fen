! Skript-API: Entities anlegen und entfernen, ihre Arrays, Berührungen, Anhängen.
! Die Prozeduren api_<name> setzen api/script_api.txt um; aufgerufen werden sie über die erzeugten Schnittstellen in
! script_api. Sie dürfen keine Lua-Fehler auslösen und melden Probleme über ihre Rückgabe oder eine Zeile im Terminal.
module api_entities
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: engine_world, only: preload_frame_budget_ms
    use :: project, only: asset_path
    use :: models, only: model
    use :: engine_mix, only: forget_mix
    use :: engine_animation_list, only: unlist_animation, unlist_idle_animation
    use :: engine_poses, only: drop_drives, drop_link, drop_reaches, forget_marks, forget_pose, forget_reaches
    use :: api_report, only: api_step_number
    use :: api_models, only: apply_model_detail, forget_texture_swaps, model_number
    use :: engine_world, only: BILLBOARD_VIEW, billboard_mode, billboards_used, MORPH_FREE, morph_held
    use, intrinsic :: iso_fortran_env, only: int8
    use :: engine_world, only: ENTITY_CAPACITY, MAX_MODELS, animation_clip, animation_fade, animation_fade_length, &
        animation_from, animation_duration, animation_loop, animation_speed, highlight, highlight_used, &
        animation_time, contact_first, contact_second, contacts, model_bounds, model_centers, model_high, model_low, &
        model_far, model_files, physics, scene_entities, texture_files, fixed_steps
    use, intrinsic :: iso_fortran_env, only: int64
    use :: engine_light, only: light_remove_entity
    use :: prefetch, only: prefetch_await, prefetch_cancel, prefetch_cancelled, prefetch_discard, prefetch_oldest, prefetch_pending, prefetch_ready, &
        prefetch_request, prefetch_waiting_image
    use :: engine_particles, only: note_static_change
    use :: api_uv_programs, only: forget_entity_material_clocks, forget_entity_material_params, forget_entity_program_maps
    use :: api_entity_blend, only: forget_entity_blends
    use :: engine_stages, only: stage_entity, stage_follow_parent
    use :: engine_camera_attach, only: camera_attach, camera_detach, forget_camera_attach
    use :: entities, only: MAX_STAGES
    implicit none
    private

    public :: api_attach_camera
    public :: api_attach, api_contact_array, api_contact_count, api_despawn, api_detach, api_entity_array, &
        api_entity_capacity, api_entity_count, api_entity_handles, api_is_alive, api_set_visible, api_set_billboard, api_set_shadow_cast, api_set_shadow_receive, api_set_view_model, api_view_model, api_spawn, &
        api_entity_set_model, api_preload, api_preload_pending, api_preload_discarded, finish_preloads, api_set_preload_frame_budget, api_preload_frame_budget, &
        api_entity_drawn_age, api_set_entity_stage, api_entity_stage, api_set_sky_model, api_sky_model

contains

    ! Ungültige Werte erhalten die bisherige Einstellung vollständig.
    function api_set_preload_frame_budget(milliseconds) result(ok)
        real(c_float), intent(in) :: milliseconds
        logical(c_bool) :: ok

        ok = .false.
        if (.not. ieee_is_finite(milliseconds)) return
        if (milliseconds < 0.0_c_float) return
        preload_frame_budget_ms = milliseconds
        ok = .true.
    end function api_set_preload_frame_budget

    function api_preload_frame_budget() result(milliseconds)
        real(c_float) :: milliseconds

        milliseconds = preload_frame_budget_ms
    end function api_preload_frame_budget

    function api_spawn(model_path) result(id)
        character(len=*), intent(in) :: model_path
        integer(c_int) :: id

        integer :: model_index

        ! Läuft ein Spiel, liegen seine Modelle in dessen Verzeichnis.
        model_index = model_files%index_of(asset_path(model_path), texture_files)
        if (model_index > MAX_MODELS) then
            print '(a, i0, a)', "spawn: zu viele verschiedene Modelle (höchstens ", MAX_MODELS, ")"
            id = -1
            return
        end if
        associate (loaded => model_files%loaded_model(model_index))
            model_bounds(model_index) = loaded%bound
            model_centers(:, model_index) = loaded%center
            model_low(:, model_index) = loaded%low
            model_high(:, model_index) = loaded%high
        end associate
        ! Eine Fernfassung, die für den Pfad gemerkt ist, gilt ab jetzt.
        if (model_far(model_index) == 0) call apply_model_detail(asset_path(model_path), model_index)
        id = int(scene_entities%spawn(model_index), c_int)
        ! Fehlt Platz, weil Plätze ausgemustert sind, meldet der Speicher es gesammelt (eine Zeile am Laufende).
        if (scene_entities%retired_count() == 0) then
            if (id < 0) print '(a, i0, a)', "spawn: kein Platz mehr für Entities (höchstens ", ENTITY_CAPACITY, ")"
        end if
        if (id >= 0) then
            ! Der Platz gehört jetzt einer anderen Entity: Reste, die seinen Vorgänger nennen (ruhende Berührungen,
            ! gemerkter Druck, Träger), gelten nicht mehr (physics%new_occupant).
            call physics%clear(int(id) + 1)
            call physics%new_occupant(int(id) + 1)
            call forget_pose(int(id))
            call forget_marks(int(id))
            call forget_reaches(int(id))
            call forget_mix(int(id))
            call forget_texture_swaps(int(id))
            call forget_entity_material_clocks(int(id))
            call forget_entity_material_params(int(id))
            call forget_entity_program_maps(int(id))
            call forget_entity_blends(int(id))
            billboard_mode(id) = 0_int8
            animation_clip(id) = 0
            if (allocated(morph_held)) morph_held(:, id) = MORPH_FREE
            animation_from(id) = 0
            animation_fade(id) = 0.0_c_float
            animation_fade_length(id) = 0.0_c_float
            animation_time(id) = 0.0_c_float
            animation_speed(id) = 1.0_c_float
            animation_duration(id) = 0.0_c_float
            ! Jede Entity beginnt mit der Vorgabe der Anlage (engine_frame: .true.), wie animation_clip und die übrigen
            ! Werte, die jede Entity hat.
            animation_loop(id) = .true.
            ! Ein wiedervergebener Platz trägt keine Markierung der Auswahl.
            if (allocated(highlight)) then
                if (highlight(id) /= 0) then
                    highlight(id) = 0
                    highlight_used = max(highlight_used - 1, 0)
                end if
            end if
            ! Skripte bekommen die Kennung, nicht den Platz.
            id = int(scene_entities%handle_of(int(id)), c_int)
        end if
    end function api_spawn

    ! Gibt der Entity ein anderes Modell; ihr Ort, ihr Körper und alles andere bleiben. Ein laufender
    ! Bewegungsablauf endet, weil er zum alten Modell gehörte.
    subroutine api_entity_set_model(entity_handle, model_path)
        integer(c_int), intent(in) :: entity_handle
        character(len=*), intent(in) :: model_path

        integer :: entity, model_index

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        model_index = model_number(model_path)
        if (model_index == 0) return
        if (scene_entities%model_of(entity + 1) == model_index) return
        call scene_entities%set_model(entity + 1, model_index)
        ! Ein gehaltener Stand, geführte und ausgeblendete Knoten gehörten zum Gerüst des alten Modells.
        call forget_pose(entity)
        call forget_marks(entity)
        call forget_mix(entity)
        ! Geführte Ketten nannten Knoten des alten Modells, auch die anderer, deren Ziel einer davon war.
        call drop_reaches(entity, .true.)
        ! Getauschte Texturen nannten Teile des alten Modells.
        call forget_texture_swaps(entity)
        call forget_entity_material_params(entity)
        call forget_entity_program_maps(entity)
        call forget_entity_blends(entity)
        animation_clip(entity) = 0
        if (allocated(morph_held)) morph_held(:, entity) = MORPH_FREE
        animation_time(entity) = 0.0_c_float
        animation_duration(entity) = 0.0_c_float
        ! Ein laufendes Überblenden aus dem alten Ablauf läuft zu Ende; sonst verlässt sie die Liste des Schritts.
        call unlist_idle_animation(entity)
    end subroutine api_entity_set_model

    ! Fordert das Modell für das Laden im Hintergrund an; was schon geladen ist, braucht nichts.
    subroutine api_preload(model_path)
        character(len=*), intent(in) :: model_path

        ! Ob der Thread auch die Detailstufen rechnet, steht jetzt fest; er liest nichts aus dem Zustand der Engine.
        call prefetch_request(asset_path(model_path), model_files%wants_lods(asset_path(model_path)))
    end subroutine api_preload

    function api_preload_pending() result(count)
        integer(c_int) :: count

        count = int(prefetch_pending(), c_int)
    end function api_preload_pending

    function api_preload_discarded() result(count)
        integer(c_int) :: count

        count = int(prefetch_cancelled(), c_int)
    end function api_preload_discarded

    ! Stellt im Hintergrund gelesene Modelle fertig (Hochladen von Mesh und Texturen). Einmal je Schritt aufzurufen.
    ! Im Spiel (echte Zeit): was bereitliegt, bis budget Sekunden um sind; mindestens ein Stück, wenn eines
    ! bereitliegt. In festen Schritten (unbeaufsichtigte Läufe, Fotos) dagegen alles, was angefordert ist, in der
    ! Folge der Anforderung, und gewartet wird auf den Thread: Er liest in echter Zeit, die Schritte laufen schneller
    ! oder langsamer als sie. Dürfte die Uhr bestimmen, in welchem Schritt ein Modell fertig wird, hinge an ihr,
    ! ob es vor oder nach denen eines Skripts seinen Platz bekommt (und welchen: Freie Plätze gehen in der Folge
    ! weg, in der sie frei wurden); die Folge der Modelle bestimmt die der Zeichenaufträge, und an ihr hängt das
    ! Bild, wo Flächen gleich tief liegen. So bestimmt die Uhr dort nur, wie lange ein Schritt dauert.
    ! Ein Budget von null oder weniger (die Gesamtdauer aus set-preload-frame-budget ist schon verbraucht) stellt im
    ! Uhrweg genau ein Stück fertig, wenn eines bereitliegt: Mindestfortschritt, sonst bliebe das Fertigstellen bei
    ! jedem Skript über dem Budget ganz aus, bis die Welt synchron liest.
    subroutine finish_preloads(budget)
        real, intent(in) :: budget

        character(len=:), allocatable :: path, key
        integer(int64) :: started, now, rate
        integer :: ignored
        logical :: linear, ignored_flag, cancelled, minimum, piece

        cancelled = .false.
        if (fixed_steps) then
            do while (prefetch_oldest(path))
                if (model_files%abandoned(path)) then
                    call prefetch_cancel(path)
                    cancelled = .true.
                    cycle
                end if
                call prefetch_await(path)
                ! Ohne die Bilder vorab (adopt): Der Bau des Modells holt sie in seiner eigenen Folge ab, gleich ob
                ! der Thread sie entpackt hat; so hängen auch die Plätze der Texturen nicht am Thread.
                ignored = model_number(path)
                call prefetch_discard(path)
            end do
            if (cancelled) call model_files%release_unused_textures(texture_files, ignored)
            return
        end if
        ! Bei ausgeschöpftem Gesamtbudget nur noch der Mindestfortschritt: ein Stück, dann Schluss.
        minimum = budget <= 0.0
        piece = .false.
        call system_clock(started, rate)
        do while (prefetch_oldest(path))
            if (model_files%abandoned(path)) then
                ! Verwerfen kostet kaum etwas und zählt nicht als Stück.
                call prefetch_cancel(path)
                cancelled = .true.
            else
                if (.not. prefetch_ready(path)) exit
                ! In Stücken: erst die Bilder des Modells einzeln (jedes ist ein eigener Auftrag an die Grafikkarte),
                ! dann sein Netz. So hält auch ein Modell mit vielen großen Bildern kein einzelnes Bild lange auf.
                if (prefetch_waiting_image(path, key, linear)) then
                    ignored_flag = texture_files%adopt(key, linear)
                else
                    ignored = model_number(path)
                    call prefetch_discard(path)
                end if
                piece = .true.
            end if
            if (minimum) then
                if (piece) exit
            else
                call system_clock(now)
                if (real(now - started) > budget * real(rate)) exit
            end if
        end do
        if (cancelled) call model_files%release_unused_textures(texture_files, ignored)
    end subroutine finish_preloads

    function api_entity_handles() result(address)
        type(c_ptr) :: address

        address = scene_entities%handles_address()
    end function api_entity_handles

    subroutine api_attach(child, parent)
        integer(c_int), intent(in) :: child, parent

        logical, save :: told = .false.
        integer :: child_entity, parent_entity

        child_entity = scene_entities%resolve(int(child))
        parent_entity = scene_entities%resolve(int(parent))
        if (child_entity < 0 .or. parent_entity < 0 .or. child_entity == parent_entity) return
        ! Ein Kreis wird abgewiesen (wie in Godot und Unity): Hinge child über parent an sich selbst, folgte keines
        ! dem anderen. Alles bleibt, wie es war.
        if (scene_entities%closes_cycle(child_entity, parent_entity)) then
            if (.not. told) print '(a)', "attach: Kreis abgewiesen (das Elternteil hängt schon am Kind); alles bleibt, " &
                // "wie es war (weitere Fälle ohne Meldung)."
            told = .true.
            return
        end if
        call drop_link(int(child))
        call camera_detach(int(child))
        call scene_entities%attach(child_entity, parent_entity)
        ! Ein Kind in der Welt folgt einem Elternteil auf einer Bühne.
        call stage_follow_parent(child_entity)
    end subroutine api_attach

    subroutine api_detach(child)
        integer(c_int), intent(in) :: child

        call drop_link(int(child))
        call camera_detach(int(child))
        call scene_entities%detach(scene_entities%resolve(int(child)))
    end subroutine api_detach

    ! Die Entity folgt der Kamera: x, y, z und die Drehwinkel (Bogenmaß) sind ihre Lage im Raum der Kamera (x
    ! rechts, y oben, Blick -z), ihre Größe bleibt. Löst eine Bindung an eine Entity oder einen Knoten; detach löst
    ! sie. Je Schritt und im Bild ohne Verzug (engine_camera_attach.f90).
    subroutine api_attach_camera(entity_handle, x, y, z, turn_x, turn_y, turn_z)
        integer(c_int), intent(in) :: entity_handle
        real(c_float), intent(in) :: x, y, z, turn_x, turn_y, turn_z

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        call drop_link(int(entity_handle))
        call scene_entities%detach(entity)
        call camera_attach(int(entity_handle), [x, y, z], [turn_x, turn_y, turn_z])
    end subroutine api_attach_camera

    subroutine api_despawn(entity_handle)
        integer(c_int), intent(in) :: entity_handle
        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (scene_entities%is_alive(entity)) call retire_entity(entity)
    end subroutine api_despawn

    ! Der einzige Abräumweg einer Entity (Platz ab 0): api_despawn ruft ihn für die genannte, er selbst für jedes
    ! angehängte Kind, beliebig tief. Jedes forget_* gehört hierher, nicht nach api_despawn, sonst entgeht es den
    ! Kindern. Folge: erst die eigenen Nebentabellen (solange die Kinder noch hängen), dann die Kinder in der Folge, in
    ! der entities%despawn sie nähme (je das erste noch hängende, Enkel vor dem Kind), zuletzt der Platz selbst.
    ! Freiliste und Generationen bleiben so bitgleich.
    recursive subroutine retire_entity(entity)
        integer, intent(in) :: entity

        integer :: cursor, child

        call note_static_change(entity + 1)
        ! Ihr Platz gehört keiner Entity mehr: Was sie als Vorgänger nannte (ruhende Berührungen, gemerkter Druck,
        ! Träger), gilt nicht für den nächsten Bewohner (physics%new_occupant).
        call physics%clear(entity + 1)
        call physics%new_occupant(entity + 1)
        ! Stand sie als feste Geometrie im indirekten Licht, geht sie dort wieder heraus.
        call light_remove_entity(entity)
        ! Knoten, die ihr folgten, bleiben stehen; ihr eigener gehaltener Stand geht mit ihr.
        call drop_drives(entity)
        call forget_camera_attach(entity)
        call forget_marks(entity)
        call forget_mix(entity)
        ! Ihre geführten Ketten gehen mit ihr, und die anderer, deren Ziel sie war, lösen sich.
        call drop_reaches(entity, .false.)
        call forget_texture_swaps(entity)
        call forget_entity_material_clocks(entity)
        call forget_entity_material_params(entity)
        call forget_entity_program_maps(entity)
        call forget_entity_blends(entity)
        ! Ihr Ablauf rückt nicht weiter vor (engine_animation_list).
        call unlist_animation(entity)
        ! Mit der Entity geht ihre Markierung der Auswahl.
        if (allocated(highlight)) then
            if (highlight(entity) /= 0) then
                highlight(entity) = 0
                highlight_used = max(highlight_used - 1, 0)
            end if
        end if
        ! Erst die eigene Bindung lösen (wie entities%despawn als Erstes): Hängt ein Vorfahr in einem Kreis an
        ! ihr, fände sein Abstieg sie sonst wieder als Kind. detach erhält die Folge der übrigen Bindungen.
        call scene_entities%detach(entity)
        do
            cursor = 0
            call scene_entities%next_child(entity + 1, cursor, child)
            if (child == 0) exit
            call retire_entity(child - 1)
        end do
        ! Ohne Kinder nimmt entities%despawn nur noch diesen Platz.
        call scene_entities%despawn(entity)
    end subroutine retire_entity

    ! Zeit in Sekunden seit dem letzten Bild, in dem die Entity nach dem Abschneiden gezeichnet wurde; -1,
    ! solange sie in keinem Bild war oder es sie nicht gibt. Die Zeit der Spiellogik (feste Schritte).
    function api_entity_drawn_age(entity_handle) result(age)
        integer(c_int), intent(in) :: entity_handle
        real(c_float) :: age
        integer :: slot, stamp

        age = -1.0_c_float
        slot = int(scene_entities%resolve(int(entity_handle))) + 1
        if (slot < 1) return
        stamp = scene_entities%drawn_stamp_of(slot)
        if (stamp < 0) return
        age = real(max(api_step_number() - stamp, 0), c_float) / 60.0_c_float
    end function api_entity_drawn_age

    function api_is_alive(entity_handle) result(alive)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        logical(c_bool) :: alive

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        alive = scene_entities%is_alive(int(entity))
    end function api_is_alive

    subroutine api_set_visible(entity_handle, visible)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: entity
        logical(c_bool), intent(in) :: visible

        entity = int(scene_entities%resolve(int(entity_handle)), c_int)
        call scene_entities%set_visible(int(entity), logical(visible))
    end subroutine api_set_visible

    subroutine api_set_shadow_cast(entity_handle, on)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: on

        call scene_entities%set_shadow(scene_entities%resolve(int(entity_handle)), cast=logical(on))
    end subroutine api_set_shadow_cast

    subroutine api_set_shadow_receive(entity_handle, on)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: on

        call scene_entities%set_shadow(scene_entities%resolve(int(entity_handle)), receive=logical(on))
    end subroutine api_set_shadow_receive

    ! Zeichnet die Entity als POV-Modell nach der Szene mit eigener Tiefe (Erste-Person-Hände), oder wieder
    ! gewöhnlich. Ein POV-Modell steht nie hinter einer Wand, wirft keinen Schatten in die Welt und empfängt Schatten
    ! wie jede andere Entity. Vor der Welt steht es nur im Spielbild; eine Nebenansicht zeigt es als gewöhnliche Entity.
    subroutine api_set_view_model(entity_handle, on)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: on

        integer :: entity
        logical, save :: told = .false.

        entity = scene_entities%resolve(int(entity_handle))
        ! Eine Entity auf einer Bühne wird kein POV-Modell.
        if (on .and. scene_entities%stage_of(entity + 1) /= 0) then
            if (.not. told) print '(a)', "set-view-model: Eine Entity auf einer Bühne wird kein POV-Modell; erst " // &
                "zurück in die Welt (weitere Fälle ohne Meldung)."
            told = .true.
            return
        end if
        call scene_entities%set_view_model(entity, logical(on))
    end subroutine api_set_view_model

    ! Zeichnet die Entity als Himmelsmodell (vor der Szene, nur der Drehung der Kamera folgend, ohne
    ! Nebel, Schatten und ferne Schnittebene; engine_sky_models.f90) oder wieder gewöhnlich. Falsch, wenn es die Entity
    ! nicht gibt oder sie auf einer Bühne steht oder ein POV-Modell ist (dann bleibt sie, wie sie war).
    function api_set_sky_model(entity_handle, on) result(done)
        integer(c_int), intent(in) :: entity_handle
        logical(c_bool), intent(in) :: on
        logical(c_bool) :: done

        integer :: entity
        logical, save :: told = .false.

        entity = scene_entities%resolve(int(entity_handle))
        done = logical(scene_entities%set_sky_model(entity, logical(on)), c_bool)
        if (.not. done .and. on .and. scene_entities%is_alive(entity) .and. .not. told) then
            told = .true.
            print '(a)', "set-sky-model: Eine Entity auf einer Bühne oder ein POV-Modell wird kein Himmelsmodell " // &
                "(weitere Fälle ohne Meldung)."
        end if
    end function api_set_sky_model

    ! 1, wenn die Entity ein Himmelsmodell ist, sonst 0; -1, wenn es sie nicht gibt.
    function api_sky_model(entity_handle) result(on)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: on

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        on = -1
        if (scene_entities%is_alive(entity)) on = merge(1, 0, scene_entities%sky_model_of(entity + 1))
    end function api_sky_model

    ! Stellt die Entity auf die Bühne stage (0 die Welt, 1 bis MAX_STAGES eine Bühne); angehängte Kinder auf
    ! derselben Bühne folgen. Falsch, wenn es die Entity nicht gibt, die Nummer nicht passt, sie ein POV-Modell ist
    ! oder die Bühne voll ist (dann bleibt sie, wo sie war).
    function api_set_entity_stage(entity_handle, stage) result(done)
        integer(c_int), intent(in) :: entity_handle, stage
        logical(c_bool) :: done

        integer :: entity

        done = .false.
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        if (stage < 0 .or. stage > MAX_STAGES) then
            print '(a, i0, a, i0, a)', "set-entity-stage: Bühne ", stage, " gibt es nicht (0 bis ", MAX_STAGES, ")."
            return
        end if
        done = logical(stage_entity(entity, int(stage)), c_bool)
    end function api_set_entity_stage

    ! Bühne der Entity (0 die Welt); -1, wenn es sie nicht gibt.
    function api_entity_stage(entity_handle) result(stage)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: stage

        integer :: entity

        stage = -1
        entity = scene_entities%resolve(int(entity_handle))
        if (scene_entities%is_alive(entity)) stage = int(scene_entities%stage_of(entity + 1), c_int)
    end function api_entity_stage

    ! Ob die Entity ein POV-Modell ist (1) oder nicht (0); -1, wenn es sie nicht gibt.
    function api_view_model(entity_handle) result(on)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: on

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        on = -1
        if (scene_entities%is_alive(entity)) on = merge(1, 0, scene_entities%view_model_of(entity + 1))
    end function api_view_model

    ! Lässt die Entity sich im Bild der Kamera zudrehen: mode 0 nicht, 1 nur um die Hochachse, 2 ganz zum Auge,
    ! 3 parallel zur Bildebene (Achsen der Kamera).
    subroutine api_set_billboard(entity_handle, mode)
        integer(c_int), intent(in) :: entity_handle, mode

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        billboard_mode(entity) = int(min(max(mode, 0_c_int), int(BILLBOARD_VIEW, c_int)), int8)
        if (mode > 0) billboards_used = .true.
    end subroutine api_set_billboard

    function api_contact_count() result(count)
        integer(c_int) :: count

        count = int(contacts, c_int)
    end function api_contact_count

    function api_contact_array(which) result(address)
        integer(c_int), intent(in) :: which
        type(c_ptr) :: address

        select case (which)
        case (0); address = c_loc(contact_first)
        case (1); address = c_loc(contact_second)
        case default; address = c_null_ptr
        end select
    end function api_contact_array

    function api_entity_count() result(count)
        integer(c_int) :: count

        count = int(scene_entities%count(), c_int)
    end function api_entity_count

    function api_entity_capacity() result(capacity)
        integer(c_int) :: capacity

        capacity = int(scene_entities%capacity(), c_int)
    end function api_entity_capacity

    function api_entity_array(component) result(address)
        integer(c_int), intent(in) :: component
        type(c_ptr) :: address

        address = scene_entities%array_address(int(component))
    end function api_entity_array

end module api_entities
