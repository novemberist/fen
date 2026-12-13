! Indirektes Licht zur Laufzeit: hält die Voxel der festen Geometrie und beleuchtet in jedem Bild einen Teil der
! Messpunkte um die Kamera neu, auf der Grafikkarte (light_compute). Das Ergebnis steht in derselben Textur wie
! vorberechnetes Licht; der Szenen-Shader merkt keinen Unterschied.
module engine_light
    use, intrinsic :: iso_c_binding, only: c_double, c_float, c_int16_t
    use :: engine_world, only: dynamic_light, light_buried, light_card, light_grid, light_on_card, light_voxels, lights, &
        model_files, relight_budget, relight_cursor, relight_far_cursor, relight_round, scene_entities, texture_files, view_camera, &
        ENTITY_CAPACITY, light_static, light_window_on, light_window_step, model_bounds, model_centers
    use :: engine_world, only: MAX_LIGHTS, light_used, light_on, light_range, light_color, &
        light_position, light_direction, light_cone
    use :: light_field, only: MAX_RELIGHT_LAMPS, pick_lamps, voxel_field, stamp_state
    use :: light_cells, only: light_flags, light_tube_ends, light_stage_of
    use :: light_compute, only: relight_pace
    use :: light_field, only: sky_light, sky_radiance, pack_surface
    use :: light_sun, only: sun_scene, sun_layer
    use :: ray_scene, only: traced_scene
    use :: pick_geometry, only: ray_box
    use :: math3d, only: normalize
    use :: parallel, only: chunk_count, chunk_range, thread_count
    use :: probe_depth, only: DEPTH_TEXELS, depth_directions, voxel_depth
    implicit none
    private

    public :: engine_relight, light_prepare_voxels, light_add_entity, open_sky_light, current_sky
    public :: light_set_window, light_remove_entity, light_forget_static
    public :: light_set_depth, light_settle_field

    ! Voxel je Abstand der Messpunkte: Feiner sehen die Strahlen mehr, kosten aber Speicher und Schritte.
    integer, parameter :: VOXELS_PER_PROBE = 4
    integer, parameter :: MAX_VOXELS = 16000000
    ! So viele Messpunkte weit um die Kamera (waagerecht) wird neu beleuchtet; in der Höhe das ganze Gitter.
    integer, parameter :: REACH = 12
    ! Was die Grafikkarte sieht, gleitet in jedem Bild um diesen Anteil auf den gerechneten Wert zu: Eine neue
    ! Runde lässt das Licht nicht springen.
    real(c_float), parameter :: EASE = 0.12_c_float
    ! Jeder so vielte Messpunkt des Budgets geht an das ganze Gitter statt an den Bereich um die Kamera.
    integer, parameter :: FAR_SHARE = 4
    ! Bis zu so vielen Messpunkten gilt ein Gitter als klein.
    integer, parameter :: SMALL_GRID = 16384
    ! Die Grafikkarte rechnet je Bild das So-viel-Fache an Messpunkten, und jeden mit allen seinen Strahlensätzen:
    ! Bei der Vorgabe von 256 sind das 4096 Messpunkte und gut eine halbe Million Strahlen.
    integer, parameter :: CARD_FACTOR = 16
    ! Steckende Messpunkte schicken auf der Grafikkarte nur jedes so vielte Mal Strahlen los.
    integer, parameter :: BURIED_FACTOR = 16
    ! Tiefenfeld: mindestens so viele offene Messpunkte je Bild (Budget nach Zustand); unter so vielen je Thread lohnt
    ! das Verteilen nicht.
    integer, parameter :: DEPTH_DEFAULT_BUDGET = 32
    integer, parameter :: DEPTH_PROBES_PER_THREAD = 4
    ! Budget nach Zustand statt nach der Uhr. Je Bild werden höchstens so viele offene Messpunkte gerechnet, dass ein
    ! gerücktes Feld in rund 120 Bildern (2 s bei 60 Bildern/s) fertig ist: max(DEPTH_DEFAULT_BUDGET, offen /
    ! DEPTH_INFLOW_IMAGES), mindestens aber ein ausdrücklich genanntes set-light-depth-Budget. Das hängt nur an Zählern,
    ! nie an der Uhr: 1 gegen 4 Threads bleibt bytegleich.
    integer, parameter :: DEPTH_INFLOW_IMAGES = 120
    ! Ein Sprung der Kamera über die halbe Fensterbreite: Dann steht das ganze Feld an (wie das erste beim Laden).
    logical, save :: depth_jump = .false.

    ! Sonnensicht der Voxel (light_sun.f90), verteilt nach Arbeit: Die Voxel sind in Stücke geteilt (SUN_BLOCK ×
    ! SUN_BLOCK Voxel einer Schicht); jedes Bild rechnet die nächsten gewünschten Stücke in fester Folge, bis ihre
    ! geschätzten Kosten SUN_BUDGET erreichen (Kosten aus Zählern, nicht aus der Uhr: 1 gegen 4 Threads bleibt
    ! bytegleich). Die Ergebnisse warten in sun_staged; übernommen wird ein Satz erst, wenn kein Stück mehr offen ist,
    ! dann alle auf einmal. Ein neuer Satz über alle Stücke beginnt, wenn die Sonne seit dem letzten um mehr als rund 3°
    ! gewandert ist (dieselbe Schwelle wie für die Rundensätze); geänderte feste Geometrie verlangt nur die Stücke, auf
    ! die sie Schatten werfen oder in denen sie liegt (mark_sun_change), ein gerücktes Fenster nur die neuen Streifen.
    ! Ein laufender Satz wird nie abgebrochen.
    integer, parameter :: SUN_BLOCK = 8
    ! Kosten je Bild: Stellen + SUN_TRIANGLE_COST je Dreieck + SUN_RAY_COST je Schattenstrahl (Verhältnis gemessen an
    ! Sponza); 200.000 sind auf dem Messrechner rund 1,4 ms mit 6 Threads.
    integer, parameter :: SUN_BUDGET = 200000
    integer, parameter :: SUN_TRIANGLE_COST = 8, SUN_RAY_COST = 12
    ! Ein Stück, das noch nie gerechnet wurde, schätzt sich nach seinen belegten Voxeln (vorsichtig: dichte Verzierungen
    ! erreichen gut hundert Stellen je Voxel); jedes geprüfte Stück kostet mindestens SUN_UNIT_BASE.
    integer, parameter :: SUN_GUESS = 160, SUN_UNIT_BASE = 64
    ! Bäume der Modelle: so viele Schritte je Bild (ray_scene build_step; Eintragen zählt SHAPE_ADD_COST je Dreieck).
    integer, parameter :: SHAPE_BUDGET = 120000, SHAPE_ADD_COST = 4
    real(c_float), parameter :: SUN_TURN = 0.9986_c_float
    type :: shape_key
        integer :: generation = 0
        integer :: triangles = -1
        ! Summe aller Koordinaten der Kollisionspunkte: Neu geladen oder im Editor verschoben hat ein Modell auf
        ! demselben Platz mit demselben Pfad und gleich vielen Dreiecken andere Punkte.
        real(c_double) :: points_sum = 0.0_c_double
        ! Bau in Teilen: 0 steht (oder keiner), 1 Teile eintragen (ab part, Dreieck added), 2 Baum bauen.
        integer :: stage = 0, part = 1, added = 0
        ! Runde von prepare_sun_shapes, in der der Schlüssel zuletzt geprüft wurde (einmal je Modell und Runde).
        integer :: checked = -1
    end type shape_key
    ! Vorgestempelte Streifen: vier Vorlagen für die nächsten möglichen Rücken (x±, z±), in Weltzellen verankert und um
    ! einen Schritt über die Enden verlängert (damit die Ecke eines diagonalen Rückens und ein Rücken kurz nach dem
    ! anderen abgedeckt sind). Gebaut werden sie über die Bilder bis zum nächsten Rücken, budgetiert nach besuchten
    ! Abtastpunkten und geprüften Dreiecken (nie nach der Uhr); im Bild des Rückens wird der fertige Streifen kopiert.
    ! Ist eine Vorlage nicht fertig oder passt der Schritt nicht, wird der Streifen direkt gestempelt (Zähler „ohne
    ! Vorlage“).
    integer, parameter :: STRIP_POINTS_BUDGET = 30000
    type :: strip_template
        logical :: valid = .false.
        logical :: building = .false.
        integer :: axis = 0, direction = 0
        integer :: low(3) = 0, high(3) = 0
        integer :: slot = 1, part = 1
        type(stamp_state) :: state
        ! Raster, in dem die Vorlage rechnet (der Ursprung des Hauptfelds beim Planen), und ihr Versatz dorthin.
        real(c_float) :: reference(3) = 0.0_c_float
        integer :: offset(3) = 0
        ! Versatz des Fensters in Voxeln seit dem Planen (low/high stehen im Raster des Planens).
        integer :: moved(3) = 0
        type(voxel_field) :: field
    end type strip_template
    type(strip_template), save :: strips(4)
    ! Ob das laufende Bild gerückt hat (dann bauen die Vorlagen nicht mit).
    logical, save :: window_shifted = .false.
    type(sun_scene), save :: sun_view
    type(shape_key), allocatable, save :: shape_keys(:)
    ! Je Stück (Block x, Block y, Schicht): gewünscht, und was es zuletzt gekostet hat (-1 unbekannt).
    logical, allocatable, save :: sun_wanted(:, :, :)
    integer, allocatable, save :: sun_cost(:, :, :)
    integer, save :: sun_wanted_count = 0, sun_cursor = 0, sun_round = 0
    ! Je Voxel die gerechnete, noch nicht übernommene Sonnensicht (pack_surface; 0 nichts) und ihr Quader.
    integer(c_int16_t), allocatable, save :: sun_staged(:, :, :)
    integer, save :: staged_low(3) = 1, staged_high(3) = 0
    ! Die Lagen (sun_view) gelten nicht mehr: feste Geometrie kam hinzu oder ging.
    logical, save :: sun_stale = .true.
    ! Richtung, mit der die gewünschten Stücke rechnen, und die des zuletzt übernommenen Satzes.
    real(c_float), save :: sun_pass_direction(3) = 0.0_c_float, sun_done_direction(3) = 0.0_c_float

    logical, public, save :: dynamic_lamps = .false.
    integer, public, save :: dynamic_lamp_limit = 16

    ! Tiefenfeld zur Laufzeit: an oder aus, Messpunkte je Bild, und wo der Umlauf steht. Es hängt nur an den Voxeln und
    ! wird auch dann auf der CPU gerechnet, wenn die Karte das Licht rechnet: So sind beide Wege gleich.
    logical, save :: measure_depth = .false.
    integer, save :: depth_budget = DEPTH_DEFAULT_BUDGET
    ! Ob schon gemeldet ist, dass die Grafikkarte dieses Gitter nicht rechnen kann (einmal je Lauf).
    logical, save :: card_refused_told = .false.


contains


    ! Feste Auswahl nach Nähe: wirksamer Abstand = max(0, Abstand von der Mitte des Gitters zum Lampenort - Reichweite),
    ! die kleinsten zuerst, bei Gleichstand die kleinere Platznummer. Einmal je Bild, vor allen Threads und Runden; die
    ! gewählten Lampen stehen danach in der Reihenfolge ihrer Platznummer.
    subroutine collect_dynamic_lamps(sky)
        type(sky_light), intent(inout) :: sky
        real(c_float) :: middle(3)
        logical :: chosen(MAX_LIGHTS), eligible(MAX_LIGHTS), tube(MAX_LIGHTS)
        real(c_float) :: tube_end(3, MAX_LIGHTS), start(3), finish(3), origin(3, MAX_LIGHTS)
        logical :: is_tube
        integer :: lamp, entry

        sky%lamp_count = 0
        if (.not. dynamic_lamps) return
        middle = light_grid%origin + light_grid%spacing * real(light_grid%counts - 1, c_float) * 0.5_c_float
        do lamp = 1, MAX_LIGHTS
            ! Lichter einer Bühne leuchten nicht in der Welt.
            eligible(lamp) = light_used(lamp) .and. light_on(lamp) .and. light_stage_of(lamp) == 0
            ! Eine Röhre reicht mit ihrer Strecke in den Bereich, auch wenn ihr Ort weit weg liegt.
            call light_tube_ends(lamp, start, finish, is_tube)
            tube(lamp) = is_tube
            tube_end(:, lamp) = finish
            ! Der Ort einer Röhre ist der Anfang ihrer Strecke (light_position setzt das Skript für sich).
            origin(:, lamp) = light_position(:, lamp)
            if (is_tube) origin(:, lamp) = start
            if (.not. eligible(lamp)) cycle
            eligible(lamp) = light_range(lamp) > 0 .and. any(light_color(:, lamp) > 0)
        end do
        chosen = pick_lamps(origin, light_range, eligible, middle, min(dynamic_lamp_limit, MAX_RELIGHT_LAMPS), &
                            tube, tube_end)
        do lamp = 1, MAX_LIGHTS
            if (.not. chosen(lamp)) cycle
            entry = sky%lamp_count + 1
            ! Bei einer Röhre ist der Anfang ihrer Strecke der Ort der Lampe (nicht light_position).
            call light_tube_ends(lamp, start, finish, is_tube)
            if (is_tube) then
                sky%lamps(1:3, 1, entry) = start
                sky%lamps(4, 1, entry) = light_range(lamp)
            else
                sky%lamps(:, 1, entry) = [light_position(:, lamp), light_range(lamp)]
            end if
            sky%lamps(:, 2, entry) = [light_color(:, lamp), light_cone(1, lamp)]
            sky%lamps(:, 3, entry) = [light_direction(:, lamp), light_cone(2, lamp)]
            ! Einzeln statt als Feldkonstruktor: kein Zwischenspeicher in der je Bild laufenden Schleife.
            sky%lamps(1, 4, entry) = light_flags(lamp)
            ! Bei einer Röhre steht ihr Ende in den freien Plätzen (Anfang ist der Ort); Flag-Bit 8 sagt es.
            sky%lamps(2, 4, entry) = tube_end(1, lamp)
            sky%lamps(3, 4, entry) = tube_end(2, lamp)
            sky%lamps(4, 4, entry) = tube_end(3, lamp)
            sky%lamp_count = entry
        end do
    end subroutine collect_dynamic_lamps

    ! Legt die Voxel über dem neuen Gitter an und trägt die noch lebende feste Geometrie erneut ein.
    subroutine light_prepare_voxels()
        real(c_float) :: low(3), high(3), size
        integer :: slot

        if (.not. light_grid%loaded) then
            light_voxels%ready = .false.
            return
        end if
        low = light_grid%origin - 0.5_c_float * light_grid%spacing
        high = light_grid%origin + (real(light_grid%counts, c_float) - 0.5_c_float) * light_grid%spacing
        size = minval(light_grid%spacing) / real(VOXELS_PER_PROBE, c_float)
        ! Sehr große Gitter bekommen gröbere Voxel, damit der Speicher in Grenzen bleibt (8 Bytes je Voxel; die
        ! Gegenfläche zweiseitiger Voxel steht spärlich daneben).
        do while (product(real(ceiling((high - low) / size), c_float)) > real(MAX_VOXELS, c_float))
            size = 2.0_c_float * size
        end do
        if (size > 1.01_c_float * minval(light_grid%spacing) / real(VOXELS_PER_PROBE, c_float)) then
            print '(a, f0.2, a)', "Indirektes Licht: Das Gitter ist sehr groß; die Voxel sind auf ", size, " vergröbert."
        end if
        call light_voxels%init(low, high, size)
        call strip_forget()
        call reset_sun_units()
        sun_stale = .true.
        sun_pass_direction = 0.0_c_float
        sun_done_direction = 0.0_c_float
        call light_card%forget()
        ! Ein neues Gitter ist kein Fenster, bis light_set_window es dazu macht.
        light_window_on = .false.
        relight_cursor = 0
        relight_far_cursor = 0
        depth_jump = .false.
        if (allocated(light_buried)) deallocate (light_buried)
        allocate (light_buried(light_grid%counts(1), light_grid%counts(2), light_grid%counts(3)))
        light_buried = .false.
        if (allocated(light_static)) then
            do slot = 1, scene_entities%slot_count()
                if (light_static(slot)) call stamp_entity(slot - 1, .true.)
            end do
        end if
    end subroutine light_prepare_voxels

    ! Trägt das Modell der Entity (Nummer ab 0), so wie sie gerade steht, als feste Geometrie in die Voxel ein und
    ! merkt sie sich dafür (light_static). Ohne Gitter, bei bewegten oder nicht ladbaren Modellen geschieht nichts.
    subroutine light_add_entity(entity)
        integer, intent(in) :: entity

        if (.not. light_voxels%ready) return
        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        if (.not. allocated(light_static)) then
            allocate (light_static(ENTITY_CAPACITY))
            light_static = .false.
        end if
        ! Zweimal eingetragen zählte doppelt und ginge beim Entfernen nur halb wieder heraus.
        if (light_static(entity + 1)) return
        call stamp_entity(entity, .true.)
        light_static(entity + 1) = .true.
    end subroutine light_add_entity

    ! Die Entity (Nummer ab 0) verschwindet gleich: Stand sie als feste Geometrie in den Voxeln, geht sie mit
    ! derselben Lage wieder heraus (ein abgeräumtes Haus wirft sonst weiter Schatten ins indirekte Licht).
    subroutine light_remove_entity(entity)
        integer, intent(in) :: entity

        if (.not. allocated(light_static)) return
        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        if (.not. light_static(entity + 1)) return
        light_static(entity + 1) = .false.
        if (light_voxels%ready) call stamp_entity(entity, .false.)
    end subroutine light_remove_entity

    ! Vergisst beim Leeren der Welt, wer in den Voxeln steht.
    subroutine light_forget_static()
        if (allocated(light_static)) light_static = .false.
        ! Die Lagen der Sonnensicht gelten nicht mehr.
        sun_stale = .true.
    end subroutine light_forget_static

    ! Trägt die Dreiecke der Entity ein (adding) oder aus, im ganzen Gitter oder nur im Teilgitter von low bis high.
    subroutine stamp_entity(entity, adding, low, high)
        integer, intent(in) :: entity
        logical, intent(in) :: adding
        integer, intent(in), optional :: low(3), high(3)

        real(c_float) :: centre(4)
        integer :: model_index

        ! Nachtragen in einen neuen Streifen ändert nichts für die, die schon gerechnet sind (shift_depth nimmt die am
        ! Rand).
        if (allocated(light_grid%depth_pending) .and. .not. present(low)) then
            model_index = scene_entities%model_of(entity + 1)
            if (model_index >= 1) then
                centre = matmul(scene_entities%matrix_of(entity), [model_centers(:, model_index), 1.0_c_float])
                call light_grid%touch_depth(centre(1:3), model_bounds(model_index) * scene_entities%reach_of(entity))
            end if
        end if
        call stamp_entity_into(light_voxels, entity, adding, low, high)
        ! Die Sonnensicht folgt der Geometrie: Stücke, auf die sie Schatten wirft oder in denen sie liegt. Ein neuer
        ! Streifen des Fensters (low, high) ist keine neue Geometrie, nur ein Stück Welt, das hereinrückt.
        if (.not. present(low)) then
            call mark_sun_change(entity)
            call strip_touch(entity)
        end if
    end subroutine stamp_entity

    ! Wie stamp_entity, aber in ein beliebiges Feld (eine Vorlage) und fortsetzbar: state ist die Stelle im Teil part,
    ! budget die besuchten Abtastpunkte dieses Aufrufs (spent meldet sie), done sagt, ob die Entity fertig ist. Die
    ! Folge Platz der Entity, Teil, Dreieck ist dieselbe wie beim Eintragen im Bild; darum ist eine Vorlage bytegleich,
    ! gleich ob sie in Stücken oder in einem Zug gefüllt wird.
    subroutine stamp_entity_into(field, entity, adding, low, high, state, part, budget, spent, done, reference, offset)
        class(voxel_field), intent(inout) :: field
        integer, intent(in) :: entity
        logical, intent(in) :: adding
        integer, intent(in), optional :: low(3), high(3)
        type(stamp_state), intent(inout), optional :: state
        integer, intent(inout), optional :: part
        integer, intent(in), optional :: budget
        integer, intent(out), optional :: spent
        logical, intent(out), optional :: done
        real(c_float), intent(in), optional :: reference(3)
        integer, intent(in), optional :: offset(3)

        real(c_float) :: matrix(4, 4), surface_color(3)
        integer :: current_part, spent_here
        logical :: part_done

        if (present(spent)) spent = 0
        if (present(done)) done = .false.
        associate (shape => model_files%loaded_model(scene_entities%model_of(entity + 1)))
            if (.not. allocated(shape%collision_points)) then
                if (present(done)) done = .true.
                return
            end if
            ! Je Materialteil eine Farbe: die des Materials, ein Bild darauf mit seiner mittleren Farbe.
            matrix = scene_entities%matrix_of(entity)
            current_part = 1
            if (present(part)) current_part = max(1, part)
            do while (current_part <= size(shape%parts))
                part_done = .true.
                spent_here = 0
                associate (this => shape%parts(current_part))
                    if (this%original_count /= 0 .and. .not. this%transparent) then
                        if (adding) then
                            surface_color = this%base_color(1:3) * texture_files%mean_color(this%texture)
                                ! Ohne Grafik (--headless) sind alle Texturen c_null_ptr: mean_color fände nichts und
                                ! nähme Weiß. Dann über die Nummer, wie der Vorberechner (Faktor 30); eine vom Skript
                                ! getauschte Textur trägt ihre gemerkte Farbe (set_texture), sonst gälte die Farbe der
                                ! Datei und das Bild wiche vom Weg mit Grafik ab.
                                if (.not. texture_files%has_device()) then
                                    ! Sichtbar ist ein prozeduraler Satz vor einem Tausch (compose_part).
                                    if (this%procedural_id /= 0) then
                                        surface_color = this%base_color(1:3) * this%procedural_mean
                                    else if (this%texture_swapped) then
                                        surface_color = this%base_color(1:3) * this%texture_swap_mean
                                    else
                                        surface_color = this%base_color(1:3) * texture_files%mean_of(this%texture_ids(1))
                                    end if
                                end if
                            call field%add_triangles(shape%collision_points, &
                                                     shape%collision_indices(this%original_first + 1:this%original_first + &
                                                                             this%original_count), matrix, surface_color, &
                                                     low, high, state, budget, spent_here, part_done, reference, offset)
                        else
                            call field%remove_triangles(shape%collision_points, &
                                                        shape%collision_indices(this%original_first + 1:this%original_first + &
                                                                                this%original_count), matrix, low, high)
                        end if
                        if (present(spent)) spent = spent + spent_here
                        if (.not. part_done) then
                            if (present(part)) part = current_part
                            return
                        end if
                    end if
                end associate
                current_part = current_part + 1
                if (present(state)) state = stamp_state()
                if (present(budget)) then
                    if (present(spent)) then
                        if (spent >= budget) then
                            if (present(part)) part = current_part
                            return
                        end if
                    end if
                end if
            end do
            if (present(part)) part = current_part
            if (present(done)) done = .true.
        end associate
    end subroutine stamp_entity_into

    ! Ob die Kugel der Entity den Quader eines Feldes berührt (dieselbe Probe wie im Streifen von shift_window).
    logical function entity_hits_box(entity, field) result(hits)
        class(voxel_field), intent(in) :: field
        integer, intent(in) :: entity

        real(c_float) :: centre(4), reach, low(3), high(3)
        integer :: model_index

        hits = .false.
        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        model_index = scene_entities%model_of(entity + 1)
        if (model_index < 1) return
        if (.not. field%ready) return
        centre = matmul(scene_entities%matrix_of(entity), [model_centers(:, model_index), 1.0_c_float])
        reach = model_bounds(model_index) * scene_entities%reach_of(entity)
        low = field%origin
        high = field%origin + real(field%counts, c_float) * field%size
        hits = .not. (any(centre(1:3) + reach < low) .or. any(centre(1:3) - reach > high))
    end function entity_hits_box

    ! Plant die vier Vorlagen: x± und z±, in Weltzellen verankert, um einen Schritt über die Enden verlängert. Jede
    ! Vorlage deckt den Streifen, den ein Rücken um einen Schritt in ihrer Richtung braucht, samt der Ecke (die andere
    ! Achse ist um einen Schritt geweitet). Nach einem Rücken (moved) werden nur die Vorlagen der gerückten Achse neu
    ! geplant und die, die das neue Fenster nicht mehr decken; die anderen bleiben (gültig oder im Bau) und führen den
    ! Versatz seit dem Planen mit.
    subroutine strip_plan(moved)
        integer, intent(in), optional :: moved(3)

        integer :: i, counts(3), step, low(3), high(3), need_low(3), need_high(3), along(3)
        real(c_float) :: world_low(3)

        if (.not. light_voxels%ready) return
        counts = light_voxels%counts
        step = nint(light_grid%spacing(1) / light_voxels%size) * light_window_step
        if (step < 1 .or. .not. light_window_on) then
            do i = 1, 4
                strips(i)%valid = .false.
                strips(i)%building = .false.
            end do
            return
        end if
        do i = 1, 4
            select case (i)
            case (1)
                strips(i)%axis = 1
                strips(i)%direction = 1
            case (2)
                strips(i)%axis = 1
                strips(i)%direction = -1
            case (3)
                strips(i)%axis = 3
                strips(i)%direction = 1
            case (4)
                strips(i)%axis = 3
                strips(i)%direction = -1
            end select
            ! Die Lage dieser Vorlage im JETZIGEN Fenster: der Streifen nach einem Schritt in ihrer Richtung, die
            ! andere Achse um einen Schritt geweitet.
            low = 1
            high = counts
            if (strips(i)%axis == 1) then
                if (strips(i)%direction > 0) then
                    low(1) = counts(1) + 1
                    high(1) = counts(1) + step
                else
                    low(1) = 1 - step
                    high(1) = 0
                end if
                low(3) = 1 - step
                high(3) = counts(3) + step
            else
                if (strips(i)%direction > 0) then
                    low(3) = counts(3) + 1
                    high(3) = counts(3) + step
                else
                    low(3) = 1 - step
                    high(3) = 0
                end if
                low(1) = 1 - step
                high(1) = counts(1) + step
            end if
            ! Behalten, wenn die Achse der Vorlage nicht gerückt ist und sie den nötigen Streifen des neuen Fensters
            ! (ungeweitet) noch ganz deckt; im Raster des Planens liegt er um den Versatz seither weiter.
            if (present(moved)) then
                if (moved(strips(i)%axis) == 0 .and. (strips(i)%valid .or. strips(i)%building)) then
                    need_low = low
                    need_high = high
                    if (strips(i)%axis == 1) then
                        need_low(3) = 1
                        need_high(3) = counts(3)
                    else
                        need_low(1) = 1
                        need_high(1) = counts(1)
                    end if
                    if (all(need_low + strips(i)%moved + moved >= strips(i)%low) .and. &
                        all(need_high + strips(i)%moved + moved <= strips(i)%high)) then
                        strips(i)%moved = strips(i)%moved + moved
                        cycle
                    end if
                end if
            end if
            strips(i)%low = low
            strips(i)%high = high
            strips(i)%moved = 0
            ! Die Vorlage rechnet im Raster des Fensters NACH einem Rücken um einen Schritt in ihrer Richtung: derselbe
            ! Ausdruck wie in voxel_field%shift, also bei geradem Rücken Byte für Byte das Stempeln im Bild. Neue Zelle
            ! j liegt im Raster des Planens bei j + Schritt; offset bringt die Zellen des Rasters in die Felder der
            ! Vorlage, die bei 1 beginnen.
            along = 0
            along(strips(i)%axis) = strips(i)%direction * step
            strips(i)%reference = light_voxels%origin + real(along, c_float) * light_voxels%size
            strips(i)%offset = low - along - 1
            world_low = light_voxels%origin + real(low - 1, c_float) * light_voxels%size
            call strips(i)%field%set_counts_box(world_low, high - low + 1, light_voxels%size)
            strips(i)%valid = .false.
            strips(i)%building = .true.
            strips(i)%slot = 1
            strips(i)%part = 1
            strips(i)%state = stamp_state()
        end do
    end subroutine strip_plan

    ! Baut die nächste offene Vorlage ein Stück weiter, zusammen höchstens STRIP_POINTS_BUDGET besuchte Abtastpunkte
    ! je Bild. Das hängt nur an Zählern, nie an der Uhr (threadunabhängig, wiederholbar).
    subroutine build_strips()
        integer :: i, budget, spent

        budget = STRIP_POINTS_BUDGET
        do i = 1, 4
            if (strips(i)%valid .or. .not. strips(i)%building) cycle
            call build_strip(i, budget, spent)
            budget = budget - spent
            if (budget <= 0) exit
        end do
    end subroutine build_strips

    ! Eine Vorlage: Plätze der festen Entities in aufsteigender Folge wie im Bild, je Entity die Kugelprobe gegen den
    ! Vorlagenquader, dann Dreiecke und Abtastpunkte mit Budget. Fortsetzbar über Bilder.
    subroutine build_strip(index, budget, spent)
        integer, intent(in) :: index, budget
        integer, intent(out) :: spent

        integer :: slot, entity, model_index, spent_here
        real(c_float) :: centre(4), reach, low(3), high(3)
        logical :: done

        spent = 0
        if (.not. allocated(light_static)) then
            strips(index)%valid = .true.
            strips(index)%building = .false.
            return
        end if
        do while (strips(index)%slot <= min(size(light_static), scene_entities%slot_count()))
            slot = strips(index)%slot
            if (.not. light_static(slot)) then
                strips(index)%slot = slot + 1
                cycle
            end if
            entity = slot - 1
            if (.not. scene_entities%is_alive(entity)) then
                strips(index)%slot = slot + 1
                cycle
            end if
            model_index = scene_entities%model_of(slot)
            if (model_index < 1) then
                strips(index)%slot = slot + 1
                cycle
            end if
            centre = matmul(scene_entities%matrix_of(entity), [model_centers(:, model_index), 1.0_c_float])
            reach = model_bounds(model_index) * scene_entities%reach_of(entity)
            low = strips(index)%field%origin
            high = strips(index)%field%origin + real(strips(index)%field%counts, c_float) * strips(index)%field%size
            if (any(centre(1:3) + reach < low) .or. any(centre(1:3) - reach > high)) then
                strips(index)%slot = slot + 1
                cycle
            end if
            call stamp_entity_into(strips(index)%field, entity, .true., state=strips(index)%state, &
                                   part=strips(index)%part, budget=budget - spent, spent=spent_here, done=done, &
                                   reference=strips(index)%reference, offset=strips(index)%offset)
            spent = spent + spent_here
            if (done) then
                strips(index)%slot = slot + 1
                strips(index)%part = 1
                strips(index)%state = stamp_state()
            end if
            if (spent >= budget) return
        end do
        strips(index)%valid = .true.
        strips(index)%building = .false.
    end subroutine build_strip

    ! Kopiert den Streifen low..high des gerückten Fensters aus der passenden fertigen Vorlage. Falsch, wenn es keine
    ! gibt oder der Streifen nicht ganz in ihr liegt (etwa ein Rücken um mehrere Schritte): dann wird gestempelt.
    logical function copy_strip(axis, direction, low, high, move) result(ok)
        integer, intent(in) :: axis, direction, low(3), high(3), move(3)

        integer :: i, source_low(3)

        ok = .false.
        do i = 1, 4
            if (.not. strips(i)%valid) cycle
            if (strips(i)%axis /= axis .or. strips(i)%direction /= direction) cycle
            ! Neue Zelle j liegt im Raster der Vorlage bei j + move (sie ist vor dem Rücken verankert); daraus die
            ! Stelle in den Feldern der Vorlage, die bei 1 beginnt.
            if (any(low + strips(i)%moved + move < strips(i)%low) .or. &
                any(high + strips(i)%moved + move > strips(i)%high)) return
            source_low = low + strips(i)%moved + move - strips(i)%low + 1
            call light_voxels%copy_block_from(strips(i)%field, source_low, low, high)
            ok = .true.
            return
        end do
    end function copy_strip

    ! Feste Geometrie der Entity kam hinzu oder ging: Jede Vorlage, deren Quader ihre Kugel berührt, ist ungültig und
    ! wird neu gebaut (nur die; in Welten mit :cell trägt jedes nachgeladene Stück Geometrie ein).
    subroutine strip_touch(entity)
        integer, intent(in) :: entity

        integer :: i

        do i = 1, 4
            if (.not. strips(i)%field%ready) cycle
            if (.not. strips(i)%building .and. .not. strips(i)%valid) cycle
            if (.not. entity_hits_box(entity, strips(i)%field)) cycle
            strips(i)%valid = .false.
            strips(i)%building = .true.
            strips(i)%slot = 1
            strips(i)%part = 1
            strips(i)%state = stamp_state()
            call strips(i)%field%reset_contents()
        end do
    end subroutine strip_touch

    ! Vergisst die vorgestempelten Streifen (neues Gitter, neue Welt): kein Speicher bleibt über.
    subroutine strip_forget()
        integer :: i

        do i = 1, 4
            strips(i)%valid = .false.
            strips(i)%building = .false.
            call strips(i)%field%init([0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                      [1.0_c_float, 1.0_c_float, 1.0_c_float], 1.0_c_float)
        end do
    end subroutine strip_forget

    ! Legt die Stücke der Sonnensicht für die Voxel neu an: keines gewünscht, Kosten unbekannt, nichts vorgemerkt.
    subroutine reset_sun_units()
        integer :: blocks(3)

        blocks = [(light_voxels%counts(1) + SUN_BLOCK - 1) / SUN_BLOCK, &
                  (light_voxels%counts(2) + SUN_BLOCK - 1) / SUN_BLOCK, light_voxels%counts(3)]
        if (allocated(sun_wanted)) deallocate (sun_wanted, sun_cost, sun_staged)
        allocate (sun_wanted(blocks(1), blocks(2), blocks(3)), sun_cost(blocks(1), blocks(2), blocks(3)))
        allocate (sun_staged(light_voxels%counts(1), light_voxels%counts(2), light_voxels%counts(3)))
        sun_wanted = .false.
        sun_cost = -1
        sun_staged = 0_c_int16_t
        sun_wanted_count = 0
        sun_cursor = 0
        staged_low = 1
        staged_high = 0
    end subroutine reset_sun_units

    ! Feste Geometrie der Entity kam hinzu oder geht: Die Lagen gelten nicht mehr, und gewünscht sind die Stücke, in
    ! denen ihre Kugel liegt (dort ändern sich die Stellen, Kosten neu) oder auf die sie zur Sonne hin Schatten werfen
    ! kann (der Zylinder von der Kugel weg von der Sonne). Vor dem ersten Satz nimmt der ohnehin alles.
    subroutine mark_sun_change(entity)
        integer, intent(in) :: entity

        real(c_float) :: centre(4), radius, d(3), reach, t_low, t_high, ta, tb, z_low, z_high, low(2), high(2)
        real(c_float) :: entry, face_normal(3)
        integer :: model_index, z, cell_low(2), cell_high(2), unit_low(2), unit_high(2), bx, by
        logical :: inside, hits_grid

        sun_stale = .true.
        if (.not. allocated(sun_wanted) .or. .not. light_voxels%ready) return
        if (norm2(sun_pass_direction) < 0.5_c_float) return
        model_index = scene_entities%model_of(entity + 1)
        if (model_index < 1) return
        centre = matmul(scene_entities%matrix_of(entity), [model_centers(:, model_index), 1.0_c_float])
        radius = model_bounds(model_index) * scene_entities%reach_of(entity) + light_voxels%size
        d = sun_pass_direction
        associate (origin => light_voxels%origin, size => light_voxels%size, counts => light_voxels%counts)
            ! Den Schattenstrahl gegen das um den Kugelradius erweiterte Voxelgitter schneiden.
            call ray_box(centre(1:3), -d, origin - radius, origin + real(counts, c_float) * size + radius, &
                         huge(reach), entry, reach, face_normal, inside, hits_grid)
            if (.not. hits_grid) return
            do z = 1, counts(3)
                z_low = origin(3) + real(z - 1, c_float) * size - radius
                z_high = z_low + size + 2.0_c_float * radius
                ! Die Wegstücke t, auf denen die Mitte (centre - t d) die Schicht samt Radius berührt.
                if (abs(d(3)) < 1.0e-12_c_float) then
                    if (centre(3) < z_low .or. centre(3) > z_high) cycle
                    t_low = entry
                    t_high = reach
                else
                    ta = (centre(3) - z_high) / d(3)
                    tb = (centre(3) - z_low) / d(3)
                    t_low = max(entry, min(ta, tb))
                    t_high = min(reach, max(ta, tb))
                    if (t_low > t_high) cycle
                end if
                inside = t_low <= 0.0_c_float
                low = min(centre(1:2) - t_low * d(1:2), centre(1:2) - t_high * d(1:2)) - radius
                high = max(centre(1:2) - t_low * d(1:2), centre(1:2) - t_high * d(1:2)) + radius
                cell_low = max(1, floor((low - origin(1:2)) / size) + 1)
                cell_high = min(counts(1:2), floor((high - origin(1:2)) / size) + 1)
                if (any(cell_high < cell_low)) cycle
                unit_low = (cell_low - 1) / SUN_BLOCK + 1
                unit_high = (cell_high - 1) / SUN_BLOCK + 1
                do by = unit_low(2), unit_high(2)
                    do bx = unit_low(1), unit_high(1)
                        if (.not. sun_wanted(bx, by, z)) then
                            sun_wanted(bx, by, z) = .true.
                            sun_wanted_count = sun_wanted_count + 1
                        end if
                    end do
                end do
                ! Wo die Kugel selbst liegt, ändern sich die Stellen: Kosten neu schätzen.
                if (inside) then
                    cell_low = max(1, floor((centre(1:2) - radius - origin(1:2)) / size) + 1)
                    cell_high = min(counts(1:2), floor((centre(1:2) + radius - origin(1:2)) / size) + 1)
                    if (all(cell_high >= cell_low)) &
                        sun_cost((cell_low(1) - 1) / SUN_BLOCK + 1:(cell_high(1) - 1) / SUN_BLOCK + 1, &
                                 (cell_low(2) - 1) / SUN_BLOCK + 1:(cell_high(2) - 1) / SUN_BLOCK + 1, z) = -1
                end if
            end do
        end associate
    end subroutine mark_sun_change

    ! Das Fenster rückt um move Voxel: Was vorgemerkt ist, rückt mit den Voxeln; Stücke rücken mit, wenn move in
    ! ganzen Stücken geht (sonst sind alle neu gewünscht). Gewünscht werden die Stücke mit neuen Voxeln.
    subroutine shift_sun_units(move)
        integer, intent(in) :: move(3)

        integer(c_int16_t), allocatable :: staged(:, :, :)
        logical, allocatable :: wanted(:, :, :)
        integer, allocatable :: cost(:, :, :)
        integer :: blocks(3), unit_move(3), from_low(3), from_high(3), counts(3), axis, strip_low(3), strip_high(3)

        if (.not. allocated(sun_wanted) .or. all(move == 0)) return
        counts = light_voxels%counts
        from_low = max(1, 1 + move)
        from_high = min(counts, counts + move)
        allocate (staged, mold=sun_staged)
        staged = 0_c_int16_t
        if (all(from_high >= from_low)) staged(from_low(1) - move(1):from_high(1) - move(1), &
                                               from_low(2) - move(2):from_high(2) - move(2), &
                                               from_low(3) - move(3):from_high(3) - move(3)) = &
            sun_staged(from_low(1):from_high(1), from_low(2):from_high(2), from_low(3):from_high(3))
        call move_alloc(staged, sun_staged)
        if (all(staged_high >= staged_low)) then
            staged_low = max(1, staged_low - move)
            staged_high = min(counts, staged_high - move)
        end if

        blocks = shape(sun_wanted)
        if (all(modulo(move(1:2), SUN_BLOCK) == 0)) then
            unit_move = [move(1) / SUN_BLOCK, move(2) / SUN_BLOCK, move(3)]
            from_low = max(1, 1 + unit_move)
            from_high = min(blocks, blocks + unit_move)
            allocate (wanted, mold=sun_wanted)
            allocate (cost, mold=sun_cost)
            wanted = .true.
            cost = -1
            if (all(from_high >= from_low)) then
                wanted(from_low(1) - unit_move(1):from_high(1) - unit_move(1), &
                       from_low(2) - unit_move(2):from_high(2) - unit_move(2), &
                       from_low(3) - unit_move(3):from_high(3) - unit_move(3)) = &
                    sun_wanted(from_low(1):from_high(1), from_low(2):from_high(2), from_low(3):from_high(3))
                cost(from_low(1) - unit_move(1):from_high(1) - unit_move(1), &
                     from_low(2) - unit_move(2):from_high(2) - unit_move(2), &
                     from_low(3) - unit_move(3):from_high(3) - unit_move(3)) = &
                    sun_cost(from_low(1):from_high(1), from_low(2):from_high(2), from_low(3):from_high(3))
            end if
            call move_alloc(wanted, sun_wanted)
            call move_alloc(cost, sun_cost)
            ! Ein angeschnittenes letztes Stück enthält nach dem Rücken auch neue Voxel: jedes Stück mit neuen Voxeln.
            do axis = 1, 3
                if (move(axis) == 0) cycle
                strip_low = 1
                strip_high = counts
                if (move(axis) > 0) then
                    strip_low(axis) = max(1, counts(axis) - move(axis) + 1)
                else
                    strip_high(axis) = min(counts(axis), -move(axis))
                end if
                strip_low(1:2) = (strip_low(1:2) - 1) / SUN_BLOCK + 1
                strip_high(1:2) = (strip_high(1:2) - 1) / SUN_BLOCK + 1
                sun_wanted(strip_low(1):strip_high(1), strip_low(2):strip_high(2), strip_low(3):strip_high(3)) = .true.
                sun_cost(strip_low(1):strip_high(1), strip_low(2):strip_high(2), strip_low(3):strip_high(3)) = -1
            end do
        else
            sun_wanted = .true.
            sun_cost = -1
        end if
        sun_wanted_count = count(sun_wanted)
        sun_cursor = 0
    end subroutine shift_sun_units

    ! Sorgt in Teilen für die Bäume aller Modelle fester Geometrie und baut dann die Lagen neu. Wahr, wenn alles
    ! steht; sonst ist das Budget dieses Bildes verbraucht (Fortsetzung im nächsten). spent: Schritte an den Bäumen.
    logical function prepare_sun_shapes(spent) result(ready)
        integer, intent(out) :: spent
        integer :: slot, entity, model_index

        ready = .false.
        spent = 0
        if (allocated(light_static)) then
            do slot = 1, min(size(light_static), scene_entities%slot_count())
                if (.not. light_static(slot)) cycle
                entity = slot - 1
                if (.not. scene_entities%is_alive(entity)) cycle
                model_index = scene_entities%model_of(slot)
                if (.not. sun_shape_ready(model_index, spent)) return
            end do
        end if
        call sun_view%clear_instances()
        if (allocated(light_static)) then
            do slot = 1, min(size(light_static), scene_entities%slot_count())
                if (.not. light_static(slot)) cycle
                entity = slot - 1
                if (.not. scene_entities%is_alive(entity)) cycle
                model_index = scene_entities%model_of(slot)
                if (model_index < 1 .or. .not. allocated(shape_keys)) cycle
                if (model_index > size(shape_keys)) cycle
                if (model_files%geometry_generation_of(model_index) /= shape_keys(model_index)%generation) cycle
                if (shape_keys(model_index)%triangles <= 0) cycle
                call sun_view%add_instance(model_index, scene_entities%matrix_of(entity))
            end do
        end if
        call sun_view%build()
        ! Die nächste Vorbereitung prüft die Schlüssel neu (innerhalb einer nur einmal je Modell).
        sun_round = sun_round + 1
        ! Bäume nicht mehr gültiger Modellgenerationen geben ihren Speicher frei.
        if (allocated(shape_keys)) then
            do slot = 1, size(shape_keys)
                if (shape_keys(slot)%generation == 0) cycle
                if (model_files%geometry_generation_of(slot) == shape_keys(slot)%generation) cycle
                sun_view%shapes(slot) = traced_scene()
                shape_keys(slot) = shape_key()
            end do
        end if
        ready = .true.
    end function prepare_sun_shapes

    ! Ob der Baum des Modells model_index (Modellkoordinaten, Marke = Teil, dieselben Teile wie stamp_entity) steht;
    ! baut ihn sonst weiter, bis spent SHAPE_BUDGET erreicht. Ein Platz, der ein anderes Modell trägt als beim letzten
    ! Bau (Generation, Zahl der Dreiecke, Summe der Punkte), baut neu. Ohne Modell oder Dreiecke: nichts zu warten.
    logical function sun_shape_ready(model_index, spent) result(ready)
        integer, intent(in) :: model_index
        integer, intent(inout) :: spent

        real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, &
                                                              0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0], [4, 4])
        type(shape_key), allocatable :: grown(:)
        integer :: part, triangles, take, used, generation
        real(c_double) :: points_sum

        ready = .true.
        generation = model_files%geometry_generation_of(model_index)
        if (generation == 0) return
        associate (shape => model_files%loaded_model(model_index))
            if (.not. allocated(shape%collision_points) .or. .not. allocated(shape%parts)) return
            if (.not. allocated(shape_keys)) allocate (shape_keys(max(16, model_index)))
            if (size(shape_keys) < model_index) then
                allocate (grown(max(model_index, 2 * size(shape_keys))))
                grown(:size(shape_keys)) = shape_keys
                call move_alloc(grown, shape_keys)
            end if
            call sun_view%ensure_shapes(model_index)
            associate (key => shape_keys(model_index))
                if (key%generation /= generation) then
                    key = shape_key()
                    key%generation = generation
                end if
                if (key%checked /= sun_round) then
                    key%checked = sun_round
                    triangles = 0
                    do part = 1, size(shape%parts)
                        if (shape%parts(part)%original_count == 0 .or. shape%parts(part)%transparent) cycle
                        triangles = triangles + shape%parts(part)%original_count
                    end do
                    points_sum = sum(real(shape%collision_points, c_double))
                    if (key%triangles == triangles .and. key%points_sum == points_sum) then
                        if (key%stage == 0 .or. triangles == 0) return
                    else
                        key%stage = 0
                    end if
                    if (key%stage == 0) then
                        ! Neu: Teile eintragen, dann den Baum in Teilen bauen.
                        key%triangles = triangles
                        key%points_sum = points_sum
                        sun_view%shapes(model_index) = traced_scene()
                        if (triangles == 0) return
                        call sun_view%shapes(model_index)%reserve(triangles / 3)
                        key%stage = 1
                        key%part = 1
                        key%added = 0
                    end if
                end if
                if (key%stage == 0) return
                ready = .false.
                do while (SHAPE_BUDGET - spent >= SHAPE_ADD_COST)
                    if (key%stage == 1) then
                        if (key%part > size(shape%parts)) then
                            call sun_view%shapes(model_index)%build_start()
                            key%stage = 2
                            cycle
                        end if
                        associate (this => shape%parts(key%part))
                            if (this%original_count == 0 .or. this%transparent) then
                                key%part = key%part + 1
                                cycle
                            end if
                            take = min(this%original_count / 3 - key%added, (SHAPE_BUDGET - spent) / SHAPE_ADD_COST)
                            call sun_view%shapes(model_index)%add(shape%collision_points, &
                                shape%collision_indices(this%original_first + 3 * key%added + 1: &
                                                        this%original_first + 3 * (key%added + take)), IDENTITY, key%part)
                            key%added = key%added + take
                            spent = spent + SHAPE_ADD_COST * take
                            if (key%added >= this%original_count / 3) then
                                key%part = key%part + 1
                                key%added = 0
                            end if
                        end associate
                    else
                        if (sun_view%shapes(model_index)%build_step(SHAPE_BUDGET - spent, used)) then
                            spent = spent + used
                            key%stage = 0
                            ready = .true.
                            return
                        end if
                        spent = spent + used
                    end if
                end do
            end associate
        end associate
    end function sun_shape_ready

    ! Ein Schritt der Sonnensicht je Bild: beginnt bei Bedarf einen Satz über alle Stücke, sorgt für Bäume und Lagen,
    ! rechnet die nächsten gewünschten Stücke bis zum Budget (auf mehreren Kernen, Ergebnis unabhängig von ihrer Zahl)
    ! und übernimmt den Satz, wenn keines mehr offen ist.
    subroutine advance_sun()
        real(c_float) :: direction(3)
        integer :: spent

        ! Ohne Richtung (Länge 0) bleibt alles, wie es ist.
        if (norm2(lights%sun_direction) < 1.0e-6_c_float) return
        direction = normalize(lights%sun_direction)
        if (.not. allocated(sun_wanted)) call reset_sun_units()
        if (sun_wanted_count == 0 .or. norm2(sun_pass_direction) < 0.5_c_float) then
            if (sun_wanted_count == 0 .and. dot_product(sun_done_direction, direction) >= SUN_TURN) return
            sun_pass_direction = direction
            sun_wanted = .true.
            sun_wanted_count = size(sun_wanted)
            sun_cursor = 0
            ! Jeder ganze Satz prüft die Modelle neu (neu geladen oder im Editor verschoben: andere Punkte).
            sun_stale = .true.
        end if
        if (sun_stale) then
            if (.not. prepare_sun_shapes(spent)) return
            sun_stale = .false.
            ! Hat dieses Bild an Bäumen gebaut, rechnen die Stücke erst im nächsten.
            if (spent > 0) return
        end if
        call compute_sun_units()
        if (sun_wanted_count == 0) call commit_sun()
    end subroutine advance_sun

    ! Wählt ab sun_cursor in fester Folge die gewünschten Stücke, bis ihre Kosten SUN_BUDGET erreichen, rechnet sie
    ! nebeneinander und merkt ihr Ergebnis in sun_staged vor.
    subroutine compute_sun_units()
        integer, parameter :: MAX_UNITS = 4096
        integer :: list(MAX_UNITS)
        integer, allocatable :: front(:, :, :), back(:, :, :), rays(:), sites(:), triangles(:)
        integer :: blocks(3), total, step, examined, unit, n, spent, cost, occupied, k, x, y
        integer :: bx, by, z, x0, x1, y0, y1

        blocks = shape(sun_wanted)
        total = product(blocks)
        if (total == 0) return
        spent = 0
        n = 0
        examined = total
        do step = 0, total - 1
            unit = modulo(sun_cursor + step, total)
            call unit_box(unit, blocks, bx, by, z, x0, x1, y0, y1)
            if (.not. sun_wanted(bx, by, z)) cycle
            cost = sun_cost(bx, by, z)
            if (cost < 0) then
                occupied = count(light_voxels%kind(x0:x1, y0:y1, z) /= 0)
                cost = SUN_GUESS * occupied
                if (occupied == 0) sun_cost(bx, by, z) = 0
            end if
            if (cost == 0) then
                ! Nichts belegt oder keine Stelle: nichts zu rechnen.
                sun_wanted(bx, by, z) = .false.
                sun_wanted_count = sun_wanted_count - 1
                spent = spent + SUN_UNIT_BASE
            else
                cost = cost + SUN_UNIT_BASE
                if (n > 0 .and. spent + cost > SUN_BUDGET) then
                    examined = step
                    exit
                end if
                n = n + 1
                list(n) = unit
                spent = spent + cost
            end if
            if (spent >= SUN_BUDGET .or. n == MAX_UNITS) then
                examined = step + 1
                exit
            end if
        end do
        sun_cursor = modulo(sun_cursor + examined, total)
        if (n == 0) return

        allocate (front(SUN_BLOCK, SUN_BLOCK, n), back(SUN_BLOCK, SUN_BLOCK, n), rays(n), sites(n), triangles(n))
        !$omp parallel do schedule(dynamic) private(bx, by, z, x0, x1, y0, y1) &
        !$omp& num_threads(min(thread_count(), n)) if (thread_count() > 1 .and. n > 1)
        do k = 1, n
            call unit_box(list(k), blocks, bx, by, z, x0, x1, y0, y1)
            call sun_layer(light_voxels, sun_view, sun_pass_direction, z, x0, x1, front(:, :, k), back(:, :, k), &
                           rays(k), first_y=y0, last_y=y1, sites=sites(k), triangles=triangles(k))
        end do
        do k = 1, n
            call unit_box(list(k), blocks, bx, by, z, x0, x1, y0, y1)
            do y = y0, y1
                do x = x0, x1
                    sun_staged(x, y, z) = pack_surface(front(x - x0 + 1, y - y0 + 1, k), back(x - x0 + 1, y - y0 + 1, k))
                end do
            end do
            if (any(staged_high < staged_low)) then
                staged_low = [x0, y0, z]
                staged_high = [x1, y1, z]
            else
                staged_low = min(staged_low, [x0, y0, z])
                staged_high = max(staged_high, [x1, y1, z])
            end if
            sun_cost(bx, by, z) = min(sites(k) + SUN_TRIANGLE_COST * triangles(k) + SUN_RAY_COST * rays(k), &
                                      huge(1) / 2)
            sun_wanted(bx, by, z) = .false.
            sun_wanted_count = sun_wanted_count - 1
        end do
    end subroutine compute_sun_units

    ! Nummer eines Stücks (ab 0, Block x am schnellsten) in seine Blöcke und seinen Quader der Voxel.
    pure subroutine unit_box(unit, blocks, bx, by, z, x0, x1, y0, y1)
        integer, intent(in) :: unit, blocks(3)
        integer, intent(out) :: bx, by, z, x0, x1, y0, y1

        bx = modulo(unit, blocks(1)) + 1
        by = modulo(unit / blocks(1), blocks(2)) + 1
        z = unit / (blocks(1) * blocks(2)) + 1
        x0 = (bx - 1) * SUN_BLOCK + 1
        x1 = min(light_voxels%counts(1), bx * SUN_BLOCK)
        y0 = (by - 1) * SUN_BLOCK + 1
        y1 = min(light_voxels%counts(2), by * SUN_BLOCK)
    end subroutine unit_box

    ! Übernimmt den vollständigen Satz auf einmal (die Karte bekommt den geänderten Quader) und merkt seine Richtung.
    subroutine commit_sun()
        if (all(staged_high >= staged_low)) then
            call light_voxels%set_surface_block(staged_low, staged_high, sun_staged(staged_low(1):staged_high(1), &
                                                staged_low(2):staged_high(2), staged_low(3):staged_high(3)))
            sun_staged(staged_low(1):staged_high(1), staged_low(2):staged_high(2), staged_low(3):staged_high(3)) = 0_c_int16_t
        end if
        staged_low = 1
        staged_high = 0
        light_voxels%sun_ready = .true.
        sun_done_direction = sun_pass_direction
    end subroutine commit_sun

    ! Schaltet das Tiefenfeld zur Laufzeit; budget: mindestens so viele Messpunkte je Bild (0 lässt die Zahl, wie sie
    ! ist). Das Budget kommt aus dem Zustand (max(32, offen / 120)); eine größere Zahl beschleunigt nur den Einlauf und
    ! ändert nichts an der Threadunabhängigkeit.
    subroutine light_set_depth(on, budget)
        logical, intent(in) :: on
        integer, intent(in) :: budget

        measure_depth = on
        if (budget > 0) depth_budget = budget
    end subroutine light_set_depth

    ! Bringt den Atlas des Tiefenfelds in seine eigene Textur (set-light-visibility). Die Textur des Lichts bleibt dabei
    ! stehen: Der Atlas ist eine zweite Textur, also muss die Karte ihren Stand nicht erst zurückgeben.
    subroutine light_settle_field()
        call light_grid%settle_field()
    end subroutine light_settle_field

    ! Rechnet die nächsten offenen Messpunkte des Tiefenfelds, nach Nähe zur Kamera und je für sich: Das Ergebnis hängt
    ! nicht von den Threads ab, und sind alle fertig, kostet es nichts mehr. Der Schlüssel ist fest (Abstand in Zellen
    ! zur Kamera, dann der Weltindex), das Budget kommt aus dem Zustand (offene Messpunkte), nie aus der Uhr. Das erste
    ! Feld und ein Sprung über die halbe Fensterbreite rechnen alles in einem Bild.
    subroutine update_depth()
        integer, allocatable :: list(:)
        real(c_float), allocatable :: fresh(:, :, :)
        logical, allocatable :: stuck(:)
        real(c_float), allocatable, save :: directions(:, :)
        integer, allocatable, save :: histogram(:), open_distance(:), open_index(:)
        integer :: total, found, want, index, x, y, z, chunks, chunk, first, last, entry
        integer :: sx, sy, sz, centre(3), distance, max_distance, cutoff, taken, open_count
        logical :: whole

        if (light_grid%depth_baked) return
        call light_grid%start_depth()
        if (light_grid%depth_left <= 0) return
        if (.not. allocated(directions)) then
            allocate (directions(3, DEPTH_TEXELS))
            call depth_directions(directions)
        end if
        total = product(light_grid%counts)
        whole = light_grid%depth_whole .or. depth_jump
        light_grid%depth_whole = .false.
        depth_jump = .false.
        if (whole) then
            want = light_grid%depth_left
        else
            want = max(DEPTH_DEFAULT_BUDGET, light_grid%depth_left / DEPTH_INFLOW_IMAGES, depth_budget)
            want = min(want, light_grid%depth_left)
        end if
        allocate (list(want))
        found = 0
        if (whole) then
            ! Alles in einem Bild, in fester Folge über das Fenster.
            do index = 0, total - 1
                x = modulo(index, light_grid%counts(1)) + 1
                y = modulo(index / light_grid%counts(1), light_grid%counts(2)) + 1
                z = index / (light_grid%counts(1) * light_grid%counts(2)) + 1
                sx = x + light_grid%ring_offset(1)
                if (sx > light_grid%counts(1)) sx = sx - light_grid%counts(1)
                sy = y + light_grid%ring_offset(2)
                if (sy > light_grid%counts(2)) sy = sy - light_grid%counts(2)
                sz = z + light_grid%ring_offset(3)
                if (sz > light_grid%counts(3)) sz = sz - light_grid%counts(3)
                if (.not. light_grid%depth_pending(sx, sy, sz)) cycle
                found = found + 1
                list(found) = index + 1
                light_grid%depth_pending(sx, sy, sz) = .false.
                if (found == want) exit
            end do
        else
            ! Ein Durchgang sammelt die offenen Messpunkte mit ihrer Entfernung (Abstand in Zellen, Chebyshev); bei
            ! Gleichstand entscheidet die Fensterfolge, also derselbe Weltindex. Danach werden die nächsten genommen.
            centre = nint((view_camera%eye - light_grid%origin) / light_grid%spacing) + 1
            centre = max(1, min(light_grid%counts, centre))
            max_distance = maxval(light_grid%counts) - 1
            if (allocated(histogram)) then
                if (size(histogram) < max_distance + 1) deallocate (histogram)
            end if
            if (.not. allocated(histogram)) allocate (histogram(0:max_distance))
            histogram = 0
            if (allocated(open_distance)) then
                if (size(open_distance) < total) deallocate (open_distance, open_index)
            end if
            ! Nach der Größe des ganzen Gitters bemessen: wiche der Zähler depth_left je von der Zahl der offenen
            ! Messpunkte ab, schriebe die Schleife sonst über das Ende.
            if (.not. allocated(open_distance)) allocate (open_distance(total), open_index(total))
            open_count = 0
            do index = 0, total - 1
                x = modulo(index, light_grid%counts(1)) + 1
                y = modulo(index / light_grid%counts(1), light_grid%counts(2)) + 1
                z = index / (light_grid%counts(1) * light_grid%counts(2)) + 1
                sx = x + light_grid%ring_offset(1)
                if (sx > light_grid%counts(1)) sx = sx - light_grid%counts(1)
                sy = y + light_grid%ring_offset(2)
                if (sy > light_grid%counts(2)) sy = sy - light_grid%counts(2)
                sz = z + light_grid%ring_offset(3)
                if (sz > light_grid%counts(3)) sz = sz - light_grid%counts(3)
                if (.not. light_grid%depth_pending(sx, sy, sz)) cycle
                open_count = open_count + 1
                open_index(open_count) = index + 1
                distance = max(abs(x - centre(1)), max(abs(y - centre(2)), abs(z - centre(3))))
                open_distance(open_count) = distance
                histogram(distance) = histogram(distance) + 1
            end do
            taken = 0
            cutoff = max_distance
            do distance = 0, max_distance
                if (taken + histogram(distance) >= want) then
                    cutoff = distance
                    exit
                end if
                taken = taken + histogram(distance)
            end do
            ! Zuerst alles Nächere, dann aus der Grenzschale genau so viele, wie noch fehlen.
            do entry = 1, open_count
                if (open_distance(entry) >= cutoff) cycle
                index = open_index(entry) - 1
                x = modulo(index, light_grid%counts(1)) + 1
                y = modulo(index / light_grid%counts(1), light_grid%counts(2)) + 1
                z = index / (light_grid%counts(1) * light_grid%counts(2)) + 1
                sx = x + light_grid%ring_offset(1)
                if (sx > light_grid%counts(1)) sx = sx - light_grid%counts(1)
                sy = y + light_grid%ring_offset(2)
                if (sy > light_grid%counts(2)) sy = sy - light_grid%counts(2)
                sz = z + light_grid%ring_offset(3)
                if (sz > light_grid%counts(3)) sz = sz - light_grid%counts(3)
                found = found + 1
                list(found) = open_index(entry)
                light_grid%depth_pending(sx, sy, sz) = .false.
            end do
            do entry = 1, open_count
                if (found >= want) exit
                if (open_distance(entry) /= cutoff) cycle
                index = open_index(entry) - 1
                x = modulo(index, light_grid%counts(1)) + 1
                y = modulo(index / light_grid%counts(1), light_grid%counts(2)) + 1
                z = index / (light_grid%counts(1) * light_grid%counts(2)) + 1
                sx = x + light_grid%ring_offset(1)
                if (sx > light_grid%counts(1)) sx = sx - light_grid%counts(1)
                sy = y + light_grid%ring_offset(2)
                if (sy > light_grid%counts(2)) sy = sy - light_grid%counts(2)
                sz = z + light_grid%ring_offset(3)
                if (sz > light_grid%counts(3)) sz = sz - light_grid%counts(3)
                found = found + 1
                list(found) = open_index(entry)
                light_grid%depth_pending(sx, sy, sz) = .false.
            end do
        end if
        if (found == 0) return
        allocate (fresh(2, DEPTH_TEXELS, found), stuck(found))
        chunks = chunk_count(found, DEPTH_PROBES_PER_THREAD)
        !$omp parallel do schedule(static) private(first, last) num_threads(chunks) if (chunks > 1)
        do chunk = 1, chunks
            call chunk_range(found, chunks, chunk, first, last)
            call voxel_depth(light_voxels, directions, light_grid%origin, light_grid%spacing, light_grid%counts, &
                             list(first:last), fresh(:, :, first:last), stuck(first:last))
        end do
        do entry = 1, found
            index = list(entry) - 1
            x = modulo(index, light_grid%counts(1)) + 1
            y = modulo(index / light_grid%counts(1), light_grid%counts(2)) + 1
            z = index / (light_grid%counts(1) * light_grid%counts(2)) + 1
            sx = x + light_grid%ring_offset(1)
            if (sx > light_grid%counts(1)) sx = sx - light_grid%counts(1)
            sy = y + light_grid%ring_offset(2)
            if (sy > light_grid%counts(2)) sy = sy - light_grid%counts(2)
            sz = z + light_grid%ring_offset(3)
            if (sz > light_grid%counts(3)) sz = sz - light_grid%counts(3)
            call light_grid%store_depth(sx, sy, sz, fresh(:, :, entry), stuck(entry))
        end do
        light_grid%depth_left = light_grid%depth_left - found
    end subroutine update_depth

    ! Macht das Gitter der Messpunkte zu einem Fenster fester Größe um die Kamera, das mit ihr rückt: half_x und
    ! half_z sind seine halbe Ausdehnung waagerecht, low_y und high_y seine Höhe, spacing der Abstand der
    ! Messpunkte. Das Fenster rückt um ein Viertel seiner Breite, sobald die Kamera so weit von seiner Mitte
    ! entfernt ist: Was im Überlapp lag, behält sein Licht, das Neue beginnt mit dem Licht des offenen Himmels und
    ! bekommt die feste Geometrie nachgetragen, die dort steht. Falsch, wenn es nicht geht.
    function light_set_window(half_x, half_z, low_y, high_y, spacing) result(ok)
        real(c_float), intent(in) :: half_x, half_z, low_y, high_y, spacing
        logical :: ok

        character(len=:), allocatable :: error
        integer :: half_count(2), counts(3)
        real(c_float) :: origin(3)

        ok = .false.
        if (spacing <= 0.0_c_float .or. high_y <= low_y) return
        ! Halbe Breite in Messpunkten, durch zwei teilbar: Ein Viertel der Breite ist dann eine ganze Zahl.
        half_count = max(2, 2 * nint(0.5_c_float * [half_x, half_z] / spacing))
        counts = [2 * half_count(1) + 1, max(2, nint((high_y - low_y) / spacing) + 1), 2 * half_count(2) + 1]
        origin = [spacing * real(nint(view_camera%eye(1) / spacing) - half_count(1), c_float), low_y, &
                  spacing * real(nint(view_camera%eye(3) / spacing) - half_count(2), c_float)]
        call light_grid%create(counts, origin, [spacing, spacing, spacing], open_sky_light(), error)
        if (len(error) > 0) then
            print '(2a)', "light_window: ", error
            return
        end if
        call light_prepare_voxels()
        ! Die Voxel müssen sich um ganze Schritte rücken lassen: ein ganzes Vielfaches je Messpunkt.
        if (abs(spacing / light_voxels%size - real(nint(spacing / light_voxels%size), c_float)) > 1.0e-3_c_float) then
            print '(a)', "light_window: Das Fenster ist zu groß für Voxel in ganzen Teilen des Abstands; es rückt nicht."
            light_window_on = .false.
            return
        end if
        light_window_on = .true.
        light_window_step = minval(half_count) / 2
        ! Schon vor dem ersten Rücken die vier Vorlagen anlegen: Der erste Rücken (480 Bilder später) findet sie fertig.
        call strip_plan()
        ok = .true.
    end function light_set_window

    ! Rückt das Fenster, wenn die Kamera weit genug von seiner Mitte entfernt ist.
    subroutine follow_camera()
        integer :: away(3), move(3), centre(3)

        if (.not. light_window_on .or. light_window_step < 1) return
        centre = (light_grid%counts + 1) / 2
        away = nint((view_camera%eye - light_grid%origin) / light_grid%spacing) + 1 - centre
        ! Ein Sprung über die halbe Fensterbreite waagerecht verlangt das ganze Feld in einem Bild (wie das erste beim
        ! Laden); ein gewöhnliches Rücken um ein Viertel nicht. In der Höhe steht das Fenster, dort rückt nichts nach.
        ! Nur mit Feld: Ohne es (oder mit einem Feld aus der Datei) verbraucht niemand den Merker.
        if ((measure_depth .or. light_grid%field_wanted) .and. .not. light_grid%depth_baked) then
            if (2 * abs(away(1)) > light_grid%counts(1) .or. 2 * abs(away(3)) > light_grid%counts(3)) depth_jump = .true.
        end if
        ! In ganzen Vierteln, zur Kamera hin; in der Höhe steht das Fenster.
        move = light_window_step * (away / light_window_step)
        move(2) = 0
        if (all(move == 0)) return
        call shift_window(move)
    end subroutine follow_camera

    ! Rückt Messpunkte und Voxel um move Messpunkte je Achse.
    subroutine shift_window(move)
        integer, intent(in) :: move(3)

        real(c_float), allocatable :: values(:, :, :, :, :)
        logical, allocatable :: buried(:, :, :)
        real(c_float) :: sky(3, 6), low_corner(3), high_corner(3), centre(4), reach
        integer :: counts(3), from_low(3), from_high(3), to_low(3), to_high(3), x, y, z, per_probe, voxel_move(3)
        integer :: strip_low(3), strip_high(3), axis, entity, slot, model_index, other_low, other_high
        logical :: shifted_on_card

        window_shifted = .true.
        counts = light_grid%counts
        sky = open_sky_light()
        per_probe = nint(light_grid%spacing(1) / light_voxels%size)
        voxel_move = per_probe * move
        ! Rechnet die Karte, rückt sie selbst: Überlapp mit Versatz kopieren, neue Streifen füllen, Griffe tauschen. Der
        ! CPU-Spiegel bleibt dabei absichtlich stehen (er ist dort veraltet); wer ihn liest, holt vorher den Stand der
        ! Karte. Geht es nicht, greift der vorhandene Weg „Karte rechnet nicht mehr“: Rücklesen, verwerfen, beim
        ! nächsten Schritt neu anlegen — ohne eigenen Schalter.
        shifted_on_card = .false.
        if (light_card%prepared) shifted_on_card = light_card%shift_card(light_grid, light_voxels, move, voxel_move, sky)
        if (shifted_on_card) then
            ! Nur der Ursprung und der Ring des Tiefenfelds rücken; Werte, Gezeigtes und Pixel sind auf der Karte
            ! veraltet und bleiben stehen.
            call light_grid%move_origin(move)
        else
            if (light_card%prepared) then
                call light_card%fetch(light_grid, light_buried)
                call light_card%forget()
                light_grid%shown = light_grid%values
            end if
            ! Alte Nummer i liegt danach bei i - move.
            from_low = max(1, 1 + move)
            from_high = min(counts, counts + move)
            to_low = from_low - move
            to_high = from_high - move
            allocate (values, mold=light_grid%values)
            allocate (buried, mold=light_buried)
            do z = 1, counts(3)
                do y = 1, counts(2)
                    do x = 1, counts(1)
                        values(:, :, x, y, z) = sky
                    end do
                end do
            end do
            buried = .false.
            if (all(from_high >= from_low)) then
                values(:, :, to_low(1):to_high(1), to_low(2):to_high(2), to_low(3):to_high(3)) = &
                    light_grid%values(:, :, from_low(1):from_high(1), from_low(2):from_high(2), from_low(3):from_high(3))
                buried(to_low(1):to_high(1), to_low(2):to_high(2), to_low(3):to_high(3)) = &
                    light_buried(from_low(1):from_high(1), from_low(2):from_high(2), from_low(3):from_high(3))
            end if
            call move_alloc(buried, light_buried)
            ! Dasselbe für das Gezeigte, dann der neue Ursprung und die ganze Textur.
            call light_grid%shift(move, values, sky)
        end if
        relight_cursor = 0
        relight_far_cursor = 0

        ! Die Voxel rücken um dieselbe Strecke; in den neuen Streifen wird die feste Geometrie nachgetragen, jeder
        ! Abtastpunkt genau einmal: erst der Streifen entlang x über die ganze Tiefe, dann der entlang z ohne die
        ! Ecke, die der erste schon hat.
        call light_voxels%shift(voxel_move)
        ! Die Stücke der Sonnensicht rücken mit; nur die neuen Streifen sind gewünscht (der Satz läuft weiter).
        call shift_sun_units(voxel_move)
        other_low = 1
        other_high = light_voxels%counts(1)
        do axis = 1, 3, 2
            if (voxel_move(axis) == 0) cycle
            strip_low = 1
            strip_high = light_voxels%counts
            if (voxel_move(axis) > 0) then
                strip_low(axis) = max(1, light_voxels%counts(axis) - voxel_move(axis) + 1)
            else
                strip_high(axis) = min(light_voxels%counts(axis), -voxel_move(axis))
            end if
            if (axis == 1) then
                ! Was vom Gitter entlang x übrig bleibt, gehört dem zweiten Streifen.
                if (voxel_move(1) > 0) then
                    other_high = strip_low(1) - 1
                else
                    other_low = strip_high(1) + 1
                end if
            else
                strip_low(1) = other_low
                strip_high(1) = other_high
                if (other_high < other_low) cycle
            end if
            ! Liegt eine fertige Vorlage passend da, wird der Streifen nur kopiert. Sonst wird gestempelt (korrekt, nur
            ! langsamer); der Zähler „Rücken ohne Vorlage“ nennt es.
            if (copy_strip(axis, merge(1, -1, voxel_move(axis) > 0), strip_low, strip_high, voxel_move)) cycle
            low_corner = light_voxels%origin + real(strip_low - 1, c_float) * light_voxels%size
            high_corner = light_voxels%origin + real(strip_high, c_float) * light_voxels%size
            if (.not. allocated(light_static)) cycle
            do slot = 1, scene_entities%slot_count()
                if (.not. light_static(slot)) cycle
                entity = slot - 1
                if (.not. scene_entities%is_alive(entity)) cycle
                ! Nur wer den Streifen berührt: die Kugel um das Modell gegen den Quader des Streifens.
                model_index = scene_entities%model_of(slot)
                if (model_index < 1) cycle
                centre = matmul(scene_entities%matrix_of(entity), [model_centers(:, model_index), 1.0_c_float])
                reach = model_bounds(model_index) * scene_entities%reach_of(entity)
                if (any(centre(1:3) + reach < low_corner) .or. any(centre(1:3) - reach > high_corner)) cycle
                call stamp_entity(entity, .true., strip_low, strip_high)
            end do
        end do
        ! Die Vorlagen für den nächsten Rücken: die der gerückten Achse neu, die anderen bleiben mit dem Versatz.
        call strip_plan(voxel_move)
    end subroutine shift_window

    ! Sonne und Himmel, wie die Engine sie gerade zeigt.
    function current_sky() result(sky)
        type(sky_light) :: sky

        sky%sun_direction = normalize(lights%sun_direction)
        sky%sun_color = lights%sun_color
        sky%sky = lights%sky
        sky%zenith = lights%sky_zenith
        sky%horizon = lights%sky_horizon
        sky%ground = lights%sky_ground
        sky%ambient = lights%ambient
        if(lights%atmosphere) then
            sky%atmosphere=.true.
            sky%radiance=lights%atmosphere_light%radiance
            sky%sun_color=lights%atmosphere_sun_color
            sky%ambient=0
        end if
    end function current_sky

    ! Licht des offenen Himmels aus den sechs Richtungen: der Anfangswert eines Gitters ohne Datei.
    function open_sky_light() result(light)
        real(c_float) :: light(3, 6)

        type(sky_light) :: sky
        real(c_float) :: up(3), level(3), down(3)

        sky = current_sky()
        if(lights%atmosphere) then
            light=lights%atmosphere_light%diffuse(1:3,:)
            return
        end if
        up = sky_radiance(sky, [0.0_c_float, 1.0_c_float, 0.0_c_float])
        level = sky_radiance(sky, [1.0_c_float, 0.0_c_float, 0.0_c_float])
        down = sky_radiance(sky, [0.0_c_float, -1.0_c_float, 0.0_c_float])
        light(:, 1) = 0.5_c_float * (level + 0.5_c_float * (up + down))
        light(:, 2) = light(:, 1)
        light(:, 5) = light(:, 1)
        light(:, 6) = light(:, 1)
        light(:, 3) = 0.5_c_float * (up + level)
        light(:, 4) = 0.5_c_float * (down + level)
    end function open_sky_light

    ! Einmal pro Bild: beleuchtet die nächsten Messpunkte im Bereich um die Kamera neu, reihum, und einen kleineren
    ! Teil reihum im ganzen Gitter. Gerechnet wird auf der Grafikkarte (light_compute), wenn sie es kann und
    ! light_on_card es erlaubt; sonst bleibt das Licht stehen.
    subroutine engine_relight()
        type(sky_light) :: sky
        integer :: center(3), low(3), high(3), span(3), total, count
        integer :: whole, far_count, near_count
        type(relight_pace) :: pace
        logical :: on_card, done

        if (.not. dynamic_light .and. light_grid%field_wanted .and. allocated(light_grid%plain_source) &
            .and. .not. allocated(light_grid%depth) .and. .not. light_grid%plain_notified) then
            print '(3a)', "Messpunkte: ", light_grid%plain_source, " ohne Tiefenfeld; für Sichtbarkeit neu backen."
            light_grid%plain_notified = .true.
        end if
        if (.not. dynamic_light .or. .not. light_grid%loaded .or. .not. light_voxels%ready) return
        window_shifted = .false.
        call follow_camera()
        call advance_sun()
        ! Die vorgestempelten Streifen wachsen über die Bilder bis zum nächsten Rücken; im Bild des Rückens selbst
        ! läuft nichts davon (sonst stünde das Budget im größten Bild).
        if (.not. window_shifted) call build_strips()
        if (measure_depth .or. light_grid%field_wanted) then
            ! Ein aus der Datei übernommenes Feld folgt erst nach der Wahl laufender Sichtbarkeit der Geometrie.
            if (light_grid%field_wanted) call light_grid%use_runtime_depth()
            call update_depth()
        end if
        call light_settle_field()
        on_card = light_on_card .and. light_card%usable(light_grid, light_voxels)
        if (light_on_card .and. .not. on_card .and. .not. card_refused_told) then
            print '(a)', "Indirektes Licht: Die Grafikkarte rechnet dieses Gitter nicht; es bleibt stehen."
            card_refused_told = .true.
        end if
        ! Rechnet die Karte nicht (mehr), kommt ihr Stand in den Hauptspeicher; das Licht bleibt dann stehen.
        if (.not. on_card .and. light_card%prepared) then
            call light_card%fetch(light_grid, light_buried)
            call light_card%forget()
            light_grid%shown = light_grid%values
        end if
        if (.not. on_card) return
        center = nint((view_camera%eye - light_grid%origin) / light_grid%spacing) + 1
        low = max(1, min(light_grid%counts, center - REACH))
        high = max(1, min(light_grid%counts, center + REACH))
        low(2) = 1
        high(2) = light_grid%counts(2)
        whole = product(light_grid%counts)
        ! Ein kleines Gitter wird als Ganzes behandelt: alle Messpunkte reihum, alle weich nachgeführt.
        if (whole <= SMALL_GRID) then
            low = 1
            high = light_grid%counts
        end if
        span = high - low + 1
        total = product(span)
        count = min(CARD_FACTOR * relight_budget, total)
        if (count <= 0) return

        ! Der größere Teil des Budgets geht reihum durch den Bereich um die Kamera, der Rest reihum durch das ganze
        ! Gitter: So bleibt auch Entferntes, das man sieht, nicht auf seinem Anfangswert stehen.
        far_count = min(max(1, count / FAR_SHARE), whole)
        if (whole <= SMALL_GRID) far_count = 0
        near_count = count - far_count
        relight_round = relight_round + 1
        sky = current_sky()
        call collect_dynamic_lamps(sky)

        pace%low = low
        pace%span = span
        pace%near_cursor = relight_cursor
        pace%near_count = near_count
        pace%far_cursor = relight_far_cursor
        pace%far_count = far_count
        pace%buried_factor = BURIED_FACTOR
        pace%ease = EASE
        pace%frame = relight_round
        call light_card%step(light_grid, light_voxels, sky, pace, done, light_buried)
        if (done) then
            relight_cursor = modulo(relight_cursor + near_count, total)
            relight_far_cursor = modulo(relight_far_cursor + far_count, whole)
            return
        end if
        print '(a)', "Indirektes Licht: Die Grafikkarte rechnet es nicht; es bleibt stehen."
        light_on_card = .false.
        ! Nach einem Rücken steht der Stand der Karte an anderen Plätzen; erst zurückholen.
        call light_card%fetch(light_grid, light_buried)
        call light_card%forget()
    end subroutine engine_relight

end module engine_light
