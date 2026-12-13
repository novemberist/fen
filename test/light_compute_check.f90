! Area: light
! Prüfung des indirekten Lichts auf der Grafikkarte (src/render/light_compute.f90) gegen die Rechnung auf der CPU
! (relight_probes): ein Raum mit Boden, Wand und Kiste unter Sonne und Himmel, ein Gitter von Messpunkten, das auch
! unter den Boden und in die Kiste reicht. Beide Wege laufen, bis das Licht steht, und müssen dann dasselbe melden. Dazu
! die Zeiten beider Wege für eine Runde über alle Messpunkte. Braucht eine Grafikkarte mit Vulkan.
program light_compute_check
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int8_t, c_int32_t, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    use :: light_compute
    use :: light_field
    use :: light_sun, only: sun_scene, sun_layer
    use :: light_probes, only: probe_grid, field_atlas_shape, depth_mean_byte, depth_spread_byte
    use :: compute, only: download_texture_bytes
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_init, only: SDL_INIT_VIDEO, sdl_init, sdl_quit
    use :: sdl3_stdinc, only: f_c_str
    implicit none

    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, &
                                                          0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0], [4, 4])
    integer, parameter :: COUNTS(3) = [12, 6, 12], TOTAL = 12 * 6 * 12, ROUNDS = 40
    real(c_float), parameter :: ORIGIN(3) = [-11.0_c_float, -1.5_c_float, -11.0_c_float], SPACING(3) = 2.0_c_float

    type(voxel_field) :: field
    type(sun_scene) :: view
    type(sky_light) :: sky
    type(probe_grid) :: grid
    type(light_computer) :: computer
    type(relight_pace) :: pace
    type(c_ptr) :: device
    real(c_float), allocatable :: on_cpu(:, :, :, :, :), sets(:, :, :, :, :, :), fresh(:, :, :), before(:, :, :, :, :)
    logical, allocatable :: buried(:, :, :), now_buried(:), on_gpu_buried(:, :, :)
    integer, allocatable :: votes(:, :, :), list(:), set(:)
    real(c_float) :: start(3, 6), worst, typical
    character(len=:), allocatable :: error
    integer(int64) :: started, finished, rate
    real :: cpu_seconds, gpu_seconds(3)
    integer :: failures, round, entry, x, y, z, filled, mismatched, off, period, boxes
    integer, allocatable :: front(:, :), back(:, :)
    logical(c_bool) :: done
    logical :: ok

    failures = 0
    boxes = 0
    if (.not. sdl_init(SDL_INIT_VIDEO)) call give_up("SDL_Init")
    device = sdl_create_gpu_device(SDL_GPU_SHADERFORMAT_SPIRV, .false._c_bool, f_c_str("vulkan"))
    if (.not. c_associated(device)) call give_up("SDL_CreateGPUDevice")

    ! Der Raum: Boden als Platte (Oberseite bei 0, Unterseite bei -0,6), eine Wand quer und eine Kiste, alles in
    ! verschiedenen Farben; Voxel von einer halben Einheit.
    call field%init(ORIGIN - 0.5_c_float * SPACING, ORIGIN + (real(COUNTS, c_float) - 0.5_c_float) * SPACING, 0.5_c_float)
    call add_box([-10.0, -0.6, -10.0], [10.0, 0.0, 10.0], [0.6, 0.55, 0.5])
    call add_box([-0.4, 0.0, -10.0], [0.4, 5.0, 2.0], [0.8, 0.2, 0.15])
    call add_box([3.0, 0.0, 3.0], [8.0, 4.5, 8.0], [0.2, 0.5, 0.8])
    ! Eine dünne Wand (beide Seiten in einem Voxel): Ihre Rückseite (+x, zuerst trägt sich die Seite -x ein) liegt in
    ! der Sonne, so prüft der Vergleich auch die Sonnensicht der Rückseite (Art 2 + Stufe in voxel_shape.w).
    call add_box([-5.8, 0.0, 4.0], [-5.7, 3.0, 9.0], [0.7, 0.7, 0.7])

    sky%sky = .true.
    sky%zenith = [0.25_c_float, 0.45_c_float, 0.9_c_float]
    sky%horizon = [0.7_c_float, 0.75_c_float, 0.8_c_float]
    sky%ground = [0.2_c_float, 0.18_c_float, 0.15_c_float]
    sky%sun_direction = [0.5_c_float, 0.7_c_float, 0.3_c_float] / norm2([0.5_c_float, 0.7_c_float, 0.3_c_float])
    sky%sun_color = [3.0_c_float, 2.8_c_float, 2.5_c_float]
    ! Sonnensicht und Farbe der Voxel: ein ganzer Durchgang gegen die Dreiecke (light_sun), wie in engine_light.
    call view%build()
    allocate (front(field%counts(1), field%counts(2)), back(field%counts(1), field%counts(2)))
    do z = 1, field%counts(3)
        call sun_layer(field, view, sky%sun_direction, z, 1, field%counts(1), front, back)
        call field%set_surface_layer(z, front, back)
    end do
    field%sun_ready = .true.
    filled = 0
    do z = 1, field%counts(3)
        do y = 1, field%counts(2)
            do x = 1, field%counts(1)
                if (field%kind(x, y, z) == 2) then
                    if (field%back_sun([x, y, z]) > 0.3_c_float) filled = filled + 1
                end if
            end do
        end do
    end do
    call check("die dünne Wand hat besonnte Rückseiten", filled > 10)
    call check("die Sonnensicht ist gerechnet (besonnte und beschattete Voxel)", &
               count(field%sun > 0 .and. field%kind /= 0) > 100 .and. count(field%sun == -128 .and. field%kind /= 0) > 100)

    ! --- Auf der CPU, so wie engine_relight es tut: reihum ein Strahlensatz je Runde, Mittel über die Sätze, über
    ! steckende Messpunkte entscheidet die Mehrheit der Sätze. ---
    start = 0.3_c_float
    allocate (on_cpu(3, 6, COUNTS(1), COUNTS(2), COUNTS(3)), sets(3, 6, RAY_SETS, COUNTS(1), COUNTS(2), COUNTS(3)))
    allocate (before, mold=on_cpu)
    allocate (buried(COUNTS(1), COUNTS(2), COUNTS(3)), votes(COUNTS(1), COUNTS(2), COUNTS(3)))
    allocate (on_gpu_buried, mold=buried)
    allocate (list(TOTAL), set(TOTAL), fresh(3, 6, TOTAL), now_buried(TOTAL))
    on_cpu = 0.3_c_float
    sets = 0.0_c_float
    buried = .false.
    votes = 0
    list = [(entry, entry=1, TOTAL)]
    call system_clock(started, rate)
    do round = 0, RAY_SETS * ROUNDS - 1
        set = modulo(round, RAY_SETS)
        before = on_cpu
        call relight_probes(field, sky, ORIGIN, SPACING, before, buried, list, set, fresh, now_buried)
        filled = min(round + 1, RAY_SETS)
        entry = 0
        do z = 1, COUNTS(3)
            do y = 1, COUNTS(2)
                do x = 1, COUNTS(1)
                    entry = entry + 1
                    votes(x, y, z) = merge(ibset(votes(x, y, z), set(entry)), ibclr(votes(x, y, z), set(entry)), now_buried(entry))
                    if (buried(x, y, z)) then
                        sets(:, :, :, x, y, z) = spread(fresh(:, :, entry), 3, RAY_SETS)
                    else
                        sets(:, :, set(entry) + 1, x, y, z) = fresh(:, :, entry)
                    end if
                    buried(x, y, z) = 2 * popcnt(votes(x, y, z)) >= filled
                    on_cpu(:, :, x, y, z) = sum(sets(:, :, :filled, x, y, z), dim=3) / real(filled, c_float)
                end do
            end do
        end do
    end do
    call system_clock(finished)
    cpu_seconds = real(finished - started) / real(rate) / real(ROUNDS)
    call check("auf der CPU stecken Messpunkte in Wand und Kiste", count(buried) >= 20 .and. count(buried) < TOTAL / 2)

    ! --- Auf der Grafikkarte: jeder Messpunkt in jedem Bild, ohne Gleiten. ---
    ok = grid%init(device)
    call check("das Gitter lässt sich anlegen", ok)
    call grid%create(COUNTS, ORIGIN, SPACING, start, error)
    call check("mit einer Textur, in die ein Compute-Shader schreiben darf", len(error) == 0)
    if (len(error) > 0) call give_up(error)
    call computer%init(device, ok)
    call check("der Kern lässt sich laden", ok)
    if (.not. ok) call give_up("Kern")
    call check("Gitter und Voxel passen auf die Karte", computer%usable(grid, field))
    pace%ease = 1.0_c_float
    pace%buried_factor = 1
    pace%span = COUNTS
    pace%near_count = TOTAL
    do round = 1, ROUNDS
        pace%frame = round
        call computer%step(grid, field, sky, pace, ok)
        if (.not. ok) exit
    end do
    call check("die Runden laufen", ok)
    call check("danach gelten die Voxel als übertragen", any(field%dirty_low > field%dirty_high))
    call computer%fetch(grid, on_gpu_buried)

    mismatched = count(buried .neqv. on_gpu_buried)
    call check("beide Wege sind sich einig, welche Messpunkte stecken", mismatched == 0)
    worst = maxval(abs(grid%values - on_cpu))
    typical = sum(abs(grid%values - on_cpu)) / real(size(on_cpu))
    print '(a, i0, a, es9.2, a, es9.2, a, f0.3)', "Messpunkte: ", TOTAL, ", größte Abweichung ", worst, ", mittlere ", typical, &
        ", hellster Wert ", maxval(on_cpu)
    call check("das Licht ist nicht überall dasselbe (die Szene wirkt)", maxval(on_cpu) > 2.0_c_float * minval(on_cpu) + 0.1_c_float)
    ! Exakt gleich wird es nicht: Wo ein Strahl genau auf eine Voxelkante trifft, entscheidet die letzte Stelle der
    ! Rechnung, in welches Voxel er fällt, und die Karte rundet anders. Das betrifft einzelne Strahlen weniger Messpunkte.
    off = count(maxval(maxval(abs(grid%values - on_cpu), dim=1), dim=1) > 1.0e-2_c_float)
    call check("beide Wege melden im Mittel dasselbe Licht", typical < 5.0e-4_c_float)
    call check("nur einzelne Messpunkte weichen merklich ab, und keiner weit", off <= TOTAL / 50 .and. worst < 0.1_c_float)

    ! Weitere Runden bei stehendem Licht ändern nichts mehr: Das Bild steht still. Eingeschwungen kann die Rundung in
    ! einen Zyklus aus zwei Werten fallen, die sich in der letzten Stelle unterscheiden (mit der Sonnensicht aus GI-2 an
    ! 89 von 15.552 Werten, 6e-7 bei 1,9); nach zwei Runden steht dann exakt derselbe Wert, und nichts wandert.
    before = grid%values
    pace%frame = ROUNDS + 1
    call computer%step(grid, field, sky, pace, ok)
    call computer%fetch(grid)
    call check("bei stehendem Licht wechselt eine Runde höchstens die letzte Stelle", &
               all(abs(before - grid%values) <= 1.0e-6_c_float * max(abs(before), 1.0_c_float)))
    pace%frame = ROUNDS + 2
    call computer%step(grid, field, sky, pace, ok)
    call computer%fetch(grid)
    call check("bei stehendem Licht steht das Ergebnis nach zwei Runden exakt still", all(before == grid%values))

    ! Über mehrere Bilder verteilt, wie die Engine es tut: ein Stück einer Runde durch einen Quader in der Mitte
    ! und ein Stück einer zweiten durchs ganze Gitter. Am Ende steht dasselbe wie mit allen in jedem Bild.
    sky%sun_color = 0.5_c_float * sky%sun_color
    pace%low = [3, 1, 4]
    pace%span = [6, COUNTS(2), 5]
    pace%near_count = 50
    pace%far_count = 70
    do round = 1, 12 * ROUNDS
        pace%frame = pace%frame + 1
        call computer%step(grid, field, sky, pace, ok)
        pace%near_cursor = modulo(pace%near_cursor + pace%near_count, product(pace%span))
        pace%far_cursor = modulo(pace%far_cursor + pace%far_count, TOTAL)
    end do
    call computer%fetch(grid)
    before = grid%values
    pace%low = 1
    pace%span = COUNTS
    pace%near_cursor = 0
    pace%near_count = TOTAL
    pace%far_count = 0
    do round = 1, ROUNDS
        pace%frame = pace%frame + 1
        call computer%step(grid, field, sky, pace, ok)
    end do
    call computer%fetch(grid)
    call check("verteilt über mehrere Bilder kommt dasselbe heraus", maxval(abs(before - grid%values)) < 1.0e-4_c_float)
    call check("und die halbe Sonne ist angekommen", maxval(grid%values) < 0.8_c_float * maxval(on_cpu))

    ! Zeiten: eine Runde über alle Messpunkte, ein Sechzehntel davon und ein Bild, in dem keiner rechnet (was das
    ! Weiterreichen und Nachführen allein kostet).
    do period = 1, 3
        pace%near_count = merge(TOTAL, merge(TOTAL / 16, 0, period == 2), period == 1)
        done = sdl_wait_for_gpu_idle(device)
        call system_clock(started)
        do round = 1, 20
            pace%frame = pace%frame + 1
            call computer%step(grid, field, sky, pace, ok)
        end do
        done = sdl_wait_for_gpu_idle(device)
        call system_clock(finished)
        gpu_seconds(period) = real(finished - started) / real(rate) / 20.0
    end do
    print '(a, i0, a, f0.2, a, 3(f0.2, a))', "Eine Runde (", TOTAL * RAYS_PER_TURN, " Strahlen): CPU auf einem Kern ", &
        1000.0 * cpu_seconds, " ms, Grafikkarte ", 1000.0 * gpu_seconds(1), " ms; ein Sechzehntel ", 1000.0 * gpu_seconds(2), &
        " ms, keiner ", 1000.0 * gpu_seconds(3), " ms"

    call check_lamps()
    call check_atlas_upload()

    call computer%destroy()
    call grid%destroy()
    call sdl_destroy_gpu_device(device)
    call sdl_quit()
    if (failures > 0) then
        print '(a, i0, a)', "light_compute_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "light_compute_check: alle Prüfungen bestanden"

contains

    subroutine check_atlas_upload()
        integer, parameter :: ATLAS_COUNTS(3) = [228, 57, 1]
        integer, parameter :: SLOTS(*) = [110, 111, 112, 113, 114, 115, 12765, 12766, 12767, 12768, 12769, 12770, 12771]
        type(probe_grid) :: atlas
        integer(c_int8_t), allocatable :: updates(:), full(:)
        character(len=:), allocatable :: problem
        integer :: extent(3), slot, x, y
        logical :: read_updates, read_full

        if (.not. atlas%init(device)) call give_up("Tiefenatlas anlegen")
        call atlas%create(ATLAS_COUNTS, [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                          [1.0_c_float, 1.0_c_float, 1.0_c_float], start, problem)
        if (len(problem) > 0) call give_up(problem)
        call atlas%start_depth()
        atlas%field_wanted = .true.
        call atlas%settle_field()
        if (.not. atlas%field_shown) call give_up("Tiefenatlas hochladen")

        do slot = 1, size(SLOTS)
            x = modulo(SLOTS(slot), ATLAS_COUNTS(1)) + 1
            y = SLOTS(slot) / ATLAS_COUNTS(1) + 1
            atlas%depth(1, :, x, y, 1) = depth_mean_byte(0.1_c_float * slot, atlas%depth_limit)
            atlas%depth(2, :, x, y, 1) = depth_spread_byte(0.2_c_float * slot, atlas%depth_limit)
            atlas%stuck(x, y, 1) = modulo(slot, 2) == 0
            call atlas%mark_field(x, y, 1)
        end do
        call atlas%settle_field()
        extent = field_atlas_shape(ATLAS_COUNTS)
        allocate (updates(4 * product(extent)), full(4 * product(extent)))
        call download_texture_bytes(device, atlas%field_texture, updates, extent, read_updates)
        atlas%field_wanted = .false.
        call atlas%settle_field()
        atlas%field_wanted = .true.
        call atlas%settle_field()
        if (.not. atlas%field_shown) call give_up("Tiefenatlas neu hochladen")
        call download_texture_bytes(device, atlas%field_texture, full, extent, read_full)
        call check("Tiefenatlas: beide Stände lassen sich zurücklesen", read_updates .and. read_full)
        if (read_updates .and. read_full) then
            call check("Tiefenatlas: Teilupload am Zeilen- und Schichtumbruch entspricht Vollupload", all(updates == full))
        end if
        call atlas%destroy()
    end subroutine check_atlas_upload

    subroutine check_lamps()
        integer :: variant, sample_set
        type(sky_light) :: lamp_sky
        real(c_float) :: expected(3, 6, TOTAL), tolerance
        character(len=120) :: label

        lamp_sky%sun_color = 0
        lamp_sky%lamps(:, 1, 1) = [-4.0, 3.0, 0.0, 8.0]
        lamp_sky%lamps(:, 2, 1) = [5.0, 4.0, 3.0, 0.9]
        pace%near_count = TOTAL
        pace%near_cursor = 0
        pace%far_count = 0
        pace%low = 1
        pace%span = COUNTS
        pace%frame = 1
        buried = .false.
        before = 0
        do variant = 1, 7
            lamp_sky%lamp_count = 1
            lamp_sky%lamps(:, 3, 1) = 0
            lamp_sky%lamps(:, 4, 1) = 0
            lamp_sky%lamps(:, 1, 1) = [-4.0, 3.0, 0.0, 8.0]
            if (variant == 2) lamp_sky%lamps(1, 1, 1) = 4.0_c_float
            if (variant == 3) lamp_sky%lamps(:, 3, 1) = [0.0, 1.0, 0.0, 0.8]
            if (variant == 4) lamp_sky%lamp_count = 0
            ! Abfallkurve smooth und Einfallswinkel aus erreichen CPU und GPU gleich.
            if (variant == 5) lamp_sky%lamps(1, 4, 1) = 2.0_c_float
            if (variant == 6) lamp_sky%lamps(1, 4, 1) = 1.0_c_float
            ! Eine Röhre von (-4,3,0) nach (-4,3,6) (Kennzeichen Bit 8, Ende in den freien Plätzen).
            if (variant == 7) then
                lamp_sky%lamps(1, 4, 1) = 8.0_c_float
                lamp_sky%lamps(2:4, 4, 1) = [-4.0_c_float, 3.0_c_float, 6.0_c_float]
            end if
            expected = 0
            do sample_set = 0, RAY_SETS-1
                set = sample_set
                call relight_probes(field, lamp_sky, ORIGIN, SPACING, before, buried, list, set, fresh, now_buried)
                expected = expected + fresh / real(RAY_SETS, c_float)
            end do
            call computer%forget()
            grid%values = 0
            call computer%step(grid, field, lamp_sky, pace, ok, buried)
            call check("Lampenrunde auf der GPU läuft", ok)
            call computer%fetch(grid)
            typical = sum(abs(reshape(grid%values, [3, 6, TOTAL]) - expected)) / real(size(expected))
            ! Abfallkurve smooth (Fall 5) reicht weiter als 1/(1+d²): An den Voxelkanten, an denen CPU und GPU einen
            ! Strahl durch Rundung anders brechen, wiegt der Unterschied deshalb mehr; die Grenze ist entsprechend
            ! weiter, die Formel selbst ist dieselbe.
            tolerance = merge(2.0e-3_c_float, 5.0e-4_c_float, variant == 5)
            write (label, '(a, i0, a, es9.2)') "Lampen (Fall ", variant, "): CPU und GPU stimmen im Mittel überein, Abweichung ", typical
            call check(trim(label), typical < tolerance)
            if (variant == 4) call check("GPU ohne Lampen bleibt exakt dunkel", all(grid%values == 0))
        end do
    end subroutine check_lamps

    ! Trägt einen Quader mit Außenseiten in der Farbe color in die Voxel ein.
    subroutine add_box(low, high, color)
        real, intent(in) :: low(3), high(3), color(3)

        ! Je Seite vier Ecken (Bits: x, y, z oben), von außen gegen den Uhrzeigersinn.
        integer, parameter :: SIDES(4, 6) = reshape([0, 4, 6, 2, 1, 3, 7, 5, 0, 1, 5, 4, 2, 6, 7, 3, 0, 2, 3, 1, 4, 5, 7, 6], [4, 6])
        real(c_float) :: corners(3, 8)
        integer(c_int32_t) :: indices(36)
        integer :: corner, side

        do corner = 0, 7
            corners(:, corner + 1) = real([merge(high(1), low(1), btest(corner, 0)), merge(high(2), low(2), btest(corner, 1)), &
                                           merge(high(3), low(3), btest(corner, 2))], c_float)
        end do
        do side = 1, 6
            indices(6 * side - 5:6 * side) = int([SIDES(1, side), SIDES(2, side), SIDES(3, side), &
                                                  SIDES(1, side), SIDES(3, side), SIDES(4, side)], c_int32_t)
        end do
        call field%add_triangles(corners, indices, IDENTITY, real(color, c_float))
        boxes = boxes + 1
        call view%ensure_shapes(boxes)
        call view%shapes(boxes)%add(corners, indices, IDENTITY, 1)
        call view%shapes(boxes)%build()
        call view%add_instance(boxes, IDENTITY)
    end subroutine add_box

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

    subroutine give_up(what)
        character(len=*), intent(in) :: what

        print '(4a)', "light_compute_check: ", what, ": ", sdl_get_error()
        error stop 1
    end subroutine give_up

end program light_compute_check
