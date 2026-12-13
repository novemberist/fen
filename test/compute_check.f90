! Area: render
! Prüfung der Schnittstelle zu Compute-Shadern (src/render/compute.f90) auf einer echten Grafikkarte, mit zwei Kernen:
! Der erste rechnet für eine Million Partikel sechzig Schritte in einem Buffer (dieselbe Formel wie move_kernel in
! effects.f90) und wird mit derselben Rechnung auf der CPU verglichen, samt den Zeiten beider Wege. Der zweite schreibt
! in eine Textur mit drei Dimensionen und liest dabei eine zweite mit Sampler, einen Buffer und einen Uniform-Block:
! alles, was das Licht an Messpunkten später braucht. Der dritte und vierte prüfen, was die Umgebungsverdeckung im
! Bildraum (src/render/occlusion_cortao.f90) braucht: dieselbe 2D-Textur auf fünf Mip-Stufen in einem Lauf beschreiben,
! R8_UNORM als Speicherbild, Bitmuster in R32_FLOAT mit Mips und R16_UNORM in 3D mit Sampler lesen (SDL3 GPU lässt
! Ganzzahlformate nicht mit Sampler zu; mit Prüfschicht bricht das Anlegen ab, ohne läse die Karte auf Stufe 0 nur 0).
! Braucht eine Grafikkarte mit Vulkan.
program compute_check
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int8_t, c_int16_t, c_int32_t, c_loc, c_ptr, &
        c_sizeof
    use, intrinsic :: iso_fortran_env, only: int64
    use :: compute
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_init, only: SDL_INIT_VIDEO, sdl_init, sdl_quit
    use :: sdl3_stdinc, only: f_c_str
    implicit none

    integer, parameter :: COUNT = 1048576, STEPS = 60, GROUP = 256, SIDE = 18
    real(c_float), parameter :: DT = 1.0_c_float / 60.0_c_float

    type, bind(C) :: step_uniforms
        real(c_float) :: air(4)
        real(c_float) :: forces(4)
    end type step_uniforms

    type, bind(C) :: shift_uniforms
        real(c_float) :: offset(4)
    end type shift_uniforms

    real(c_float), allocatable, target :: start(:, :), on_cpu(:, :), on_gpu(:, :)
    real(c_float), allocatable :: source(:, :, :, :), written(:, :, :, :), expected(:, :, :, :)
    real(c_float), allocatable :: flat(:)
    real(c_float) :: factors(8)
    type(step_uniforms), target :: uniforms
    type(shift_uniforms), target :: shift
    type(compute_kernel) :: mover, painter, level_writer, level_reader
    type(compute_bindings) :: bound
    type(sdl_gpu_sampler_create_info) :: sampler_info
    type(c_ptr) :: device, particles, commands, volume_in, volume_out, factor_buffer, sampler
    integer(int64) :: started, finished, rate
    real :: gpu_seconds, cpu_seconds, worst
    integer :: failures, s, i, j, k
    logical(c_bool) :: done
    logical :: ok

    failures = 0
    if (.not. sdl_init(SDL_INIT_VIDEO)) call give_up("SDL_Init")
    device = sdl_create_gpu_device(SDL_GPU_SHADERFORMAT_SPIRV, .false._c_bool, f_c_str("vulkan"))
    if (.not. c_associated(device)) call give_up("SDL_CreateGPUDevice")

    ! --- Erster Kern: Partikel in einem Buffer ---
    call mover%load(device, "build/shaders/probe_particles.comp.spv", [GROUP, 1, 1], ok, write_buffers=1, uniforms=1)
    call check("der Kern für Partikel lässt sich laden", ok .and. mover%ready())
    if (.not. ok) call give_up("Compute-Pipeline")
    call check("eine Gruppe mehr, wenn es nicht aufgeht", all(mover%groups_for([1000, 1, 1]) == [4, 1, 1]) &
               .and. all(mover%groups_for([COUNT, 1, 1]) == [COUNT / GROUP, 1, 1]))

    ! Je Partikel acht Zahlen (Ort, Alter, Geschwindigkeit, Lebensdauer), nach einer festen Regel belegt.
    allocate (start(8, COUNT), on_cpu(8, COUNT), on_gpu(8, COUNT))
    do s = 1, COUNT
        start(:, s) = [real(mod(s, 97), c_float), 10.0_c_float + real(mod(s, 13), c_float), real(mod(s, 53), c_float), &
                       0.0_c_float, real(mod(s, 7) - 3, c_float), -real(mod(s, 5), c_float), real(mod(s, 11) - 5, c_float), &
                       5.0_c_float]
    end do
    uniforms%air = [3.0_c_float, 0.0_c_float, 1.0_c_float, DT]
    uniforms%forces = [1.0_c_float, 0.4_c_float, 0.0_c_float, 0.0_c_float]
    particles = storage_buffer(device, 8 * COUNT)
    ! Als flache Reihe vom Heap: Acht Millionen Zahlen als Zwischenwert sprengten den Stack.
    allocate (flat(8 * COUNT))
    flat = reshape(start, [8 * COUNT])
    call upload_floats(device, particles, flat)
    done = sdl_wait_for_gpu_idle(device)

    ! Sechzig Schritte auf der GPU, in einem Auftrag; gemessen, bis die Karte fertig ist.
    bound%write_buffers(1) = particles
    call system_clock(started, rate)
    commands = sdl_acquire_gpu_command_buffer(device)
    do s = 1, STEPS
        call mover%run(commands, bound, mover%groups_for([COUNT, 1, 1]), c_loc(uniforms), int(c_sizeof(uniforms)))
    end do
    done = sdl_submit_gpu_command_buffer(commands)
    done = sdl_wait_for_gpu_idle(device)
    call system_clock(finished)
    gpu_seconds = real(finished - started) / real(rate)

    ! Dieselben Schritte auf der CPU.
    on_cpu = start
    call system_clock(started)
    do s = 1, STEPS
        call move(on_cpu, uniforms%air(1:3), uniforms%forces(1), uniforms%forces(2))
    end do
    call system_clock(finished)
    cpu_seconds = real(finished - started) / real(rate)

    call system_clock(started)
    call download_buffer(on_gpu)
    call system_clock(finished)
    worst = maxval(abs(on_gpu - on_cpu) / (1.0 + abs(on_cpu)))
    call check("das Alter jedes Partikels ist nach sechzig Schritten eine Sekunde", &
               maxval(abs(on_gpu(4, :) - 1.0_c_float)) < 1.0e-4)
    call check("GPU und CPU kommen auf dasselbe (bis auf Rundung)", worst < 1.0e-3)
    call check("die Partikel haben sich bewegt", maxval(abs(on_gpu(1:3, :) - start(1:3, :))) > 1.0)
    print '(a, i0, a, i0, a)', "compute_check: ", COUNT, " Partikel, ", STEPS, " Schritte"
    print '(a, f8.2, a, f8.2, a)', "compute_check: GPU ", 1.0e3 * gpu_seconds, " ms, CPU (ein Kern) ", 1.0e3 * cpu_seconds, " ms"
    print '(a, f8.2, a, es9.2)', "compute_check: Herunterladen ", 1.0e3 * real(finished - started) / real(rate), &
        " ms, größte Abweichung ", worst

    ! --- Zweiter Kern: in eine Textur mit drei Dimensionen schreiben ---
    ! Die Kanten sind kein Vielfaches der Gruppengröße 4: Der Kern muss am Rand selbst aufhören.
    call painter%load(device, "build/shaders/probe_volume.comp.spv", [4, 4, 4], ok, samplers=1, read_buffers=1, &
                      write_textures=1, uniforms=1)
    call check("der Kern für Texturen lässt sich laden", ok)
    if (.not. ok) call give_up("Compute-Pipeline (Textur)")
    allocate (source(4, SIDE, SIDE, SIDE), written(4, SIDE, SIDE, SIDE), expected(4, SIDE, SIDE, SIDE))
    factors = [2.0_c_float, 3.0_c_float, 4.0_c_float, 5.0_c_float, -1.0_c_float, 0.5_c_float, 0.25_c_float, 10.0_c_float]
    shift%offset = [100.0_c_float, 200.0_c_float, 300.0_c_float, 400.0_c_float]
    do k = 1, SIDE
        do j = 1, SIDE
            do i = 1, SIDE
                source(:, i, j, k) = real([i, 10 * j, 100 * k, i + j + k], c_float)
                ! Der Faktor wechselt mit der Tiefe: gerade Schichten (ab 0) den ersten Satz, ungerade den zweiten.
                expected(:, i, j, k) = source(:, i, j, k) * factors(4 * mod(k - 1, 2) + 1:4 * mod(k - 1, 2) + 4) + shift%offset
            end do
        end do
    end do
    volume_in = storage_texture(device, [SIDE, SIDE, SIDE])
    volume_out = storage_texture(device, [SIDE, SIDE, SIDE])
    factor_buffer = storage_buffer(device, size(factors))
    sampler_info%min_filter = SDL_GPU_FILTER_LINEAR
    sampler_info%mag_filter = SDL_GPU_FILTER_LINEAR
    sampler_info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
    sampler_info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
    sampler_info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
    sampler = sdl_create_gpu_sampler(device, sampler_info)
    call check("Texturen, Buffer und Sampler lassen sich anlegen", c_associated(volume_in) .and. c_associated(volume_out) &
               .and. c_associated(factor_buffer) .and. c_associated(sampler))
    call upload_volume(device, volume_in, source)
    call upload_floats(device, factor_buffer, factors)
    bound = compute_bindings()
    bound%sampled(1) = volume_in
    bound%samplers(1) = sampler
    bound%read_buffers(1) = factor_buffer
    bound%write_textures(1) = volume_out
    commands = sdl_acquire_gpu_command_buffer(device)
    call painter%run(commands, bound, painter%groups_for([SIDE, SIDE, SIDE]), c_loc(shift), int(c_sizeof(shift)))
    done = sdl_submit_gpu_command_buffer(commands)
    call download_volume(device, volume_out, written)
    call check("jede Stelle der Textur trägt Quelle mal Faktor plus Versatz", maxval(abs(written - expected)) < 1.0e-2)
    call check("auch die letzte Stelle am Rand ist beschrieben", all(abs(written(:, SIDE, SIDE, SIDE) &
                                                                       - expected(:, SIDE, SIDE, SIDE)) < 1.0e-2))

    call check_extension_formats()

    call sdl_release_gpu_sampler(device, sampler)
    call sdl_release_gpu_texture(device, volume_in)
    call sdl_release_gpu_texture(device, volume_out)
    call sdl_release_gpu_buffer(device, factor_buffer)
    call sdl_release_gpu_buffer(device, particles)
    call painter%release(device)
    call mover%release(device)
    call sdl_destroy_gpu_device(device)
    call sdl_quit()
    if (failures == 0) then
        print '(a)', "compute_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "compute_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    ! Dritter und vierter Kern: was die Umgebungsverdeckung im Bildraum (src/render/occlusion_cortao.f90) von SDL3 GPU
    ! braucht. Eigene Probe-Shader (shaders/probe_cortao_write.comp, probe_cortao_read.comp).
    subroutine check_extension_formats()
        integer, parameter :: W = 40, H = 24, LEVELS = 5, TX = 6, TY = 8, TZ = 2
        type(c_ptr) :: levels_texture, mask, table, results, nearest
        type(compute_bindings) :: writes, reads
        type(sdl_gpu_sampler_create_info) :: info
        integer(c_int8_t), allocatable :: bytes(:), table_bytes(:)
        integer(c_int32_t), allocatable :: words(:)
        integer(c_int16_t) :: entries(TX, TY, TZ)
        real(c_float) :: found(14)
        integer(c_int32_t) :: got(14), want(14)
        integer :: level, x, y, z, lw, lh, wrong
        logical :: loaded, fetched

        levels_texture = storage_texture(device, [W, H, 1], SDL_GPU_TEXTUREFORMAT_R32_FLOAT, LEVELS, flat=.true.)
        mask = storage_texture(device, [W, H, 1], SDL_GPU_TEXTUREFORMAT_R8_UNORM, flat=.true.)
        table = sampled_texture(device, [TX, TY, TZ], SDL_GPU_TEXTUREFORMAT_R16_UNORM)
        results = storage_buffer(device, 14)
        call check("Verdeckung: R32_FLOAT mit Mips, R8_UNORM als Speicherbild und R16_UNORM in 3D lassen sich anlegen", &
                   c_associated(levels_texture) .and. c_associated(mask) .and. c_associated(table) &
                   .and. c_associated(results))
        if (.not. (c_associated(levels_texture) .and. c_associated(mask) .and. c_associated(table))) return

        call level_writer%load(device, "build/shaders/probe_cortao_write.comp.spv", [8, 8, 1], loaded, write_textures=6)
        call check("Verdeckung: der Kern für mehrere Mip-Stufen lässt sich laden", loaded)
        if (.not. loaded) return
        writes%write_textures(1:LEVELS) = levels_texture
        do level = 1, LEVELS
            writes%write_mips(level) = level - 1
        end do
        writes%write_textures(6) = mask
        commands = sdl_acquire_gpu_command_buffer(device)
        call level_writer%run(commands, writes, level_writer%groups_for([W, H, 1]))
        done = sdl_submit_gpu_command_buffer(commands)

        ! Jede Stufe zurückholen und jede Stelle prüfen.
        wrong = 0
        do level = 0, LEVELS - 1
            lw = max(W / 2**level, 1)
            lh = max(H / 2**level, 1)
            allocate (bytes(4 * lw * lh))
            call download_texture_bytes(device, levels_texture, bytes, [lw, lh, 1], fetched, level)
            if (.not. fetched) wrong = wrong + lw * lh
            words = transfer(bytes, 0_c_int32_t, lw * lh)
            do y = 0, lh - 1
                do x = 0, lw - 1
                    if (words(1 + x + lw * y) /= ior(ishft(1, 30), ior(ishft(level, 24), ior(ishft(x, 12), y)))) &
                        wrong = wrong + 1
                end do
            end do
            deallocate (bytes)
        end do
        call check("Verdeckung: dieselbe Textur auf fünf Mip-Stufen in einem Lauf beschrieben", wrong == 0)
        allocate (bytes(W * H))
        call download_texture_bytes(device, mask, bytes, [W, H, 1], fetched)
        wrong = 0
        if (.not. fetched) wrong = W * H
        do y = 0, H - 1
            do x = 0, W - 1
                if (int(bytes(1 + x + W * y)) /= x) wrong = wrong + 1
            end do
        end do
        call check("Verdeckung: R8_UNORM als Speicherbild beschrieben", wrong == 0)

        ! Lesen mit Sampler: nächster Nachbar, Stufen ohne Grenze nach oben.
        do z = 1, TZ
            do y = 1, TY
                do x = 1, TX
                    entries(x, y, z) = int((x - 1) + 10 * (y - 1) + 100 * (z - 1) + 40000, c_int16_t)
                end do
            end do
        end do
        table_bytes = transfer(reshape(entries, [TX * TY * TZ]), [0_c_int8_t], 2 * TX * TY * TZ)
        call upload_texture_bytes(device, table, table_bytes, [TX, TY, TZ], loaded)
        call check("Verdeckung: R16_UNORM in 3D hochgeladen", loaded)
        info%min_filter = SDL_GPU_FILTER_NEAREST
        info%mag_filter = SDL_GPU_FILTER_NEAREST
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%max_lod = 1000.0_c_float
        nearest = sdl_create_gpu_sampler(device, info)
        call level_reader%load(device, "build/shaders/probe_cortao_read.comp.spv", [1, 1, 1], loaded, samplers=2, &
                               write_buffers=1)
        call check("Verdeckung: der Kern für Ganzzahltexturen mit Sampler lässt sich laden", loaded)
        if (.not. loaded) return
        reads%sampled(1) = levels_texture
        reads%samplers(1) = nearest
        reads%sampled(2) = table
        reads%samplers(2) = nearest
        reads%write_buffers(1) = results
        commands = sdl_acquire_gpu_command_buffer(device)
        call level_reader%run(commands, reads, [1, 1, 1])
        done = sdl_submit_gpu_command_buffer(commands)
        call download_floats(device, results, found)
        got = transfer(found, 0_c_int32_t, 14)
        do level = 0, LEVELS - 1
            want(level + 1) = ior(ishft(1, 30), ior(ishft(level, 24), ishft(1, 12)))
        end do
        want(6:9) = ior(ishft(1, 30), [40000, 40005, 40070, 40123])
        want(10:11) = want(1)
        want(12) = ior(ishft(1, 30), ior(ishft(5, 12), 3))
        want(13) = want(12)
        want(14) = ior(ishft(1, 30), ior(ishft(17, 12), 9))
        call check("Verdeckung: Bitmuster in R32_FLOAT je Mip-Stufe mit Sampler gelesen", &
                   all(got(1:5) == want(1:5)) .and. all(got(10:14) == want(10:14)))
        call check("Verdeckung: R16_UNORM in 3D mit Sampler als Ganzzahl gelesen", all(got(6:9) == want(6:9)))
        if (any(got /= want)) print '(a, 14(1x, z0))', "compute_check: Verdeckung gelesen", got

        call sdl_release_gpu_sampler(device, nearest)
        call sdl_release_gpu_texture(device, levels_texture)
        call sdl_release_gpu_texture(device, mask)
        call sdl_release_gpu_texture(device, table)
        call sdl_release_gpu_buffer(device, results)
        call level_writer%release(device)
        call level_reader%release(device)
    end subroutine check_extension_formats

    ! Holt die Partikel zurück (als flache Reihe, wie sie im Buffer stehen).
    subroutine download_buffer(values)
        real(c_float), intent(out) :: values(:, :)

        call download_floats(device, particles, flat)
        values = reshape(flat, shape(values))
    end subroutine download_buffer

    ! Ein Schritt für alle Partikel, wie move_kernel in effects.f90.
    pure subroutine move(values, air, gravity, drag)
        real(c_float), contiguous, intent(inout) :: values(:, :)
        real(c_float), intent(in) :: air(3), gravity, drag

        real(c_float) :: slow
        integer :: n

        slow = max(0.0_c_float, 1.0_c_float - drag * DT)
        do concurrent (n = 1:size(values, 2))
            values(5, n) = air(1) + (values(5, n) - air(1)) * slow
            values(6, n) = (values(6, n) - 9.81_c_float * gravity * DT) * slow
            values(7, n) = air(3) + (values(7, n) - air(3)) * slow
            values(1:3, n) = values(1:3, n) + values(5:7, n) * DT
            values(4, n) = values(4, n) + DT
        end do
    end subroutine move

    subroutine give_up(what)
        character(len=*), intent(in) :: what

        print '(4a)', "compute_check: ", what, ": ", sdl_get_error()
        error stop 1
    end subroutine give_up

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program compute_check
