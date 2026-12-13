! Indirektes Licht zur Laufzeit auf der Grafikkarte: Die Voxel der festen Geometrie (light_field) liegen dort als zwei
! Texturen, das Licht der Messpunkte als zwei weitere. Je Bild laufen zwei Kerne: Der erste verfolgt die Strahlen der
! Messpunkte, die an der Reihe sind, je Strahl eine Recheneinheit (shaders/relight_rays.comp); der zweite sammelt
! sie je Messpunkt, liest dabei die eine Textur des Lichts und schreibt die andere, und führt die Textur nach, die
! der Szenen-Shader liest (shaders/relight_gather.comp). Nichts davon kommt je Bild zurück in den Hauptspeicher:
! fetch holt den Stand nur für Prüfungen und wenn das Rücken auf der Karte scheitert.
! Die Rechnung ist die von relight_probes; was anders läuft (alle Strahlensätze eines Messpunkts im selben Bild),
! steht im Kopf von relight_gather.comp.
module light_compute
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_f_pointer, c_float, c_int, c_int8_t, c_int16_t, c_int32_t, &
        c_loc, c_null_ptr, c_ptr, c_sizeof
    use :: compute, only: compute_bindings, compute_kernel, download_volume, download_half_volume, storage_buffer, storage_texture, &
        upload_volume, upload_floats, copy_texture_region
    use :: light_field, only: MAX_RELIGHT_LAMPS, RAY_SETS, RAYS_PER_PROBE, sky_light, voxel_field, TWO_SIDED, &
        BACK_SUN_STEPS
    use :: light_probes, only: probe_grid, to_half
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    use :: sdl3_stdinc, only: uint32
    implicit none
    private

    public :: light_computer, relight_pace

    ! Strahlen je Messpunkt und Bild: alle Sätze auf einmal (RAYS in shaders/relight.glsl).
    integer, parameter, public :: RAYS_PER_TURN = RAYS_PER_PROBE * RAY_SETS
    ! Größer darf eine Textur mit drei Dimensionen je Achse nicht sein, damit dieser Weg gilt.
    integer, parameter :: LARGEST_SIDE = 2048
    integer, parameter :: RAY_THREADS = 64, GATHER_SIDE = 4
    character(len=*), parameter :: RAYS_FILE = "build/shaders/relight_rays.comp.spv"
    character(len=*), parameter :: GATHER_FILE = "build/shaders/relight_gather.comp.spv"

    ! Wer in diesem Bild rechnet: zwei zusammenhängende Stücke zweier Runden. Die eine geht durch den Quader der
    ! Messpunkte um die Kamera (erste Ecke low ab 1, Ausdehnung span; near_cursor sagt, wo sie steht, near_count,
    ! wie viele ab dort rechnen), die andere ebenso durchs ganze Gitter (far_cursor, far_count). Steckende schicken
    ! nur jedes buried_factor-te Mal Strahlen los. ease: Anteil, um den das Gezeigte je Bild auf den Wert zugleitet.
    ! frame zählt die Bilder.
    type :: relight_pace
        integer :: low(3) = 1
        integer :: span(3) = 1
        integer :: near_cursor = 0
        integer :: near_count = 0
        integer :: far_cursor = 0
        integer :: far_count = 0
        integer :: buried_factor = 16
        real(c_float) :: ease = 1.0_c_float
        integer :: frame = 0
    end type relight_pace

    ! Muss zum Uniform-Block Relight in shaders/relight.glsl passen.
    type, bind(C) :: relight_uniforms
        real(c_float) :: sun_direction(4)
        real(c_float) :: sun_color(4)
        real(c_float) :: zenith(4)
        real(c_float) :: horizon(4)
        real(c_float) :: ground(4)
        real(c_float) :: ambient(4)
        real(c_float) :: probe_origin(4)
        real(c_float) :: probe_spacing(4)
        real(c_float) :: voxel_origin(4)
        integer(c_int32_t) :: probe_counts(4)
        integer(c_int32_t) :: voxel_counts(4)
        integer(c_int32_t) :: near_low(4)
        integer(c_int32_t) :: near_span(4)
        integer(c_int32_t) :: far_turn(4)
    end type relight_uniforms

    type, bind(C) :: lamp_uniforms
        integer(c_int32_t) :: count(4)
        real(c_float) :: lamps(4, 4, MAX_RELIGHT_LAMPS)
    end type lamp_uniforms

    type :: light_computer
        type(c_ptr) :: device = c_null_ptr
        type(compute_kernel) :: tracer, gatherer, atmosphere_tracer, atmosphere_gatherer
        type(c_ptr) :: sampler = c_null_ptr
        type(c_ptr) :: voxel_shape = c_null_ptr
        type(c_ptr) :: voxel_color = c_null_ptr
        ! Die zweiten Texturen gleichen Formats: Beim Rücken wird der Überlapp hineinkopiert und der Griff getauscht;
        ! zurückkopieren entfällt. Sie entstehen beim ersten Rücken.
        type(c_ptr) :: voxel_shape_other = c_null_ptr
        type(c_ptr) :: voxel_color_other = c_null_ptr
        ! Zwischentextur des Gezeigten (RGBA16F): Sein Griff gehört dem Renderer, darum zwei Kopien statt Tausch.
        type(c_ptr) :: shown_temp = c_null_ptr
        integer :: shown_extent(3) = 0
        ! Das Licht der Messpunkte, zweimal: current nennt die Textur mit dem Stand des letzten Bildes.
        type(c_ptr) :: light(2) = c_null_ptr
        integer :: current = 1
        ! Was die Strahlen eines Bildes sehen (vier Zahlen je Strahl), mit Platz für ray_capacity Messpunkte.
        type(c_ptr) :: rays = c_null_ptr, world_sky = c_null_ptr
        integer :: ray_capacity = 0
        logical :: prepared = .false.
    contains
        procedure :: init
        procedure :: usable
        procedure :: forget
        procedure :: step
        procedure :: fetch
        procedure :: shift_card
        procedure :: destroy
    end type light_computer

contains

    ! Lädt die Kerne. Ohne sie (ok falsch) gibt es kein indirektes Licht zur Laufzeit.
    subroutine init(self, device, ok)
        class(light_computer), intent(inout) :: self
        type(c_ptr), intent(in) :: device
        logical, intent(out) :: ok

        type(sdl_gpu_sampler_create_info) :: info

        self%device = device
        ! Ohne Gerät (--headless) bleibt ok falsch.
        ok = .false.
        if (.not. c_associated(device)) return
        call self%tracer%load(device, RAYS_FILE, [RAY_THREADS, 1, 1], ok, samplers=3, write_buffers=1, uniforms=2)
        if (ok) call self%gatherer%load(device, GATHER_FILE, [GATHER_SIDE, GATHER_SIDE, GATHER_SIDE], ok, samplers=1, &
                                        read_buffers=1, write_textures=2, uniforms=1)
        if (.not. ok) return
        info%min_filter = SDL_GPU_FILTER_NEAREST
        info%mag_filter = SDL_GPU_FILTER_NEAREST
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        self%sampler = sdl_create_gpu_sampler(device, info)
        ok = c_associated(self%sampler)
    end subroutine init

    ! Ob sich dieses Gitter mit diesen Voxeln auf der Grafikkarte rechnen lässt.
    pure function usable(self, grid, field) result(fine)
        class(light_computer), intent(in) :: self
        type(probe_grid), intent(in) :: grid
        type(voxel_field), intent(in) :: field
        logical :: fine

        fine = self%tracer%ready() .and. self%gatherer%ready() .and. grid%loaded .and. field%ready .and. all(field%counts <= LARGEST_SIDE) &
               .and. 6 * grid%counts(1) <= LARGEST_SIDE .and. all(grid%counts(2:3) <= LARGEST_SIDE)
    end function usable

    ! Gitter oder Voxel sind neu angelegt: Der nächste step fängt mit ihnen von vorn an.
    subroutine forget(self)
        class(light_computer), intent(inout) :: self

        integer :: i

        if (.not. c_associated(self%device)) return
        if (c_associated(self%voxel_shape)) call sdl_release_gpu_texture(self%device, self%voxel_shape)
        if (c_associated(self%voxel_color)) call sdl_release_gpu_texture(self%device, self%voxel_color)
        if (c_associated(self%voxel_shape_other)) call sdl_release_gpu_texture(self%device, self%voxel_shape_other)
        if (c_associated(self%voxel_color_other)) call sdl_release_gpu_texture(self%device, self%voxel_color_other)
        if (c_associated(self%shown_temp)) call sdl_release_gpu_texture(self%device, self%shown_temp)
        do i = 1, 2
            if (c_associated(self%light(i))) call sdl_release_gpu_texture(self%device, self%light(i))
        end do
        self%voxel_shape = c_null_ptr
        self%voxel_color = c_null_ptr
        self%voxel_shape_other = c_null_ptr
        self%voxel_color_other = c_null_ptr
        self%shown_temp = c_null_ptr
        self%shown_extent = 0
        if (c_associated(self%rays)) call sdl_release_gpu_buffer(self%device, self%rays)
        self%light = c_null_ptr
        if (c_associated(self%world_sky)) call sdl_release_gpu_buffer(self%device,self%world_sky)
        self%world_sky = c_null_ptr
        self%rays = c_null_ptr
        self%ray_capacity = 0
        self%prepared = .false.
    end subroutine forget

    ! Legt die Texturen für grid und field an. Das Licht beginnt mit dem Stand im Hauptspeicher (grid%values).
    subroutine prepare(self, grid, field, buried)
        class(light_computer), intent(inout) :: self
        type(probe_grid), intent(in) :: grid
        type(voxel_field), intent(inout) :: field
        ! Welche Messpunkte schon als steckend gelten (nach dem Rücken eines Fensters: der Stand von davor).
        logical, intent(in), optional :: buried(:, :, :)

        real(c_float), allocatable :: start(:, :, :, :)
        integer :: face, x, i
        logical :: uploaded_first, uploaded_second

        call self%forget()
        self%voxel_shape = byte_texture(self%device, field%counts, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_SNORM)
        self%voxel_color = byte_texture(self%device, field%counts, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM)
        do i = 1, 2
            self%light(i) = storage_texture(self%device, [6 * grid%counts(1), grid%counts(2), grid%counts(3)])
        end do
        if (.not. (c_associated(self%voxel_shape) .and. c_associated(self%voxel_color) &
                   .and. c_associated(self%light(1)) .and. c_associated(self%light(2)))) then
            call self%forget()
            return
        end if
        allocate (start(4, 6 * grid%counts(1), grid%counts(2), grid%counts(3)))
        do face = 0, 5
            do x = 1, grid%counts(1)
                start(1:3, face * grid%counts(1) + x, :, :) = grid%values(:, face + 1, x, :, :)
            end do
        end do
        start(4, :, :, :) = 0.0_c_float
        if (present(buried)) then
            ! Der sammelnde Kern liest das Kennzeichen im ersten Block (Richtung +x).
            start(4, 1:grid%counts(1), :, :) = merge(1.0_c_float, 0.0_c_float, buried)
        end if
        call upload_volume(self%device, self%light(1), start, uploaded_first)
        call upload_volume(self%device, self%light(2), start, uploaded_second)
        if (.not. (uploaded_first .and. uploaded_second)) then
            call self%forget()
            return
        end if
        self%current = 1
        call field%mark_all_dirty()
        self%prepared = .true.
    end subroutine prepare

    ! Ein Bild: bringt geänderte Voxel nach, rechnet die Messpunkte, die nach pace an der Reihe sind, und führt die
    ! gezeigte Textur von grid nach. ok falsch: Es ging nicht; der Aufrufer rechnet dann selbst.
    subroutine step(self, grid, field, sky, pace, ok, buried)
        class(light_computer), intent(inout) :: self
        type(probe_grid), intent(inout) :: grid
        type(voxel_field), intent(inout) :: field
        type(sky_light), intent(in) :: sky
        type(relight_pace), intent(in) :: pace
        logical, intent(out) :: ok
        ! Der Stand der steckenden Messpunkte im Hauptspeicher, für den Fall, dass hier neu vorbereitet wird.
        logical, intent(in), optional :: buried(:, :, :)

        type(lamp_uniforms), target :: lamp_data
        type(relight_uniforms), target :: uniforms
        type(compute_bindings) :: bound
        type(c_ptr) :: commands
        integer :: turn
        logical :: loaded

        ok = .false.
        if (.not. self%usable(grid, field)) return
        if(sky%atmosphere .and. .not. self%atmosphere_tracer%ready()) then
            call self%atmosphere_tracer%load(self%device,'build/shaders/atmosphere_relight_rays.comp.spv', &
                [RAY_THREADS,1,1],loaded,samplers=3,read_buffers=1,write_buffers=1,uniforms=2)
            if(.not.loaded) return
            call self%atmosphere_gatherer%load(self%device,'build/shaders/atmosphere_relight_gather.comp.spv', &
                [GATHER_SIDE,GATHER_SIDE,GATHER_SIDE],loaded,samplers=1,read_buffers=1,write_textures=2,uniforms=1)
            if(.not.loaded) then
                call self%atmosphere_tracer%release(self%device)
                return
            end if
        end if
        if (.not. self%prepared) call prepare(self, grid, field, buried)
        if (.not. self%prepared) return
        if (field%dirty_count > 0) then
            loaded = send_voxels(self, field)
            if (.not. loaded) return
            call field%clean()
        end if
        ! Platz für die Strahlen dieses Bildes; wächst mit dem Bedarf.
        turn = max(pace%near_count, 0) + max(pace%far_count, 0)
        if (turn > self%ray_capacity) then
            if (c_associated(self%rays)) call sdl_release_gpu_buffer(self%device, self%rays)
            self%ray_capacity = max(turn, 256)
            self%rays = storage_buffer(self%device, 4 * RAYS_PER_TURN * self%ray_capacity)
            if (.not. c_associated(self%rays)) then
                self%ray_capacity = 0
                return
            end if
        end if

        uniforms%sun_direction = [sky%sun_direction, merge(1.0_c_float, 0.0_c_float, sky%sky)]
        uniforms%sun_color = [sky%sun_color, merge(1.0_c_float,0.0_c_float,sky%atmosphere)]
        uniforms%zenith = [sky%zenith, 0.0_c_float]
        uniforms%horizon = [sky%horizon, 0.0_c_float]
        uniforms%ground = [sky%ground, 0.0_c_float]
        ! w: 1, wenn die Voxel einen ganzen Satz Sonnensicht tragen; sonst Schattenstrahl durch die Voxel.
        uniforms%ambient = [sky%ambient, merge(1.0_c_float, 0.0_c_float, field%sun_ready)]
        uniforms%probe_origin = [grid%origin, pace%ease]
        uniforms%probe_spacing = [grid%spacing, minval(grid%spacing)]
        uniforms%voxel_origin = [field%origin, field%size]
        uniforms%probe_counts = int([grid%counts, pace%frame], c_int32_t)
        uniforms%voxel_counts = int([field%counts, max(pace%buried_factor, 1)], c_int32_t)
        uniforms%near_low = int([pace%low - 1, pace%near_cursor], c_int32_t)
        uniforms%near_span = int([max(pace%span, 1), max(pace%near_count, 0)], c_int32_t)
        uniforms%far_turn = int([pace%far_cursor, max(pace%far_count, 0), 0, 0], c_int32_t)

        if(sky%atmosphere) then
            if (.not. c_associated(self%world_sky)) self%world_sky=storage_buffer(self%device,4*512)
            if (.not. c_associated(self%world_sky)) return
        end if
        commands = sdl_acquire_gpu_command_buffer(self%device)
        if (.not. c_associated(commands)) return
        if(sky%atmosphere) then
            call upload_floats(self%device,self%world_sky,reshape(sky%radiance,[4*512]),commands)
            bound%read_buffers(1)=self%world_sky
        end if
        if (turn > 0) then
            lamp_data%count = [int(sky%lamp_count, c_int32_t), 0_c_int32_t, 0_c_int32_t, 0_c_int32_t]
            lamp_data%lamps = sky%lamps
            call sdl_push_gpu_compute_uniform_data(commands, 1_uint32, c_loc(lamp_data), int(c_sizeof(lamp_data), uint32))
            bound%sampled(1:3) = [self%voxel_shape, self%voxel_color, self%light(self%current)]
            bound%samplers(1:3) = self%sampler
            bound%write_buffers(1) = self%rays
            if(sky%atmosphere) then
                call self%atmosphere_tracer%run(commands,bound,self%tracer%groups_for([RAYS_PER_TURN*turn,1,1]), &
                    c_loc(uniforms),int(c_sizeof(uniforms)))
            else
                call self%tracer%run(commands, bound, self%tracer%groups_for([RAYS_PER_TURN * turn, 1, 1]), c_loc(uniforms), &
                                     224)
            end if
        end if
        bound%sampled(1) = self%light(self%current)
        bound%samplers(1) = self%sampler
        bound%read_buffers(1) = self%rays
        bound%write_textures(1:2) = [self%light(3 - self%current), grid%texture]
        if(sky%atmosphere) then
            call self%atmosphere_gatherer%run(commands,bound,self%gatherer%groups_for(grid%counts), &
                c_loc(uniforms),int(c_sizeof(uniforms)))
        else
            call self%gatherer%run(commands, bound, self%gatherer%groups_for(grid%counts), c_loc(uniforms), &
                                   224)
        end if
        ok = sdl_submit_gpu_command_buffer(commands)
        self%current = 3 - self%current
    end subroutine step

    ! Holt den Stand zurück in den Hauptspeicher: das Licht nach grid%values und, was die Karte zeigt (grid%texture), nach
    ! grid%shown; dazu, wenn gefragt, welche Messpunkte stecken. So bleibt beim Wechsel das Angleichen stehen, statt auf
    ! den Zielwert zu springen. Wartet auf die Karte; für Prüfungen und wenn shift_card scheitert.
    subroutine fetch(self, grid, buried)
        class(light_computer), intent(in) :: self
        type(probe_grid), intent(inout) :: grid
        logical, intent(out), optional :: buried(:, :, :)

        real(c_float), allocatable :: now(:, :, :, :), visible(:, :, :, :)
        integer :: face, x

        if (present(buried)) buried = .false.
        if (.not. self%prepared) return
        allocate (now(4, 6 * grid%counts(1), grid%counts(2), grid%counts(3)))
        call download_volume(self%device, self%light(self%current), now)
        do face = 0, 5
            do x = 1, grid%counts(1)
                grid%values(:, face + 1, x, :, :) = now(1:3, face * grid%counts(1) + x, :, :)
            end do
        end do
        ! grid%texture ist das Gezeigte (beim Atlas dessen Licht oben links): der Stand des Angleichens.
        allocate (visible(4, 6 * grid%counts(1), grid%counts(2), grid%counts(3)))
        call download_half_volume(self%device, grid%texture, visible)
        do face = 0, 5
            do x = 1, grid%counts(1)
                grid%shown(:, face + 1, x, :, :) = visible(1:3, face * grid%counts(1) + x, :, :)
            end do
        end do
        if (present(buried)) buried = now(4, 1:grid%counts(1), :, :) > 0.5_c_float
    end subroutine fetch

    ! Rückt die Texturen der Karte um move Messpunkte und die Voxel um voxel_move: Der Überlapp geht mit
    ! Versatz in die zweite Textur, die neuen Streifen bekommen das Himmelslicht, die Griffe werden getauscht; kein
    ! Warten auf die Karte, kein Neuanlegen, kein Hochladen des ganzen Gitters. Die neuen Voxelstreifen schickt danach
    ! der Schritt über dirty_low/high. Falsch: Es ging nicht; der Aufrufer holt dann den Stand zurück und legt neu an
    ! (Rückfall ohne Schalter).
    logical function shift_card(self, grid, field, move, voxel_move, sky) result(ok)
        class(light_computer), intent(inout) :: self
        type(probe_grid), intent(in) :: grid
        type(voxel_field), intent(inout) :: field
        integer, intent(in) :: move(3), voxel_move(3)
        real(c_float), intent(in) :: sky(3, 6)

        integer :: counts(3), nx, from_low(3), from_high(3), vfrom_low(3), vfrom_high(3), vextent(3)
        integer :: destination
        logical :: fine
        type(c_ptr) :: swap_texture, commands
        logical(c_bool) :: cancelled

        ok = .false.
        if (.not. self%prepared) return
        ! Streifen gibt es nur entlang x und z; in der Höhe rückt das Fenster nie.
        if (move(2) /= 0 .or. voxel_move(2) /= 0) return
        counts = grid%counts
        nx = counts(1)
        from_low = max(1, 1 + move)
        from_high = min(counts, counts + move)
        destination = 3 - self%current

        ! Ziele zuerst anlegen: Zwischentextur des Gezeigten (ihr Griff gehört dem Renderer) und die zweiten
        ! Voxeltexturen gleichen Formats.
        if (.not. c_associated(self%shown_temp)) then
            self%shown_extent = [6 * nx, counts(2), counts(3)]
            self%shown_temp = half_texture(self%device, self%shown_extent)
        end if
        if (.not. c_associated(self%shown_temp)) return
        if (any(self%shown_extent /= [6 * nx, counts(2), counts(3)])) return
        if (.not. c_associated(self%voxel_shape_other)) then
            self%voxel_shape_other = byte_texture(self%device, field%counts, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_SNORM)
            self%voxel_color_other = byte_texture(self%device, field%counts, SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM)
        end if
        if (.not. (c_associated(self%voxel_shape_other) .and. c_associated(self%voxel_color_other))) return

        ! Alle Kopien in EINEM Befehlsbuffer; jede Abgabe kostet spürbar. Die Reihenfolge in der Warteschlange hält
        ! Kopie vor Streifenfüllung (die Füllung überschreibt nur die neuen Bänder).
        vfrom_low = max(1, 1 + voxel_move)
        vfrom_high = min(field%counts, field%counts + voxel_move)
        commands = sdl_acquire_gpu_command_buffer(self%device)
        if (.not. c_associated(commands)) return
        fine = .true.
        if (all(from_high >= from_low)) &
            fine = copy_window(self%device, self%light(self%current), self%light(destination), move, from_low, from_high, &
                               [6 * nx, counts(2), counts(3)], commands)
        if (fine .and. all(from_high >= from_low)) &
            fine = copy_window(self%device, grid%texture, self%shown_temp, move, from_low, from_high, self%shown_extent, &
                               commands)
        if (fine .and. all(vfrom_high >= vfrom_low)) then
            vextent = vfrom_high - vfrom_low + 1
            fine = copy_texture_region(self%device, self%voxel_shape, self%voxel_shape_other, vfrom_low, &
                                       vfrom_low - voxel_move, vextent, .false., commands)
            if (fine) fine = copy_texture_region(self%device, self%voxel_color, self%voxel_color_other, vfrom_low, &
                                                 vfrom_low - voxel_move, vextent, .false., commands)
        end if
        if (fine) then
            fine = sdl_submit_gpu_command_buffer(commands)
        else
            cancelled = sdl_cancel_gpu_command_buffer(commands)
        end if
        if (.not. fine) return

        ! Licht: Streifen füllen, dann tauschen. Der Sammler schreibt die zweite ohnehin für jeden Messpunkt neu.
        if (.not. fill_light_strips(self%device, self%light(destination), move, counts, sky)) return
        ! Gezeigtes: Streifen füllen und die Zwischentextur zurückkopieren.
        if (.not. fill_shown_strips(self%device, self%shown_temp, move, counts, sky)) return
        if (.not. copy_texture_region(self%device, self%shown_temp, grid%texture, [1, 1, 1], [1, 1, 1], self%shown_extent, &
                                      .false.)) return
        ! Erst wenn alles gelungen ist, gilt die zweite Lichttextur: Scheitert vorher etwas, liest der Rückfall (fetch)
        ! das ungerückte Licht, und der Aufrufer rückt die Werte genau einmal im Hauptspeicher.
        self%current = destination
        ! Voxelgriffe tauschen; die neuen Streifen schickt der Schritt über dirty_low/high.
        swap_texture = self%voxel_shape
        self%voxel_shape = self%voxel_shape_other
        self%voxel_shape_other = swap_texture
        swap_texture = self%voxel_color
        self%voxel_color = self%voxel_color_other
        self%voxel_color_other = swap_texture
        ok = .true.
    end function shift_card

    ! Kopiert den Überlapp eines Fensters mit Versatz. Die sechs Richtungen liegen als Blöcke entlang x: Verschiebt
    ! sich x, braucht jede Richtung ihre eigene Region; verschiebt sich nur z (und y), geht das ganze Band in einem
    ! Stück. extent ist die volle Breite des Fensters (6 × nx).
    function copy_window(device, from, to, move, from_low, from_high, extent, commands_in) result(ok)
        type(c_ptr), intent(in) :: device, from, to
        integer, intent(in) :: move(3), from_low(3), from_high(3), extent(3)
        type(c_ptr), intent(in), optional :: commands_in
        logical :: ok

        integer :: face, nx, length(3)

        ok = .true.
        nx = extent(1) / 6
        length = from_high - from_low + 1
        if (move(1) /= 0) then
            do face = 0, 5
                ok = copy_texture_region(device, from, to, &
                                         [face * nx + from_low(1), from_low(2), from_low(3)], &
                                         [face * nx + from_low(1) - move(1), from_low(2) - move(2), from_low(3) - move(3)], &
                                         length, .false., commands_in)
                if (.not. ok) return
            end do
        else
            ok = copy_texture_region(device, from, to, from_low, from_low - move, [extent(1), length(2), length(3)], .false., &
                                     commands_in)
        end if
    end function copy_window

    ! Die neuen Streifen des Lichts mit dem Licht des offenen Himmels füllen: je Richtung drei Zahlen, die vierte 0
    ! (nicht steckend). Nur die Bänder gehen hoch, nicht das ganze Gitter; je Streifen ein Übergabepuffer und eine
    ! Abgabe (sechs Regionen, eine je Richtung, wenn sich x verschiebt).
    function fill_light_strips(device, texture, move, counts, sky) result(ok)
        type(c_ptr), intent(in) :: device, texture
        integer, intent(in) :: move(3), counts(3)
        real(c_float), intent(in) :: sky(3, 6)
        logical :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        real(c_float), pointer :: faces(:, :, :, :, :), linear(:)
        real(c_float), allocatable :: tile(:, :, :, :)
        integer :: band, axis, face, low(3), high(3), length, nx, block_bytes, padded_bytes
        logical(c_bool) :: cancelled

        ok = .true.
        do band = 1, 2
            axis = 2 * band - 1
            if (move(axis) == 0) cycle
            low = 1
            high = counts
            if (move(axis) > 0) then
                low(axis) = max(1, counts(axis) - move(axis) + 1)
            else
                high(axis) = min(counts(axis), -move(axis))
            end if
            if (any(high < low)) cycle
            nx = counts(1)
            length = high(axis) - low(axis) + 1
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            if (axis == 1) then
                ! Jede Region muss bei RGBA32F auf 16 Byte beginnen: die Blöcke der sechs Richtungen werden
                ! aufgefüllt, sonst bricht die Prüfschicht ab (bufferOffset muss Vielfaches der Texelblockgröße sein).
                block_bytes = 16 * length * counts(2) * counts(3)
                padded_bytes = ((block_bytes + 15) / 16) * 16
                transfer_info%size = int(padded_bytes * 6, uint32)
            else
                transfer_info%size = int(16 * 6 * nx * counts(2) * length, uint32)
            end if
            transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
            address = c_null_ptr
            if (c_associated(transfer)) address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
            if (.not. c_associated(address)) then
                if (c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device, transfer)
                ok = .false.
                return
            end if
            source%transfer_buffer = transfer
            destination%texture = texture
            if (axis == 1) then
                allocate (tile(4, length, counts(2), counts(3)))
                call c_f_pointer(address, linear, [padded_bytes / 4 * 6])
                do face = 1, 6
                    tile(1, :, :, :) = sky(1, face)
                    tile(2, :, :, :) = sky(2, face)
                    tile(3, :, :, :) = sky(3, face)
                    tile(4, :, :, :) = 0.0_c_float
                    linear((face - 1) * padded_bytes / 4 + 1:(face - 1) * padded_bytes / 4 + block_bytes / 4) = &
                        reshape(tile, [block_bytes / 4])
                end do
                deallocate (tile)
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                source%pixels_per_row = int(length, uint32)
                source%rows_per_layer = int(counts(2), uint32)
                destination%y = 0_uint32
                destination%z = 0_uint32
                destination%w = int(length, uint32)
                destination%h = int(counts(2), uint32)
                destination%d = int(counts(3), uint32)
            else
                call c_f_pointer(address, faces, [4, 6 * nx, counts(2), length, 1])
                do face = 1, 6
                    faces(1, (face - 1) * nx + 1:face * nx, :, :, 1) = sky(1, face)
                    faces(2, (face - 1) * nx + 1:face * nx, :, :, 1) = sky(2, face)
                    faces(3, (face - 1) * nx + 1:face * nx, :, :, 1) = sky(3, face)
                    faces(4, (face - 1) * nx + 1:face * nx, :, :, 1) = 0.0_c_float
                end do
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                source%pixels_per_row = int(6 * nx, uint32)
                source%rows_per_layer = int(counts(2), uint32)
                destination%x = 0_uint32
                destination%y = 0_uint32
                destination%z = int(low(3) - 1, uint32)
                destination%w = int(6 * nx, uint32)
                destination%h = int(counts(2), uint32)
                destination%d = int(length, uint32)
            end if
            commands = sdl_acquire_gpu_command_buffer(device)
            copy_pass = c_null_ptr
            if (c_associated(commands)) copy_pass = sdl_begin_gpu_copy_pass(commands)
            if (.not. c_associated(copy_pass)) then
                if (c_associated(commands)) cancelled = sdl_cancel_gpu_command_buffer(commands)
                call sdl_release_gpu_transfer_buffer(device, transfer)
                ok = .false.
                return
            end if
            if (axis == 1) then
                do face = 1, 6
                    source%offset = int(padded_bytes * (face - 1), uint32)
                    destination%x = int((face - 1) * nx + low(1) - 1, uint32)
                    call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
                end do
            else
                source%offset = 0_uint32
                call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
            end if
            call sdl_end_gpu_copy_pass(copy_pass)
            ok = ok .and. sdl_submit_gpu_command_buffer(commands)
            call sdl_release_gpu_transfer_buffer(device, transfer)
            if (.not. ok) return
        end do
    end function fill_light_strips

    ! Dasselbe für das Gezeigte (RGBA16F): die Streifen mit to_half(sky), Alpha 1.
    function fill_shown_strips(device, texture, move, counts, sky) result(ok)
        type(c_ptr), intent(in) :: device, texture
        integer, intent(in) :: move(3), counts(3)
        real(c_float), intent(in) :: sky(3, 6)
        logical :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int16_t), pointer :: faces(:, :, :, :, :), half_linear(:)
        integer(c_int16_t), allocatable :: half_tile(:, :, :, :)
        integer :: band, axis, face, low(3), high(3), length, nx, block_bytes, padded_bytes
        logical(c_bool) :: cancelled

        ok = .true.
        do band = 1, 2
            axis = 2 * band - 1
            if (move(axis) == 0) cycle
            low = 1
            high = counts
            if (move(axis) > 0) then
                low(axis) = max(1, counts(axis) - move(axis) + 1)
            else
                high(axis) = min(counts(axis), -move(axis))
            end if
            if (any(high < low)) cycle
            nx = counts(1)
            length = high(axis) - low(axis) + 1
            transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
            if (axis == 1) then
                block_bytes = 2 * 4 * length * counts(2) * counts(3)
                padded_bytes = ((block_bytes + 15) / 16) * 16
                transfer_info%size = int(padded_bytes * 6, uint32)
            else
                transfer_info%size = int(2 * 6 * nx * counts(2) * length * 4, uint32)
            end if
            transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
            address = c_null_ptr
            if (c_associated(transfer)) address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
            if (.not. c_associated(address)) then
                if (c_associated(transfer)) call sdl_release_gpu_transfer_buffer(device, transfer)
                ok = .false.
                return
            end if
            source%transfer_buffer = transfer
            destination%texture = texture
            if (axis == 1) then
                allocate (half_tile(4, length, counts(2), counts(3)))
                call c_f_pointer(address, half_linear, [padded_bytes / 2 * 6])
                do face = 1, 6
                    half_tile(1, :, :, :) = to_half(sky(1, face))
                    half_tile(2, :, :, :) = to_half(sky(2, face))
                    half_tile(3, :, :, :) = to_half(sky(3, face))
                    half_tile(4, :, :, :) = to_half(1.0_c_float)
                    half_linear((face - 1) * padded_bytes / 2 + 1:(face - 1) * padded_bytes / 2 + block_bytes / 2) = &
                        reshape(half_tile, [block_bytes / 2])
                end do
                deallocate (half_tile)
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                source%pixels_per_row = int(length, uint32)
                source%rows_per_layer = int(counts(2), uint32)
                destination%y = 0_uint32
                destination%z = 0_uint32
                destination%w = int(length, uint32)
                destination%h = int(counts(2), uint32)
                destination%d = int(counts(3), uint32)
            else
                call c_f_pointer(address, faces, [4, 6 * nx, counts(2), length, 1])
                do face = 1, 6
                    faces(1, (face - 1) * nx + 1:face * nx, :, :, 1) = to_half(sky(1, face))
                    faces(2, (face - 1) * nx + 1:face * nx, :, :, 1) = to_half(sky(2, face))
                    faces(3, (face - 1) * nx + 1:face * nx, :, :, 1) = to_half(sky(3, face))
                    faces(4, (face - 1) * nx + 1:face * nx, :, :, 1) = to_half(1.0_c_float)
                end do
                call sdl_unmap_gpu_transfer_buffer(device, transfer)
                source%pixels_per_row = int(6 * nx, uint32)
                source%rows_per_layer = int(counts(2), uint32)
                destination%x = 0_uint32
                destination%y = 0_uint32
                destination%z = int(low(3) - 1, uint32)
                destination%w = int(6 * nx, uint32)
                destination%h = int(counts(2), uint32)
                destination%d = int(length, uint32)
            end if
            commands = sdl_acquire_gpu_command_buffer(device)
            copy_pass = c_null_ptr
            if (c_associated(commands)) copy_pass = sdl_begin_gpu_copy_pass(commands)
            if (.not. c_associated(copy_pass)) then
                if (c_associated(commands)) cancelled = sdl_cancel_gpu_command_buffer(commands)
                call sdl_release_gpu_transfer_buffer(device, transfer)
                ok = .false.
                return
            end if
            if (axis == 1) then
                do face = 1, 6
                    source%offset = int(padded_bytes * (face - 1), uint32)
                    destination%x = int((face - 1) * nx + low(1) - 1, uint32)
                    call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
                end do
            else
                source%offset = 0_uint32
                call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
            end if
            call sdl_end_gpu_copy_pass(copy_pass)
            ok = ok .and. sdl_submit_gpu_command_buffer(commands)
            call sdl_release_gpu_transfer_buffer(device, transfer)
            if (.not. ok) return
        end do
    end function fill_shown_strips

    ! Eine Textur mit drei Dimensionen aus vier Halbwörtern je Stelle, wie das Gezeigte (RGBA16F, Sampler und
    ! Schreibziel des Sammlers).
    function half_texture(device, extent) result(texture)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: extent(3)
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_3D
        info%format = SDL_GPU_TEXTUREFORMAT_R16G16B16A16_FLOAT
        info%usage = ior(SDL_GPU_TEXTUREUSAGE_SAMPLER, SDL_GPU_TEXTUREUSAGE_COMPUTE_STORAGE_SIMULTANEOUS_READ_WRITE)
        info%width = int(extent(1), uint32)
        info%height = int(extent(2), uint32)
        info%layer_count_or_depth = int(extent(3), uint32)
        info%num_levels = 1
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) print '(2a)', "Lichtfenster, Zwischentextur des Gezeigten: ", sdl_get_error()
    end function half_texture

    subroutine destroy(self)
        class(light_computer), intent(inout) :: self

        if (.not. c_associated(self%device)) return
        call self%forget()
        call self%tracer%release(self%device)
        call self%gatherer%release(self%device)
        call self%atmosphere_tracer%release(self%device)
        call self%atmosphere_gatherer%release(self%device)
        if (c_associated(self%sampler)) call sdl_release_gpu_sampler(self%device, self%sampler)
        self%sampler = c_null_ptr
        self%device = c_null_ptr
    end subroutine destroy

    ! Schickt den geänderten Quader der Voxel in die beiden Texturen.
    function send_voxels(self, field) result(ok)
        type(light_computer), intent(in) :: self
        type(voxel_field), intent(in) :: field
        logical :: ok

        integer(c_int8_t), allocatable :: bytes(:, :, :, :)
        integer :: low(3), high(3), x, y, z, box

        ! Je Quader eine Region: Nach einem Rücken sind es die zwei neuen Streifen, nicht das ganze Gitter.
        ok = .false.
        do box = 1, field%dirty_count
            low = max(field%dirty_low(:, box), 1)
            high = min(field%dirty_high(:, box), field%counts)
            if (any(high < low)) cycle
            if (allocated(bytes)) deallocate (bytes)
            allocate (bytes(4, low(1):high(1), low(2):high(2), low(3):high(3)))
            bytes(1:3, :, :, :) = field%normal(:, low(1):high(1), low(2):high(2), low(3):high(3))
            ! Die Art in Schritten von 1/127: So liest der Shader 0, ein oder zwei Hundertsiebenundzwanzigstel. Ein zweiseitiges
            ! Voxel trägt darüber die Sonnensicht seiner Rückseite: 2 + Stufe (0 bis BACK_SUN_STEPS).
            bytes(4, :, :, :) = field%kind(low(1):high(1), low(2):high(2), low(3):high(3))
            do z = low(3), high(3)
                do y = low(2), high(2)
                    do x = low(1), high(1)
                        if (field%kind(x, y, z) /= TWO_SIDED) cycle
                        bytes(4, x, y, z) = int(2 + nint(field%back_sun([x, y, z]) * real(BACK_SUN_STEPS, c_float)), c_int8_t)
                    end do
                end do
            end do
            if (.not. send_bytes(self%device, self%voxel_shape, low, bytes)) return
            ! Farben und Sonnensicht der Vorderseite (in a) liegen um 128 verschoben im Speicher; als Byte ohne Vorzeichen
            ! gelesen heißt das: oberstes Bit umdrehen.
            bytes(1:3, :, :, :) = ieor(field%color(:, low(1):high(1), low(2):high(2), low(3):high(3)), int(-128, c_int8_t))
            bytes(4, :, :, :) = ieor(field%sun(low(1):high(1), low(2):high(2), low(3):high(3)), int(-128, c_int8_t))
            if (.not. send_bytes(self%device, self%voxel_color, low, bytes)) return
        end do
        ok = .true.
    end function send_voxels

    ! Eine Textur mit drei Dimensionen aus vier Bytes je Stelle, die Shader mit Sampler lesen.
    function byte_texture(device, extent, format) result(texture)
        type(c_ptr), intent(in) :: device
        integer, intent(in) :: extent(3)
        integer(c_int), intent(in) :: format
        type(c_ptr) :: texture

        type(sdl_gpu_texture_create_info) :: info

        info%type = SDL_GPU_TEXTURETYPE_3D
        info%format = format
        info%usage = SDL_GPU_TEXTUREUSAGE_SAMPLER
        info%width = int(extent(1), uint32)
        info%height = int(extent(2), uint32)
        info%layer_count_or_depth = int(extent(3), uint32)
        info%num_levels = 1
        texture = sdl_create_gpu_texture(device, info)
        if (.not. c_associated(texture)) print '(2a)', "Indirektes Licht, Textur der Voxel: ", sdl_get_error()
    end function byte_texture

    ! Schreibt bytes (vier je Stelle) in den Quader der Textur, der bei der Stelle low (ab 1) beginnt.
    function send_bytes(device, texture, low, bytes) result(ok)
        type(c_ptr), intent(in) :: device, texture
        integer, intent(in) :: low(3)
        integer(c_int8_t), contiguous, intent(in) :: bytes(:, :, :, :)
        logical :: ok

        type(sdl_gpu_transfer_buffer_create_info) :: transfer_info
        type(sdl_gpu_texture_transfer_info) :: source
        type(sdl_gpu_texture_region) :: destination
        type(c_ptr) :: transfer, address, commands, copy_pass
        integer(c_int8_t), pointer :: mapped(:, :, :, :)
        ok = .false.
        transfer_info%usage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
        transfer_info%size = int(size(bytes), uint32)
        transfer = sdl_create_gpu_transfer_buffer(device, transfer_info)
        if (.not. c_associated(transfer)) return
        address = sdl_map_gpu_transfer_buffer(device, transfer, .false._c_bool)
        if (.not. c_associated(address)) then
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        call c_f_pointer(address, mapped, shape(bytes))
        mapped = bytes
        call sdl_unmap_gpu_transfer_buffer(device, transfer)
        source%transfer_buffer = transfer
        source%pixels_per_row = int(size(bytes, 2), uint32)
        source%rows_per_layer = int(size(bytes, 3), uint32)
        destination%texture = texture
        destination%x = int(low(1) - 1, uint32)
        destination%y = int(low(2) - 1, uint32)
        destination%z = int(low(3) - 1, uint32)
        destination%w = int(size(bytes, 2), uint32)
        destination%h = int(size(bytes, 3), uint32)
        destination%d = int(size(bytes, 4), uint32)
        commands = sdl_acquire_gpu_command_buffer(device)
        copy_pass = c_null_ptr
        if (c_associated(commands)) copy_pass = sdl_begin_gpu_copy_pass(commands)
        if (.not. c_associated(copy_pass)) then
            if (c_associated(commands)) then
                if (sdl_cancel_gpu_command_buffer(commands)) continue
            end if
            call sdl_release_gpu_transfer_buffer(device, transfer)
            return
        end if
        call sdl_upload_to_gpu_texture(copy_pass, source, destination, .false._c_bool)
        call sdl_end_gpu_copy_pass(copy_pass)
        ok = sdl_submit_gpu_command_buffer(commands)
        call sdl_release_gpu_transfer_buffer(device, transfer)
    end function send_bytes

end module light_compute
