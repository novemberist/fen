! Umgebungsverdeckung im Bildraum nach CORTAO (MIT, shaders/third_party/cortao/); post.f90 liest das Ergebnis in
! tonemap.frag. Drei Rechenkerne: Vorpass (lineare Tiefe und gestauchte Normale als 32 Bit mit Mips, in einem Lauf),
! Hauptdurchgang (8 Abtastungen, 16 Strahlen gegen Kreisscheiben aus der Nachschlagetabelle, ohne Bent Normals) und
! ein trennbarer Weichzeichner (waagrecht und senkrecht je 16 Bildpunkte), der das feste 8 × 8-Kachelmuster des
! Hauptdurchgangs aufhebt. Das Ergebnis (R8_UNORM, 1 frei, Himmel 1) liest tonemap.frag mit der Stärke aus der
! Skript-API `set-occlusion stärke [radius]`.
! SDL3 GPU lässt Ganzzahlformate nicht mit Sampler zu (mit Prüfschicht bricht das Anlegen ab, ohne liest die Karte auf
! Stufe 0 nur 0): Die gepackten Daten liegen deshalb als Bitmuster in R32_FLOAT, die Tabelle als R16_UNORM (dieselben
! Bytes); die Shader rechnen zurück.
!
! Aufgerufen wird der Lauf am Ende des Weltdurchgangs, bevor die POV-Modelle zeichnen (draw_scene in renderer.f90):
! Deren eigene Tiefe und die gemeinsame Oberfläche passen nicht zusammen, und Verdeckung gilt der Welt. Gibt es
! POV-Modelle, legt der Zeichenweg das Ergebnis vor ihrem Durchgang in die Szene (bake_occlusion, cortao_apply.frag),
! damit sie frei bleiben, auch durchsichtige. Ohne perspektivische Kamera (orthografisch) läuft keine Verdeckung.
!
! Die Zwischenbilder einer Größe (cortao_targets) hält die Nachbearbeitung je Ansichtsrechteck (post_targets in
! post.f90) und tauscht sie mit swap_targets ein: Rechtecke verschiedener Größe legen sie nicht in jedem Bild neu an.
!
! Der Zufallswert ist fest (ohne zeitlichen Filter, kein TAA): Das Kachelmuster steht still, ein Standbild flackert
! nicht.
module occlusion_cortao
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_int8_t, c_int32_t, c_loc, c_null_ptr, c_ptr, &
                                           c_sizeof
    use :: compute, only: compute_kernel, compute_bindings, storage_texture, sampled_texture, upload_texture_bytes
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_gpu
    implicit none
    private

    public :: cortao_occlusion, cortao_targets

    ! Höchstens so viele Mip-Stufen bindet der Vorpass (sieben Stufen und das Ergebnis: acht Schreibtexturen).
    integer, parameter :: MAX_LEVELS = 7
    ! Die kleinste Stufe soll etwa so hoch sein (1440 Zeilen: fünf Stufen bis 90).
    integer, parameter :: SMALLEST_ROWS = 64
    ! Nachschlagetabelle für 16 Strahlen (aus CORTAO tables/occluder, Lizenz daneben).
    character(len=*), parameter :: TABLE_PATH = "assets/cortao/24x24x16x16_R16_UNORM.bin"
    integer, parameter :: TABLE_EXTENT(3) = [24, 24, 16]
    integer, parameter :: TABLE_PLANE(3) = [TABLE_EXTENT(1), TABLE_EXTENT(2) * TABLE_EXTENT(3), 1]
    ! Fester Zufallswert für alle Bilder (das Kachelmuster selbst steht in cortao_main.comp).
    integer(c_int32_t), parameter :: SEED = 1234567_c_int32_t
    ! Werte nach dem README von CORTAO (CORTAOConfigurationParameters); screenspaceRadiusHeightRatio 0,2 begrenzt den
    ! Radius im Bild, mipBias -4 verschiebt die gewählte Stufe dichter zum Bildpunkt.
    real(c_float), parameter :: SCREEN_RADIUS_RATIO = 0.2_c_float, MIP_BIAS = -4.0_c_float
    real(c_float), parameter :: MAX_SLOPE_COMPENSATION = 4.0_c_float, BACKFACE_THRESHOLD = 0.5_c_float
    real(c_float), parameter :: BACKFACE_BOOST = 0.5_c_float

    ! EngineView in shaders/cortao_engine.glsl (std140).
    type, bind(C) :: view_block
        real(c_float) :: right(4) = 0.0_c_float, up(4) = 0.0_c_float, forward(4) = 0.0_c_float, lens(4) = 0.0_c_float
    end type view_block

    ! CORTAOPrepassParameters und der Blick (Block Prepass in cortao_prepass.comp).
    type, bind(C) :: prepass_block
        integer(c_int32_t) :: packed_resolution = 0
        real(c_float) :: depth_scale = 0.0_c_float, depth_offset = 0.0_c_float
        integer(c_int32_t) :: random_seed = 0, mip_count = 0, padding(3) = 0
        type(view_block) :: view
    end type prepass_block

    ! CORTAOMainPassParameters und der Blick (Block MainPass in cortao_main.comp).
    type, bind(C) :: main_block
        integer(c_int32_t) :: packed_resolution = 0, random_seed = 0
        real(c_float) :: normal_bias = 0.0_c_float, radius = 0.0_c_float
        real(c_float) :: unproject(4) = 0.0_c_float, projection(4) = 0.0_c_float
        real(c_float) :: max_apparent_circle_radius_coefficient = 0.0_c_float, mip_bias = 0.0_c_float
        real(c_float) :: inverse_max_slope_compensation = 0.0_c_float, backface_threshold = 0.0_c_float
        real(c_float) :: backface_boost = 0.0_c_float
        integer(c_int32_t) :: padding(3) = 0
        type(view_block) :: view
    end type main_block

    ! Zwischenbilder einer Größe: gepackte Daten (levels Stufen), rohe und geglättete Verdeckung, dazu je Bildpunkt
    ! Summe und Zahl der waagrechten Zeile (lines). Die Nachbearbeitung hält je Ansichtsrechteck einen Satz.
    type :: cortao_targets
        private
        type(c_ptr) :: packed = c_null_ptr, raw = c_null_ptr, result = c_null_ptr, lines = c_null_ptr
        integer :: width = 0, height = 0, levels = 0
        ! Für width × height ließen sich die Zwischenbilder nicht anlegen: Diese Größe bleibt ohne Verdeckung (kein
        ! neuer Versuch je Bild), andere Größen und andere Sätze laufen weiter.
        logical :: failed = .false.
    end type cortao_targets

    type :: cortao_occlusion
        private
        logical :: loaded = .false., failed = .false.
        type(c_ptr) :: device = c_null_ptr
        type(compute_kernel) :: prepass, main_pass, blur_horizontal, blur_vertical
        type(c_ptr) :: nearest = c_null_ptr, table = c_null_ptr, placeholder = c_null_ptr
        ! Zwischenbilder der gerade gezeichneten Ansicht, bis zur nächsten Größe; nur, solange die Verdeckung läuft.
        type(cortao_targets) :: targets
    contains
        procedure :: configure
        procedure :: available
        procedure :: prepare
        procedure :: run
        procedure :: swap_targets
        procedure :: release_targets
        procedure :: release
    end type cortao_occlusion

contains

    ! Merkt das Gerät; Kerne und Texturen entstehen beim ersten Lauf. Ein gescheiterter Anlauf wird erst mit release
    ! zurückgenommen (etwa beim Wechsel der Grafik); bis dahin bleibt das Bild ohne Verdeckung.
    subroutine configure(self, device)
        class(cortao_occlusion), intent(inout) :: self
        type(c_ptr), intent(in) :: device

        self%device = device
    end subroutine configure

    ! Angelegt und nicht gescheitert. Vor dem ersten Lauf sagt das nur, dass ein Gerät da ist.
    pure function available(self) result(on)
        class(cortao_occlusion), intent(in) :: self
        logical :: on

        on = c_associated(self%device) .and. .not. self%failed
    end function available

    ! Lädt die Kernels vor dem ersten Bild mit Verdeckung (post, prepare_pipelines); run tut es sonst selbst.
    subroutine prepare(self)
        class(cortao_occlusion), intent(inout) :: self

        if (self%available() .and. .not. self%loaded) call load_all(self)
    end subroutine prepare

    ! Rechnet die Verdeckung für die Welt (Tiefe und Oberfläche, width × height Bildpunkte der Szene) in den
    ! Befehlspuffer und liefert die Textur, die tonemap.frag lesen soll (c_null_ptr, wenn es nicht ging: dann bleibt
    ! das Bild ohne Verdeckung, eine Zeile sagt warum).
    ! target_width/target_height: Größe des Ziels (Seitenverhältnis des Sichtkegels, wie bei der Szene auch, wenn sie
    ! kleiner gerechnet wird); fov_y, near, far: Kamera; radius in der Welt; axes(:, 1..3): Rechts, Oben und
    ! Blickrichtung der Kamera in der Welt (Länge 1), aus derselben Ansicht wie Tiefe und Oberfläche.
    function run(self, command_buffer, depth_texture, surface_texture, width, height, target_width, target_height, &
                 fov_y, near, far, radius, axes) result(texture)
        class(cortao_occlusion), intent(inout) :: self
        type(c_ptr), intent(in) :: command_buffer, depth_texture, surface_texture
        integer, intent(in) :: width, height, target_width, target_height
        real(c_float), intent(in) :: fov_y, near, far, radius, axes(3, 3)
        type(c_ptr) :: texture

        type(prepass_block), target :: prepass_values
        type(main_block), target :: main_values
        type(compute_bindings) :: bound
        type(view_block), target :: view
        real(c_float) :: inverse_x, inverse_y, apparent, tangent, aspect
        integer(c_int32_t) :: resolution
        integer :: level

        texture = c_null_ptr
        if (.not. self%available()) return
        if (width <= 0 .or. height <= 0 .or. target_height <= 0) return
        if (.not. self%loaded) call load_all(self)
        if (self%failed) return
        if (width /= self%targets%width .or. height /= self%targets%height) call resize(self, width, height)
        if (self%targets%failed) return

        tangent = tan(0.5_c_float * fov_y)
        aspect = real(target_width, c_float) / real(target_height, c_float)
        resolution = ior(int(width, c_int32_t), ishft(int(height, c_int32_t), 16))
        view%right = [axes(:, 1), 0.0_c_float]
        view%up = [axes(:, 2), 0.0_c_float]
        view%forward = [axes(:, 3), 0.0_c_float]
        view%lens = [tangent * aspect, tangent, near, far]

        ! Nach CORTAOParameters.h (populate*Parameters), mit flipY: v wächst im Bild nach unten, y im Raum der Kamera
        ! nach oben. Die Projektion ist symmetrisch (kein Versatz), die Tiefe läuft von 0 (nah) bis 1 (fern).
        ! Die Division für die lineare Tiefe ist bei d = 1 (fern) nicht 0, solange far > near (near 0,1, far 200):
        ! Nenner far - d · (far - near) = near.
        inverse_x = tangent * aspect
        inverse_y = tangent
        prepass_values%packed_resolution = resolution
        prepass_values%depth_scale = (near - far) / (near * far)
        prepass_values%depth_offset = 1.0_c_float / near
        prepass_values%random_seed = SEED
        prepass_values%mip_count = self%targets%levels
        prepass_values%view = view

        main_values%packed_resolution = resolution
        main_values%random_seed = SEED
        main_values%normal_bias = inverse_x / real(width, c_float) * sqrt(2.0_c_float)
        main_values%radius = radius
        main_values%unproject = [2.0_c_float * inverse_x, -2.0_c_float * inverse_y, -inverse_x, inverse_y]
        main_values%projection = [0.5_c_float / inverse_x, -0.5_c_float / inverse_y, -0.5_c_float, -0.5_c_float]
        apparent = inverse_y * SCREEN_RADIUS_RATIO * 2.0_c_float
        main_values%max_apparent_circle_radius_coefficient = apparent / sqrt(apparent * apparent + 1.0_c_float)
        main_values%mip_bias = log(real(height, c_float) * 0.5_c_float / inverse_y) / log(2.0_c_float) + MIP_BIAS
        main_values%inverse_max_slope_compensation = 1.0_c_float / MAX_SLOPE_COMPENSATION
        main_values%backface_threshold = BACKFACE_THRESHOLD
        main_values%backface_boost = BACKFACE_BOOST
        main_values%view = view

        ! Vorpass: alle Stufen in einem Lauf; Bindungen über der Zahl der Stufen zeigen auf den Platzhalter.
        bound = compute_bindings()
        bound%sampled(1:2) = [depth_texture, surface_texture]
        bound%samplers(1:2) = self%nearest
        do level = 1, MAX_LEVELS
            if (level <= self%targets%levels) then
                bound%write_textures(level) = self%targets%packed
            else
                bound%write_textures(level) = self%placeholder
            end if
            bound%write_mips(level) = level - 1
        end do
        bound%write_textures(MAX_LEVELS + 1) = self%targets%result
        call self%prepass%run(command_buffer, bound, self%prepass%groups_for([width, height, 1]), &
                              c_loc(prepass_values), int(c_sizeof(prepass_values)))

        bound = compute_bindings()
        bound%sampled(1:3) = [self%targets%packed, surface_texture, self%table]
        bound%samplers(1:3) = self%nearest
        bound%write_textures(1) = self%targets%raw
        call self%main_pass%run(command_buffer, bound, self%main_pass%groups_for([width, height, 1]), &
                                c_loc(main_values), int(c_sizeof(main_values)))

        ! Trennbar über das Muster des Hauptdurchgangs, ein Faden je Bildpunkt: waagrecht in ein Zwischenbild (Summe
        ! und Zahl je Zeile), dann senkrecht ins Ergebnis; beide brauchen nur die Linse.
        bound = compute_bindings()
        bound%sampled(1:2) = [self%targets%packed, self%targets%raw]
        bound%samplers(1:2) = self%nearest
        bound%write_textures(1) = self%targets%lines
        call self%blur_horizontal%run(command_buffer, bound, self%blur_horizontal%groups_for([width, height, 1]), &
                                      c_loc(view%lens), int(c_sizeof(view%lens)))
        bound = compute_bindings()
        bound%sampled(1:3) = [self%targets%packed, self%targets%lines, self%targets%raw]
        bound%samplers(1:3) = self%nearest
        bound%write_textures(1) = self%targets%result
        call self%blur_vertical%run(command_buffer, bound, self%blur_vertical%groups_for([width, height, 1]), &
                                    c_loc(view%lens), int(c_sizeof(view%lens)))
        texture = self%targets%result
    end function run

    ! Tauscht die Zwischenbilder mit einem gehaltenen Satz (Ansichtsrechteck, post_targets); zweimal gerufen ist alles
    ! wie vorher.
    subroutine swap_targets(self, store)
        class(cortao_occlusion), intent(inout) :: self
        type(cortao_targets), intent(inout) :: store

        type(cortao_targets) :: held

        held = self%targets
        self%targets = store
        store = held
    end subroutine swap_targets

    ! Kerne, Sampler, Platzhalter und Nachschlagetabelle (einmal). Scheitert es, sagt eine Zeile warum und das Bild
    ! bleibt ohne Verdeckung.
    subroutine load_all(self)
        class(cortao_occlusion), intent(inout) :: self

        type(sdl_gpu_sampler_create_info) :: info
        integer(c_int8_t), allocatable :: bytes(:)
        integer :: unit, status, file_size
        logical :: ok, ok_prepass, ok_main, ok_h, ok_v

        self%loaded = .true.
        call self%prepass%load(self%device, "build/shaders/cortao_prepass.comp.spv", [8, 8, 1], ok_prepass, samplers=2, &
                               write_textures=MAX_LEVELS + 1, uniforms=1)
        call self%main_pass%load(self%device, "build/shaders/cortao_main.comp.spv", [16, 16, 1], ok_main, samplers=3, &
                                 write_textures=1, uniforms=1)
        call self%blur_horizontal%load(self%device, "build/shaders/cortao_tiled_blur_h.comp.spv", [8, 8, 1], ok_h, &
                                       samplers=2, write_textures=1, uniforms=1)
        call self%blur_vertical%load(self%device, "build/shaders/cortao_tiled_blur_v.comp.spv", [8, 8, 1], ok_v, &
                                     samplers=3, write_textures=1, uniforms=1)
        ok = ok_prepass .and. ok_main .and. ok_h .and. ok_v

        ! Nächster Nachbar, auch zwischen den Stufen, an der Kante geklemmt; den Rand 0 bilden die Shader nach.
        info%min_filter = SDL_GPU_FILTER_NEAREST
        info%mag_filter = SDL_GPU_FILTER_NEAREST
        info%mipmap_mode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
        info%address_mode_u = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_v = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%address_mode_w = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
        info%max_lod = 1000.0_c_float
        self%nearest = sdl_create_gpu_sampler(self%device, info)
        ok = ok .and. c_associated(self%nearest)

        ! Platzhalter für Stufenbindungen über der Zahl der Stufen: jede Bindung eine eigene Stufe.
        self%placeholder = storage_texture(self%device, [2**MAX_LEVELS, 2**MAX_LEVELS, 1], &
                                           SDL_GPU_TEXTUREFORMAT_R32_FLOAT, MAX_LEVELS, flat=.true.)
        ok = ok .and. c_associated(self%placeholder)

        open (newunit=unit, file=TABLE_PATH, access="stream", form="unformatted", status="old", action="read", &
              iostat=status)
        if (status == 0) then
            inquire (unit=unit, size=file_size)
            if (file_size == 2 * product(TABLE_EXTENT)) then
                allocate (bytes(file_size))
                read (unit, iostat=status) bytes
            else
                status = 1
            end if
            close (unit)
        end if
        if (status /= 0) then
            print '(2a)', "Verdeckung: Nachschlagetabelle fehlt oder ist unvollständig: ", TABLE_PATH
            ok = .false.
        else
            ! Als 2D-Textur, die Schichten untereinander (cortao_main.comp): 3D-Texturen bringen in jedem Lauf eine
            ! Warnung der Prüfschicht.
            self%table = sampled_texture(self%device, TABLE_PLANE, SDL_GPU_TEXTUREFORMAT_R16_UNORM, flat=.true.)
            ok = ok .and. c_associated(self%table)
            if (ok) call upload_texture_bytes(self%device, self%table, bytes, TABLE_PLANE, ok)
        end if
        if (.not. ok) then
            print '(a)', "Verdeckung: CORTAO nicht verfügbar, das Bild bleibt ohne Verdeckung"
            self%failed = .true.
        end if
    end subroutine load_all

    ! Zwischenbilder in der Größe der Szene; jede andere Größe (etwa ein Foto) legt sie neu an. Scheitert eine, gibt
    ! es die übrigen gleich wieder frei.
    subroutine resize(self, width, height)
        class(cortao_occlusion), intent(inout) :: self
        integer, intent(in) :: width, height

        integer :: levels
        logical :: failed

        call self%release_targets()
        ! So viele Stufen, bis die kleinste etwa SMALLEST_ROWS hoch ist, höchstens MAX_LEVELS.
        levels = 1
        do while (levels < MAX_LEVELS .and. height / 2**levels >= SMALLEST_ROWS)
            levels = levels + 1
        end do
        associate (set => self%targets)
            set%levels = levels
            set%packed = storage_texture(self%device, [width, height, 1], SDL_GPU_TEXTUREFORMAT_R32_FLOAT, levels, &
                                          flat=.true.)
            set%raw = storage_texture(self%device, [width, height, 1], SDL_GPU_TEXTUREFORMAT_R8_UNORM, flat=.true.)
            set%result = storage_texture(self%device, [width, height, 1], SDL_GPU_TEXTUREFORMAT_R8_UNORM, flat=.true.)
            ! Je Bildpunkt Summe und Zahl der waagrechten Zeile in 32 Bit (Summe in Einheiten von 1/4096, Zahl in fünf
            ! Bit, als 1,0 + Nutzlast · 2^-23; vier statt 16 Byte je Bildpunkt).
            set%lines = storage_texture(self%device, [width, height, 1], SDL_GPU_TEXTUREFORMAT_R32_FLOAT, flat=.true.)
            set%width = width
            set%height = height
            failed = .not. (c_associated(set%packed) .and. c_associated(set%raw) .and. c_associated(set%result) &
                            .and. c_associated(set%lines))
        end associate
        if (failed) then
            print '(a, i0, a, i0, 2a)', "Verdeckung: Zwischenbilder für ", width, " x ", height, &
                " lassen sich nicht anlegen, diese Größe bleibt ohne Verdeckung: ", sdl_get_error()
            ! Nur dieser Satz und diese Größe: Hauptbild, andere Rechtecke und andere Größen rechnen weiter.
            call self%release_targets()
            self%targets%width = width
            self%targets%height = height
            self%targets%failed = .true.
        end if
    end subroutine resize

    ! Gibt die Zwischenbilder der gerade eingesetzten Ansicht frei (die gehaltenen Sätze anderer Rechtecke bleiben).
    subroutine release_targets(self)
        class(cortao_occlusion), intent(inout) :: self

        if (.not. c_associated(self%device)) return
        associate (set => self%targets)
            if (c_associated(set%packed)) call sdl_release_gpu_texture(self%device, set%packed)
            if (c_associated(set%raw)) call sdl_release_gpu_texture(self%device, set%raw)
            if (c_associated(set%result)) call sdl_release_gpu_texture(self%device, set%result)
            if (c_associated(set%lines)) call sdl_release_gpu_texture(self%device, set%lines)
        end associate
        self%targets = cortao_targets()
    end subroutine release_targets

    ! Gibt alles frei und nimmt auch einen Fehlschlag zurück: Beim nächsten Lauf entsteht es neu.
    subroutine release(self)
        class(cortao_occlusion), intent(inout) :: self

        if (.not. c_associated(self%device)) return
        call self%release_targets()
        call self%prepass%release(self%device)
        call self%main_pass%release(self%device)
        call self%blur_horizontal%release(self%device)
        call self%blur_vertical%release(self%device)
        if (c_associated(self%nearest)) call sdl_release_gpu_sampler(self%device, self%nearest)
        if (c_associated(self%table)) call sdl_release_gpu_texture(self%device, self%table)
        if (c_associated(self%placeholder)) call sdl_release_gpu_texture(self%device, self%placeholder)
        self%nearest = c_null_ptr
        self%table = c_null_ptr
        self%placeholder = c_null_ptr
        self%loaded = .false.
        self%failed = .false.
        self%device = c_null_ptr
    end subroutine release

end module occlusion_cortao
