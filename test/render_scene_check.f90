! Area: render
! Eine Szene aus Modultest-Daten als Bild: Der Renderer zeichnet ohne Fenster (Treiber offscreen) das Modell
! assets/models/speculars.gltf (vier Kugeln mit PBR-Material) unter Sonne und Umgebungslicht, ohne Welt und Skript.
! Geprüft wird das Bildschirmfoto: Die Kugeln heben sich vom Hintergrund ab, die Sonnenseite ist heller als die
! abgewandte, nur die Kugel mit Spiegelung hat einen Glanzpunkt, und das Mittel liegt in einem sinnvollen Bereich. Das
! Bild bleibt in build/tmp/render_scene_check.png.
! Zweites Bild derselben Szene mit physikalischer Atmosphäre und Himmel bei Tag (build/tmp/render_scene_sky.png): Oben
! ist der Himmel blau und hell genug, zum Horizont hin weniger blau; die Vulkan-Prüfschicht bleibt ohne Meldung.
program render_scene_check
    use, intrinsic :: iso_c_binding, only: c_float, c_double, c_int32_t, c_associated
    use :: renderer, only: scene_renderer, camera_view, frame_scene, draw_batch
    use :: platform, only: game_window
    use :: textures, only: texture_cache
    use :: models, only: model_cache, model
    use :: light_probes, only: probe_grid
    use :: text_overlay, only: text_layer
    use :: images, only: decoded_image, decode_file
    use :: sdl3_hints, only: sdl_set_hint, SDL_HINT_VIDEO_DRIVER
    use :: atmosphere_light, only: sky_cache
    use :: atmosphere_reference, only: earth_transmission
    use :: validation_log, only: validation_poll, validation_summary
    implicit none

    character(len=*), parameter :: PICTURE = 'build/tmp/render_scene_check.png'
    character(len=*), parameter :: SKY_PICTURE = 'build/tmp/render_scene_sky.png'
    integer, parameter :: WIDTH = 320, HEIGHT = 180
    real(c_float), parameter :: BACKGROUND(3) = [0.02_c_float, 0.02_c_float, 0.03_c_float]
    type(game_window) :: window
    type(scene_renderer) :: painter
    type(texture_cache) :: images
    type(model_cache) :: shapes
    type(model) :: balls
    type(probe_grid) :: probes
    type(text_layer) :: overlay
    type(frame_scene) :: scene
    type(camera_view) :: camera
    type(draw_batch), allocatable, target :: batches(:)
    real(c_float), target :: transforms(4, 4, 1)
    integer(c_int32_t), target :: order(1) = [0]
    type(sky_cache), allocatable :: air_light
    real(c_double), allocatable :: linear(:, :), rgb(:, :, :)
    real(c_double) :: mean, background_level, lit, unlit, shine, dull, top(3), horizon(3)
    character(len=:), allocatable :: reports(:)
    integer :: i
    logical :: ok

    ok = sdl_set_hint(SDL_HINT_VIDEO_DRIVER, 'offscreen')
    call require(window%open('Szene prüfen', WIDTH, HEIGHT, .true., .true.), 'Fenster und GPU')
    call require(painter%init(window, 1, 1), 'Renderer')
    call require(images%init(window%gpu_device()), 'Ersatztexturen')
    call require(shapes%init(window%gpu_device()), 'Modellvorrat')
    call require(probes%init(window%gpu_device()), 'Messpunktersatz')
    call require(overlay%init(window%gpu_device(), painter%color_target_format(), painter%depth_target_format(), &
                              images%white()), 'Leere Textschicht')
    balls = shapes%get('assets/models/speculars.gltf', images)
    call require(allocated(balls%parts), 'Modell geladen')
    call require(size(balls%parts) == 4, 'vier Teile mit eigenem Material')

    ! Ein Auftrag je Teil mit dem Material des Teils, alle mit derselben Lage (Einheitsmatrix).
    allocate (batches(size(balls%parts)))
    do i = 1, size(balls%parts)
        batches(i)%mesh = balls%mesh
        batches(i)%first_index = balls%parts(i)%first_index
        batches(i)%index_count = balls%parts(i)%index_count
        batches(i)%texture = pick(balls%parts(i)%texture, images%white())
        batches(i)%normal_texture = pick(balls%parts(i)%normal_texture, images%flat_normal())
        batches(i)%surface_texture = pick(balls%parts(i)%surface_texture, images%white())
        batches(i)%base_color = balls%parts(i)%base_color
        batches(i)%surface = balls%parts(i)%surface
        batches(i)%specular = balls%parts(i)%specular
        batches(i)%first_instance = 0
        batches(i)%instance_count = 1
    end do
    transforms = 0
    do i = 1, 4
        transforms(i, i, 1) = 1
    end do
    scene%batches => batches
    scene%transforms => transforms
    scene%order => order
    scene%probe_texture = probes%texture
    scene%probe_field_texture = probes%field_texture
    scene%probe_sampler = probes%sampler
    scene%lights%sun_direction = [0.0_c_float, 0.6_c_float, 0.8_c_float]
    scene%lights%sun_color = 3.0_c_float
    scene%lights%ambient = 0.05_c_float
    scene%lights%auto_exposure = .false.
    scene%lights%exposure = 2.0_c_float
    ! Blick von vorn auf die Reihe der Kugeln (x von -4,3 bis 4,3, y von 0 bis 2).
    camera%eye = [0.0_c_float, 1.0_c_float, 9.0_c_float]
    camera%target = [0.0_c_float, 1.0_c_float, 0.0_c_float]
    call require(painter%screenshot(window, camera, scene, BACKGROUND, overlay, WIDTH, HEIGHT, PICTURE), 'Foto')

    call load_picture(PICTURE)
    mean = sum(linear) / size(linear)
    background_level = level(1, 8, 1, 8)
    ! Dritte Kugel (Mitte bei Spalte 183, Zeile 88): obere Hälfte zur Sonne, untere abgewandt.
    lit = level(178, 188, 72, 78)
    unlit = level(178, 188, 100, 106)
    ! Glanzpunkt: Die erste Kugel hat volle Spiegelung, die dritte keine.
    shine = maxval(linear(75:125, 65:110))
    dull = maxval(linear(160:205, 65:110))
    print '(a, 6f8.4)', 'Szene: Mittel, Hintergrund, Sonnen- und Schattenseite, Glanz mit und ohne ', &
        mean, background_level, lit, unlit, shine, dull
    call require(abs(level(WIDTH - 7, WIDTH, HEIGHT - 7, HEIGHT) - background_level) < 0.002_c_double, &
                 'Hintergrund gleichmäßig')
    call require(mean > background_level + 0.005_c_double .and. mean < 0.5_c_double, 'Mittel im erwarteten Bereich')
    call require(lit > background_level + 0.05_c_double, 'Kugel hebt sich vom Hintergrund ab')
    call require(lit > unlit + 0.05_c_double, 'Sonnenseite heller als die abgewandte')
    call require(shine > dull + 0.2_c_double, 'Material je Teil: Glanzpunkt nur mit Spiegelung')

    ! Dieselbe Szene unter der physikalischen Atmosphäre: Sonne 37 Grad hoch im Rücken der Kamera.
    allocate (air_light)
    scene%lights%atmosphere = .true.
    scene%lights%sky = .true.
    scene%lights%atmosphere_sun_color = real(earth_transmission(1.0_c_double, 0.6_c_double, &
        real(scene%lights%atmosphere_aerosol, c_double)), c_float)
    call air_light%update(scene%lights%sun_direction, scene%lights%atmosphere_source, scene%lights%atmosphere_aerosol, &
                          scene%lights%cloud_cover, scene%lights%cloud_height, scene%lights%atmosphere_sea_level)
    scene%lights%atmosphere_light = air_light%supply
    call require(painter%screenshot(window, camera, scene, BACKGROUND, overlay, WIDTH, HEIGHT, SKY_PICTURE), &
                 'Foto mit Himmel')
    call load_picture(SKY_PICTURE)
    ! Oberer Rand über die ganze Breite; Streifen knapp über dem Horizont (Zeile 90) links neben den Kugeln.
    top = [(sum(rgb(i, :, 1:12)) / size(rgb(i, :, 1:12)), i = 1, 3)]
    horizon = [(sum(rgb(i, 5:40, 78:86)) / size(rgb(i, 5:40, 78:86)), i = 1, 3)]
    print '(a, 6f8.4)', 'Himmel: Rot, Grün, Blau oben und am Horizont ', top, horizon
    call require(sum(top) / 3 > 0.02_c_double .and. sum(top) / 3 < 0.9_c_double, 'Himmel oben hell, nicht ausgebrannt')
    call require(top(3) > 1.3_c_double * top(1), 'Himmel oben blau')
    call require(top(3) / top(1) > horizon(3) / horizon(1) + 0.1_c_double, 'zum Horizont hin weniger blau')
    ! Erlaubt ist nur die Warnung aus SDLs eigener Barriere für Texturen mit drei Dimensionen (die Tabellen der
    ! Atmosphäre): Sie betrifft nur die Vorwärtskompatibilität mit maintenance9 und ist von der Engine aus nicht zu
    ! vermeiden. Die erste Zeile der Summe zählt nur; die Summe druckt window%close.
    call validation_poll(silent=.true.)
    reports = validation_summary()
    do i = 2, size(reports)
        call require(index(reports(i), 'WARNING-VkImageSubresourceRange-layerCount-compatibility') > 0, &
                     'Prüfschicht ohne Meldung')
    end do

    call painter%destroy(window)
    call overlay%destroy()
    call probes%destroy()
    call shapes%destroy()
    call images%destroy()
    call window%close()
    print '(a)', 'render_scene_check: alle Prüfungen bestanden'

contains

    function pick(texture, fallback) result(chosen)
        use, intrinsic :: iso_c_binding, only: c_ptr
        type(c_ptr), intent(in) :: texture, fallback
        type(c_ptr) :: chosen
        chosen = texture
        if (.not. c_associated(chosen)) chosen = fallback
    end function pick

    ! Liest ein Foto als lineare Farbe je Bildpunkt (sRGB dekodiert) und als Helligkeit (Mittel der drei Kanäle).
    subroutine load_picture(path)
        character(len=*), intent(in) :: path
        type(decoded_image) :: image
        integer :: x, y, channel, byte
        real(c_double) :: encoded

        image = decode_file(path)
        call require(image%valid(), 'Foto dekodieren')
        call require(image%width == WIDTH .and. image%height == HEIGHT, 'Fotogröße')
        if (allocated(rgb)) deallocate (rgb)
        allocate (rgb(3, WIDTH, HEIGHT))
        do y = 1, HEIGHT
            do x = 1, WIDTH
                do channel = 1, 3
                    byte = iand(int(image%rows(4 * (x - 1) + channel, y)), 255)
                    encoded = real(byte, c_double) / 255
                    if (encoded <= 0.04045_c_double) then
                        rgb(channel, x, y) = encoded / 12.92_c_double
                    else
                        rgb(channel, x, y) = ((encoded + 0.055_c_double) / 1.055_c_double)**2.4_c_double
                    end if
                end do
            end do
        end do
        linear = sum(rgb, dim=1) / 3
        call image%release()
    end subroutine load_picture

    ! Mittlere Helligkeit im Rechteck der Spalten x0..x1, Zeilen y0..y1.
    real(c_double) function level(x0, x1, y0, y1)
        integer, intent(in) :: x0, x1, y0, y1
        level = sum(linear(x0:x1, y0:y1)) / size(linear(x0:x1, y0:y1))
    end function level

    subroutine require(condition, label)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: label
        if (condition) return
        print '(2a)', 'FEHLER: ', label
        error stop 1
    end subroutine require

end program render_scene_check
