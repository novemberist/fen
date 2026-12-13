! Skript-API für Partikel: Quellen anlegen, einstellen, ausstoßen lassen (src/scene/effects.f90).
module api_effects
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_null_ptr
    use :: project, only: asset_path
    use :: effects, only: COLLIDE_SOLID, MAX_EMITTERS, SHAPE_RING
    use :: engine_world, only: emitter_images, particles, texture_files, view_camera
    implicit none
    private

    public :: api_emitter_set_image, api_emitter_set_middle
    public :: api_emitter_burst, api_emitter_create, api_emitter_remove, api_emitter_set_box, api_emitter_set_color, &
        api_emitter_set_follow, api_emitter_set_forces, api_emitter_set_life, api_emitter_set_look, api_emitter_set_position, &
        api_emitter_set_rate, api_emitter_set_size, api_emitter_set_velocity, api_emitter_set_wind, api_particle_count, &
        api_emitter_set_collision, api_emitter_set_shape, api_particle_strikes, api_emitter_room

contains

    ! Ob es die Quelle mit dieser Nummer (ab 0) gibt.
    function known(id) result(ok)
        integer(c_int), intent(in) :: id
        logical :: ok

        ok = id >= 0 .and. id < MAX_EMITTERS
        if (ok) ok = particles%emitters(id + 1)%used
    end function known

    ! Aufschlagen: mode 0 an nichts, 1 an der obersten Fläche über dem Ort (Dächer, Boden: für Regen und Schnee,
    ! billig auch für Tausende), 2 an allem Unbeweglichen (ein Strahl je Partikel und Schritt: für Funken und
    ! Hülsen). bounce: Anteil des Tempos, mit dem ein Partikel abspringt (0: es vergeht). splash: eine zweite Quelle
    ! (oder -1), die am Ort des Aufschlags ausstößt, und wie viele je Aufschlag (ein Bruchteil gilt als Chance).
    subroutine api_emitter_set_collision(id, mode, bounce, splash, splash_count)
        integer(c_int), intent(in) :: id, mode, splash
        real(c_float), intent(in) :: bounce, splash_count

        if (.not. known(id)) return
        particles%emitters(id + 1)%collide = min(max(int(mode), 0), COLLIDE_SOLID)
        particles%emitters(id + 1)%bounce = min(max(bounce, 0.0_c_float), 1.0_c_float)
        particles%emitters(id + 1)%splash = 0
        if (known(splash) .and. splash /= id) particles%emitters(id + 1)%splash = int(splash) + 1
        particles%emitters(id + 1)%splash_count = max(splash_count, 0.0_c_float)
    end subroutine api_emitter_set_collision

    ! Gestalt der Partikel im Bild: 0 Scheibchen zur Kamera, 1 flach auf dem Boden liegend, 2 flach als Ring.
    subroutine api_emitter_set_shape(id, shape)
        integer(c_int), intent(in) :: id, shape

        if (known(id)) particles%emitters(id + 1)%shape = min(max(int(shape), 0), SHAPE_RING)
    end subroutine api_emitter_set_shape

    ! Gibt den Partikeln der Quelle ein Bild statt des weichen Scheibchens (leerer Pfad: wieder Scheibchen). Die
    ! Farben des Bilds werden mit der Farbe des Partikels malgenommen, seine Deckkraft mit dessen Deckkraft.
    subroutine api_emitter_set_image(id, path)
        integer(c_int), intent(in) :: id
        character(len=*), intent(in) :: path

        if (.not. known(id)) return
        if (len_trim(path) == 0) then
            particles%emitters(id + 1)%imaged = .false.
            emitter_images(id + 1) = c_null_ptr
            return
        end if
        emitter_images(id + 1) = texture_files%get(asset_path(path))
        ! Ohne Gerät gibt es keine Textur; die Quelle zählt trotzdem als eine mit Bild.
        particles%emitters(id + 1)%imaged = c_associated(emitter_images(id + 1)) .or. .not. texture_files%has_device()
    end subroutine api_emitter_set_image

    ! Dritte Stützstelle der Farbe: Zum Anteil at des Lebens (zwischen 0 und 1; 0 schaltet ab) hat ein Partikel
    ! diese Farbe und Deckkraft, davor und danach geht es geradlinig von der Anfangs- zur Endfarbe.
    subroutine api_emitter_set_middle(id, at, red, green, blue, alpha)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: at, red, green, blue, alpha

        if (.not. known(id)) return
        particles%emitters(id + 1)%middle_at = min(max(at, 0.0_c_float), 1.0_c_float)
        particles%emitters(id + 1)%middle = [red, green, blue, alpha]
    end subroutine api_emitter_set_middle

    ! Wie viele Partikel seit dem Start aufgeschlagen sind.
    function api_particle_strikes() result(count)
        integer(c_int) :: count

        count = int(particles%strikes, c_int)
    end function api_particle_strikes

    ! Wie viele Quellen noch frei sind (entity_effects fragt das vor jedem Aufstellen, wenn der Vorrat einmal
    ! erschöpft war; particles_report dafür kostete bei 512 Quellen rund 5 ms je Aufruf).
    function api_emitter_room() result(room)
        integer(c_int) :: room

        room = int(MAX_EMITTERS - count(particles%emitters%used), c_int)
    end function api_emitter_room

    function api_emitter_create() result(id)
        integer(c_int) :: id

        id = int(particles%create() - 1, c_int)
        if (id < 0) print '(a, i0, a)', "emitter_create: höchstens ", MAX_EMITTERS, " Quellen"
    end function api_emitter_create

    subroutine api_emitter_remove(id)
        integer(c_int), intent(in) :: id

        if (known(id)) call particles%remove(int(id) + 1)
    end subroutine api_emitter_remove

    subroutine api_emitter_set_position(id, x, y, z)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y, z

        if (known(id)) particles%emitters(id + 1)%position = [x, y, z]
    end subroutine api_emitter_set_position

    subroutine api_emitter_set_box(id, half_x, half_y, half_z)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: half_x, half_y, half_z

        if (known(id)) particles%emitters(id + 1)%box = abs([half_x, half_y, half_z])
    end subroutine api_emitter_set_box

    subroutine api_emitter_set_follow(id, on)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: on

        if (known(id)) particles%emitters(id + 1)%follow = logical(on)
    end subroutine api_emitter_set_follow

    subroutine api_emitter_set_rate(id, per_second)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: per_second

        if (known(id)) particles%emitters(id + 1)%rate = max(per_second, 0.0_c_float)
    end subroutine api_emitter_set_rate

    subroutine api_emitter_set_velocity(id, x, y, z, spread)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: x, y, z, spread

        if (.not. known(id)) return
        particles%emitters(id + 1)%velocity = [x, y, z]
        particles%emitters(id + 1)%spread = max(spread, 0.0_c_float)
    end subroutine api_emitter_set_velocity

    subroutine api_emitter_set_life(id, seconds, variation)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: seconds, variation

        if (.not. known(id)) return
        particles%emitters(id + 1)%life = max(seconds, 0.01_c_float)
        particles%emitters(id + 1)%life_variation = min(max(variation, 0.0_c_float), 0.95_c_float)
    end subroutine api_emitter_set_life

    subroutine api_emitter_set_wind(id, share)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: share

        if (known(id)) particles%emitters(id + 1)%windy = share
    end subroutine api_emitter_set_wind

    subroutine api_emitter_set_forces(id, gravity, drag)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: gravity, drag

        if (.not. known(id)) return
        particles%emitters(id + 1)%gravity = gravity
        particles%emitters(id + 1)%drag = max(drag, 0.0_c_float)
    end subroutine api_emitter_set_forces

    subroutine api_emitter_set_size(id, first, last)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: first, last

        if (known(id)) particles%emitters(id + 1)%size = max([first, last], 0.0_c_float)
    end subroutine api_emitter_set_size

    ! last: 0 für die Farbe am Anfang des Lebens, 1 für die am Ende.
    subroutine api_emitter_set_color(id, last, red, green, blue, alpha)
        integer(c_int), intent(in) :: id, last
        real(c_float), intent(in) :: red, green, blue, alpha

        if (known(id)) particles%emitters(id + 1)%color(:, merge(2, 1, last /= 0)) = [red, green, blue, alpha]
    end subroutine api_emitter_set_color

    subroutine api_emitter_set_look(id, additive, glow, stretch)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: additive
        real(c_float), intent(in) :: glow, stretch

        if (.not. known(id)) return
        particles%emitters(id + 1)%additive = logical(additive)
        particles%emitters(id + 1)%glow = min(max(glow, 0.0_c_float), 1.0_c_float)
        particles%emitters(id + 1)%stretch = max(stretch, 0.0_c_float)
    end subroutine api_emitter_set_look

    subroutine api_emitter_burst(id, amount)
        integer(c_int), intent(in) :: id, amount

        if (known(id)) call particles%burst(int(id) + 1, int(amount), view_camera%eye)
    end subroutine api_emitter_burst

    function api_particle_count() result(count)
        integer(c_int) :: count

        count = int(particles%count, c_int)
    end function api_particle_count

end module api_effects
