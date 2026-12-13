! Partikel und die Welt: die Karte der obersten Höhen um die Kamera, an der Regen und Schnee aufschlagen (statt
! durch Dächer zu fallen), und Strahlen gegen die Kollision für die Partikel einzelner Effekte (Funken, Hülsen).
module engine_particles
    use, intrinsic :: iso_c_binding, only: c_float
    use :: bodies, only: BODY_STATIC, ray_hit
    use :: effects, only: COLLIDE_COVER, COLLIDE_SOLID
    use :: engine_world, only: nav_job, particles, physics, scene_entities, static_changed
    use :: static_columns, only: column_bins
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: particle_cover, particle_strikes, note_static_change

    ! Die Karte: COVER_CELLS Zellen je Seite, jede COVER_CELL groß, um die Kamera. Neu abgetastet wird, wenn die
    ! Kamera sich so weit von der Mitte entfernt hat, oder wenn sich die Zahl der unbeweglichen Körper ändert.
    integer, parameter :: COVER_CELLS = 128
    real(c_float), parameter :: COVER_CELL = 0.5_c_float
    real(c_float), parameter :: COVER_DRIFT = 12.0_c_float
    ! Von so hoch über der Kamera fallen die Strahlen der Karte.
    real(c_float), parameter :: COVER_TOP = 400.0_c_float
    ! So viele Strahlen je Schritt für Partikel, die an allem aufschlagen; was darüber hinausgeht, fliegt in diesem
    ! Schritt ungeprüft weiter.
    integer, parameter :: SOLID_RAYS = 256

    real(c_float) :: cover_centre(2) = huge(1.0_c_float)
    integer :: cover_statics = -1
    ! Die Karte, wie sie zuletzt an die Partikel ging: Ändert sich nur ein Teil der Welt, wird nur der neu abgetastet.
    real(c_float), allocatable :: cover_heights(:, :)
    ! Wo die Runde der Strahlen im nächsten Schritt weitergeht, damit bei vielen Partikeln alle drankommen.
    integer :: next_solid = 1

contains

    ! Hält die Karte der obersten Höhen um die Kamera aktuell; nur wenn eine Quelle an ihr aufschlagen lässt.
    subroutine particle_cover(eye)
        real(c_float), intent(in) :: eye(3)

        real(c_float), parameter :: DOWN(3) = [0.0_c_float, -1.0_c_float, 0.0_c_float]
        type(column_bins) :: bins
        type(ray_hit) :: hit
        real(c_float) :: corner(2)
        integer :: i, j, first(2), last(2)
        logical :: moved, noted

        if (.not. any(particles%emitters%used .and. particles%emitters%collide == COLLIDE_COVER)) return
        moved = maxval(abs(eye([1, 3]) - cover_centre)) >= COVER_DRIFT
        noted = static_changed(1) <= static_changed(3)
        if (.not. moved .and. physics%static_count == cover_statics .and. .not. noted) return
        first = 1
        last = COVER_CELLS
        if (moved .or. .not. allocated(cover_heights)) then
            ! Auf das Raster der Zellen gerückt: So tastet dieselbe Gegend immer dieselben Stellen ab.
            cover_centre = COVER_CELL * real(nint(eye([1, 3]) / COVER_CELL), c_float)
            if (.not. allocated(cover_heights)) allocate (cover_heights(COVER_CELLS, COVER_CELLS))
        end if
        corner = cover_centre - 0.5_c_float * COVER_CELL * real(COVER_CELLS, c_float)
        if (.not. moved .and. noted) then
            ! Nur wo sich Unbewegliches geändert hat (eine Kachel der Welt kam oder ging): Ein Strahl fällt senkrecht,
            ! andere Zellen sehen dieselben Körper wie zuvor.
            first = max(1, floor((static_changed(1:2) - corner) / COVER_CELL) + 1)
            last = min(COVER_CELLS, floor((static_changed(3:4) - corner) / COVER_CELL) + 1)
        end if
        static_changed = [huge(1.0_c_float), huge(1.0_c_float), -huge(1.0_c_float), -huge(1.0_c_float)]
        cover_statics = physics%static_count
        if (any(first > last)) return
        call bins%sort(corner, COVER_CELL, COVER_CELLS)
        do j = first(2), last(2)
            do i = first(1), last(1)
                hit = bins%ray(i, j, [corner(1) + (real(i, c_float) - 0.5_c_float) * COVER_CELL, eye(2) + COVER_TOP, &
                                      corner(2) + (real(j, c_float) - 0.5_c_float) * COVER_CELL], DOWN, &
                               2.0_c_float * COVER_TOP, .false.)
                cover_heights(i, j) = merge(hit%point(2), -huge(1.0_c_float), hit%entity >= 0)
            end do
        end do
        call particles%set_cover(corner, COVER_CELL, cover_heights)
    end subroutine particle_cover

    ! Der unbewegliche Körper auf dem Platz slot ist neu oder verschwindet gleich: Sein Grundriss wird zum Bereich
    ! gezählt, in dem die Karte neu abtasten muss. Nach dem Anlegen oder vor dem Entfernen aufzurufen.
    subroutine note_static_change(slot)
        integer, intent(in) :: slot

        real(c_float) :: low(3), high(3), middle(2), reach
        logical :: exists

        if (.not. allocated(physics%kind)) return
        if (slot < 1 .or. slot > size(physics%kind)) return
        if (physics%kind(slot) /= BODY_STATIC) return
        call scene_entities%body_frame(physics, slot, low, high, exists)
        if (.not. exists) return
        static_changed(1) = min(static_changed(1), low(1))
        static_changed(2) = min(static_changed(2), low(3))
        static_changed(3) = max(static_changed(3), high(1))
        static_changed(4) = max(static_changed(4), high(3))
        ! Dasselbe für das Wegnetz (api_nav_advance baut die betroffenen Zeilen neu), aber unabhängig von der Drehung:
        ! Direkt nach dem Anlegen kennt die Körperwelt die Drehung der Entity noch nicht (erst ein Strahl oder der
        ! Schritt übernimmt sie), der Rahmen stimmt also nur für irgendeine. Jede Drehung um die Hochachse liegt im
        ! Kreis um seine Mitte durch seine Ecken.
        middle = 0.5_c_float * (low([1, 3]) + high([1, 3]))
        reach = 0.5_c_float * norm2(high([1, 3]) - low([1, 3]))
        nav_job%changed(1:2) = min(nav_job%changed(1:2), middle - reach)
        nav_job%changed(3:4) = max(nav_job%changed(3:4), middle + reach)
    end subroutine note_static_change

    ! Nach dem Schritt der Partikel: Was an allem aufschlagen soll, bekommt einen Strahl entlang seines Wegs in
    ! diesem Schritt; trifft er Unbewegliches, schlägt das Partikel dort auf.
    subroutine particle_strikes(dt, eye)
        real(c_float), intent(in) :: dt, eye(3)

        type(ray_hit) :: hit
        real(c_float) :: step(3), from(3), length
        integer :: i, living, sent, looked

        if (.not. any(particles%emitters%used .and. particles%emitters%collide == COLLIDE_SOLID)) return
        living = particles%count
        if (living == 0) return
        sent = 0
        i = min(next_solid, living)
        do looked = 1, living
            i = i + 1
            if (i > living) i = 1
            if (particles%emitters(particles%source(i))%collide /= COLLIDE_SOLID) cycle
            if (particles%age(i) >= particles%life(i)) cycle
            step = [particles%vx(i), particles%vy(i), particles%vz(i)] * dt
            length = norm2(step)
            if (length < 1.0e-5_c_float) cycle
            if (sent == SOLID_RAYS) then
                call limit_miss("Partikelstrahlen je Schritt", 1, SOLID_RAYS)
                exit
            end if
            sent = sent + 1
            from = [particles%x(i), particles%y(i), particles%z(i)] - step
            hit = scene_entities%raycast_bodies(physics, from, step, length, -1, static_only=.true.)
            if (hit%entity >= 0) call particles%strike(i, hit%point, hit%normal, eye)
        end do
        next_solid = i
    end subroutine particle_strikes

end module engine_particles
