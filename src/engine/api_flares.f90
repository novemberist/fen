! Skript-Schnittstelle der gezielten Flares und der Bildauftrag daraus. Profile und Quellen hält flare_sources
! (src/render/flares.f90) statt engine_world: Der Auftrag trägt alles als Wert, kein Zeiger auf Spielzustand. Alle
! Setzer prüfen vollständig und liefern bei einem Fehler false, ohne etwas zu ändern; Anlegen meldet eine volle Liste
! mit einer Zeile und liefert −1. Dazu die Stärke der Dauerblendung für alle Quellen.
module api_flares
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use :: flares, only: flare_sources, flare_element, PLACE_NONE, PLACE_WORLD, PLACE_LIGHT, PLACE_SUN, MAX_FLARES, &
        MAX_FLARE_PROFILES
    use :: renderer, only: frame_scene
    use :: light_cells, only: light_stage_of
    use :: engine_world, only: light_used, light_on, light_count, light_position, light_direction, light_cone, light_range
    implicit none
    private

    public :: api_flare_profile_create, api_flare_profile_add, api_remove_flare_profile, api_flare_profile_size
    public :: api_flare_create, api_remove_flare, api_flare_set_position, api_flare_set_radius, api_flare_set_light
    public :: api_flare_set_sun, api_flare_set_strength, api_flare_set_color, api_flare_place, api_flare_count
    public :: api_set_light_glare, api_light_glare
    public :: engine_fill_flares, flares_light_removed, flares_clear_world, flares_stop

contains

    function api_flare_profile_create() result(profile)
        integer(c_int) :: profile

        profile = flare_sources%create_profile()
        if (profile < 0) print '(a, i0, a)', "Flare-Profil nicht angelegt: Es gibt schon ", MAX_FLARE_PROFILES, "."
    end function api_flare_profile_create

    function api_flare_profile_add(profile, kind, axis, size, aspect, red, green, blue, strength) result(ok)
        integer(c_int), intent(in) :: profile, kind
        real(c_float), intent(in) :: axis, size, aspect, red, green, blue, strength
        logical(c_bool) :: ok

        ok = flare_sources%add_element(profile, flare_element(kind=kind, axis=axis, size=size, aspect=aspect, &
                                                              color=[red, green, blue], strength=strength))
    end function api_flare_profile_add

    subroutine api_remove_flare_profile(profile)
        integer(c_int), intent(in) :: profile

        call flare_sources%remove_profile(profile)
    end subroutine api_remove_flare_profile

    function api_flare_profile_size(profile) result(count)
        integer(c_int), intent(in) :: profile
        integer(c_int) :: count

        count = int(flare_sources%profile_size(profile), c_int)
    end function api_flare_profile_size

    function api_flare_create(profile) result(flare)
        integer(c_int), intent(in) :: profile
        integer(c_int) :: flare

        flare = -1
        if (flare_sources%profile_size(profile) < 1) then
            print '(a)', "Flare nicht angelegt: Das Profil gibt es nicht oder es hat keine Elemente."
            return
        end if
        flare = flare_sources%create(profile)
        if (flare < 0) print '(a, i0, a)', "Flare nicht angelegt: Es gibt schon ", MAX_FLARES, "."
    end function api_flare_create

    subroutine api_remove_flare(flare)
        integer(c_int), intent(in) :: flare

        call flare_sources%remove(flare)
    end subroutine api_remove_flare

    function api_flare_set_position(flare, x, y, z, radius) result(ok)
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: x, y, z, radius
        logical(c_bool) :: ok

        ok = flare_sources%set_position(flare, [x, y, z], radius)
    end function api_flare_set_position

    function api_flare_set_radius(flare, radius) result(ok)
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: radius
        logical(c_bool) :: ok

        ok = flare_sources%set_radius(flare, radius)
    end function api_flare_set_radius

    function api_flare_set_light(flare, light) result(ok)
        integer(c_int), intent(in) :: flare, light
        logical(c_bool) :: ok

        logical :: alive

        alive = .false.
        if (light >= 0 .and. light < light_count) alive = light_used(light + 1)
        ok = flare_sources%set_light(flare, light, alive)
    end function api_flare_set_light

    function api_flare_set_sun(flare, enabled) result(ok)
        integer(c_int), intent(in) :: flare
        logical(c_bool), intent(in) :: enabled
        logical(c_bool) :: ok

        ok = flare_sources%set_sun(flare, logical(enabled))
    end function api_flare_set_sun

    function api_flare_set_strength(flare, strength) result(ok)
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: strength
        logical(c_bool) :: ok

        ok = flare_sources%set_strength(flare, strength)
    end function api_flare_set_strength

    function api_flare_set_color(flare, red, green, blue) result(ok)
        integer(c_int), intent(in) :: flare
        real(c_float), intent(in) :: red, green, blue
        logical(c_bool) :: ok

        ok = flare_sources%set_color(flare, [red, green, blue])
    end function api_flare_set_color

    ! Art des Orts: 0 keiner, 1 Welt, 2 Lampe, 3 Sonne; −1 für eine Kennung, die es nicht (mehr) gibt.
    function api_flare_place(flare) result(place)
        integer(c_int), intent(in) :: flare
        integer(c_int) :: place

        place = int(flare_sources%place_of(flare), c_int)
    end function api_flare_place

    ! Zahl der belegten Quellen (what 0) oder Profile (what 1).
    function api_flare_count(what) result(count)
        integer(c_int), intent(in) :: what
        integer(c_int) :: count

        count = int(flare_sources%sources_used(), c_int)
        if (what == 1) count = int(flare_sources%profiles_used(), c_int)
    end function api_flare_count

    ! Dauerblendung: Stärke des Schleiers um alle sichtbaren Quellen, 0 (aus) bis 1. Fehler: false, unverändert.
    function api_set_light_glare(strength) result(ok)
        real(c_float), intent(in) :: strength
        logical(c_bool) :: ok

        ok = flare_sources%set_glare(strength)
    end function api_set_light_glare

    function api_light_glare() result(strength)
        real(c_float) :: strength

        strength = flare_sources%glare
    end function api_light_glare

    ! Bildauftrag: alle Quellen mit Ort, Farbe und Stärke in der Folge ihrer Plätze; Lampen zu Ort und Kegel
    ! aufgelöst (eine ausgeschaltete Lampe zeigt nichts). Nach jedem Zusammenstellen der Szene im Hauptprogramm.
    subroutine engine_fill_flares(scene)
        type(frame_scene), intent(inout) :: scene

        integer :: slot, light, n, owner

        scene%flares%count = 0
        scene%flares%glare = flare_sources%glare
        n = 0
        do slot = 1, MAX_FLARES
            associate (source => flare_sources%sources(slot))
                if (.not. source%used .or. source%place == PLACE_NONE) cycle
                if (source%strength <= 0.0_c_float .or. all(source%color <= 0.0_c_float)) cycle
                owner = source%profile
                n = n + 1
                scene%flares%cone(:, n) = 0.0_c_float
                scene%flares%reach(n) = 0.0_c_float
                scene%flares%radius(n) = source%radius
                scene%flares%color(:, n) = source%color * source%strength
                select case (source%place)
                case (PLACE_SUN)
                    scene%flares%place(n) = PLACE_SUN
                    scene%flares%position(:, n) = 0.0_c_float
                case (PLACE_LIGHT)
                    light = source%light + 1
                    if (light < 1 .or. light > light_count) then
                        n = n - 1
                        cycle
                    end if
                    ! Lichter einer Bühne gehören nicht zur Welt.
                    if (.not. (light_used(light) .and. light_on(light)) .or. light_stage_of(light) /= 0) then
                        n = n - 1
                        cycle
                    end if
                    scene%flares%place(n) = PLACE_WORLD
                    scene%flares%position(:, n) = light_position(:, light)
                    ! Die Blendung nimmt mit dem Abstand ab, Maß ist die Reichweite der Lampe (die Flares selbst nicht).
                    scene%flares%reach(n) = light_range(light)
                    if (light_cone(2, light) > 0.0_c_float) &
                        scene%flares%cone(:, n) = [light_direction(:, light), light_cone(:, light)]
                case default
                    scene%flares%place(n) = PLACE_WORLD
                    scene%flares%position(:, n) = source%position
                end select
                scene%flares%elements(n) = flare_sources%profiles(owner)%count
                scene%flares%element(:, n) = flare_sources%profiles(owner)%elements
            end associate
        end do
        scene%flares%count = n
    end subroutine engine_fill_flares

    ! Eine Lampe wurde entfernt (api_light_remove): Quellen an ihr verlieren die Bindung sofort.
    subroutine flares_light_removed(light)
        integer(c_int), intent(in) :: light

        call flare_sources%light_removed(light)
    end subroutine flares_light_removed

    ! Weltleeren: Quellen und Dauerblendung gehen, Profile bleiben.
    subroutine flares_clear_world()
        call flare_sources%clear_sources()
    end subroutine flares_clear_world

    subroutine flares_stop()
        call flare_sources%clear_all()
    end subroutine flares_stop

end module api_flares
