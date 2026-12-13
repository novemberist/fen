! Welches Licht der Szene gehört zu welcher Entity? Die Szene legt aus der Komponente `light` eines Knotens ein
! Punktlicht an und trägt dessen Nummer hier ein (add-light); `engine.light-of` liest sie zurück. Die Zuordnung ist eine
! Kennung der Entity (Platz und Generation, wie überall in der Skript-API), keine Platznummer: Ein neuer Gegenstand auf
! einem frei gewordenen Platz trifft damit nie das Licht des alten.
module entity_lights
    use, intrinsic :: iso_c_binding, only: c_int
    use :: light_cells, only: MAX_LIGHTS
    use :: engine_world, only: light_used, scene_entities
    implicit none
    private

    ! Kennung der Entity je Lichtplatz; -1 heißt: das Licht hat keine Entity (vom Skript angelegt).
    integer :: light_owner(MAX_LIGHTS) = -1

    public :: entity_light_set, entity_light_of, entity_light_forget, clear_entity_lights, entity_light_owners

contains

    ! Trägt ein, dass das Licht der Entity gehört. Eine Entity trägt höchstens ein Licht: Eine bisherige Zuordnung
    ! derselben Entity geht über. Ungültige Angaben bleiben ohne Wirkung.
    subroutine entity_light_set(entity_handle, light)
        integer, intent(in) :: entity_handle, light

        integer :: slot, handle, i

        if (light < 0 .or. light >= MAX_LIGHTS) return
        if (.not. light_used(light + 1)) return
        slot = scene_entities%resolve(entity_handle)
        if (slot < 0) return
        handle = scene_entities%handle_of(slot)
        do i = 1, MAX_LIGHTS
            if (light_owner(i) == handle) light_owner(i) = -1
        end do
        light_owner(light + 1) = handle
    end subroutine entity_light_set

    ! Die Nummer des Lichts dieser Entity; -1, wenn sie keines hat, es sie nicht (mehr) gibt oder das Licht inzwischen
    ! zurückgegeben wurde. Eine veraltete Zuordnung wird dabei vergessen.
    function entity_light_of(entity_handle) result(light)
        integer, intent(in) :: entity_handle
        integer :: light

        integer :: slot, handle, i

        light = -1
        slot = scene_entities%resolve(entity_handle)
        if (slot < 0) return
        handle = scene_entities%handle_of(slot)
        do i = 1, MAX_LIGHTS
            if (light_owner(i) /= handle) cycle
            if (light_used(i)) then
                light = i - 1
            else
                light_owner(i) = -1
            end if
            return
        end do
    end function entity_light_of

    ! Godot-Abgleich 6d: die Kennungen aller lebenden Entities mit einem vergebenen Licht, in der Folge der Lichter (ein
    ! Durchgang über die Lichtplätze statt light_of je Entity). count: wie viele in owners stehen.
    subroutine entity_light_owners(owners, count)
        integer, intent(out) :: owners(MAX_LIGHTS)
        integer, intent(out) :: count

        integer :: i

        count = 0
        do i = 1, MAX_LIGHTS
            if (light_owner(i) < 0) cycle
            if (.not. light_used(i)) cycle
            if (scene_entities%resolve(light_owner(i)) < 0) cycle
            count = count + 1
            owners(count) = light_owner(i)
        end do
    end subroutine entity_light_owners

    ! Das Licht ist fort (light_remove): Seine Zuordnung fällt mit.
    subroutine entity_light_forget(light)
        integer, intent(in) :: light

        if (light < 0 .or. light >= MAX_LIGHTS) return
        light_owner(light + 1) = -1
    end subroutine entity_light_forget

    ! Weltleeren: Alle Lichter gehen, also auch alle Zuordnungen.
    subroutine clear_entity_lights()
        light_owner = -1
    end subroutine clear_entity_lights

end module entity_lights
