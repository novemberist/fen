! Dichte Liste der Entities mit laufendem Bewegungsablauf oder Überblenden (Gutachten ECS, Vorschlag 1): Der
! Animationsschritt (engine_advance_animations) und die Summe des Bildes (engine_look_sum) laufen über sie statt über
! alle Plätze bis zur Hochwassermarke. Die Liste ist nach Platz geordnet, damit Ereignisse in derselben Folge kommen
! wie beim Lauf über alle Plätze. Eingetragen wird beim Start (play, blend, Abzug), ausgetragen beim Stoppen, beim
! Modellwechsel ohne laufendes Überblenden, am Ende eines Überblendens in die Ruhelage, bei despawn und clear-world.
module engine_animation_list
    use :: engine_world, only: animation_clip, animation_count, animation_fade, animation_fade_length, animation_from, &
        animation_list, animation_listed, ENTITY_CAPACITY, scene_entities
    implicit none
    private

    public :: list_animation, unlist_animation, unlist_idle_animation, clear_animation_list, &
        animation_idle

contains

    ! Ob die Entity auf dem Platz entity (ab 0) im Animationsschritt nichts zu tun hat: kein Ablauf, kein Überblenden.
    logical function animation_idle(entity)
        integer, intent(in) :: entity

        animation_idle = animation_clip(entity) == 0 .and. animation_from(entity) == 0
        if (animation_idle) animation_idle = .not. (animation_fade(entity) < animation_fade_length(entity))
    end function animation_idle

    ! Nimmt den Platz entity (ab 0) an seiner Stelle in der Folge auf; schon eingetragen bleibt er, wo er ist.
    subroutine list_animation(entity)
        integer, intent(in) :: entity

        integer :: at, k

        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        if (animation_listed(entity)) return
        at = position(entity)
        do k = animation_count, at, -1
            animation_list(k + 1) = animation_list(k)
        end do
        animation_list(at) = entity
        animation_count = animation_count + 1
        animation_listed(entity) = .true.
    end subroutine list_animation

    subroutine unlist_animation(entity)
        integer, intent(in) :: entity

        integer :: at, k

        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        if (.not. animation_listed(entity)) return
        at = position(entity)
        do k = at, animation_count - 1
            animation_list(k) = animation_list(k + 1)
        end do
        animation_count = animation_count - 1
        animation_listed(entity) = .false.
    end subroutine unlist_animation

    ! Trägt aus, wenn nichts mehr läuft (nach einem Modellwechsel kann ein Überblenden noch laufen).
    subroutine unlist_idle_animation(entity)
        integer, intent(in) :: entity

        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        if (animation_idle(entity)) call unlist_animation(entity)
    end subroutine unlist_idle_animation

    subroutine clear_animation_list()
        integer :: k

        do k = 1, animation_count
            animation_listed(animation_list(k)) = .false.
        end do
        animation_count = 0
    end subroutine clear_animation_list

    ! Erste Stelle der Liste, deren Platz nicht kleiner ist als entity (animation_count + 1, wenn keine).
    integer function position(entity)
        integer, intent(in) :: entity

        integer :: low, high, middle

        low = 1
        high = animation_count + 1
        do while (low < high)
            middle = (low + high) / 2
            if (animation_list(middle) < entity) then
                low = middle + 1
            else
                high = middle
            end if
        end do
        position = low
    end function position

end module engine_animation_list
