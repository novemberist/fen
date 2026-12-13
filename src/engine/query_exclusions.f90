! Ausschlussliste der Skript-Abfragen: eine feste Liste von Entitykennungen, die eine Anfrage nicht zählt. Sie gehört
! keiner einzelnen Abfrageart: `raycast`, `raycast-zones`, `raycast-all` und `volume-query` nehmen sie über `ignore =
! -2` (Skriptschlüssel `:listed`). Die Liste wirkt vor dem Formschnitt, vor der Wahl des nächsten Treffers und vor der
! Begrenzung der gespeicherten Treffer; Welt, Filter und Löser bleiben unberührt. Aufgelöst wird sie je Anfrage:
! vergangene oder unbekannte Kennungen schließen nichts aus.
module query_exclusions
    use, intrinsic :: iso_c_binding, only: c_int32_t
    use :: engine_world, only: drive_count, drive_limb, drive_owner, model_files, scene_entities
    use :: models, only: model
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    ! So viele Kennungen nennt ein Skript höchstens.
    integer, parameter, public :: MAX_QUERY_EXCLUSIONS = 64
    ! Wert von `ignore`, der statt einer einzelnen Entity diese Liste meint. Entitykennungen sind nie negativ.
    integer, parameter, public :: QUERY_EXCLUSIONS_LISTED = -2
    ! Die Plätze (ab 1) der ausgeschlossenen Entities, wie die Anfrage sie braucht: eine genannte Entity bringt ihr
    ! bewegtes Modell beziehungsweise ihren Körper und die Glieder mit, die ihren Knoten folgen.
    integer, parameter, public :: MAX_QUERY_EXCLUSION_PLACES = MAX_QUERY_EXCLUSIONS + 1024
    integer, public :: excluded_places(MAX_QUERY_EXCLUSION_PLACES) = 0, excluded_place_count = 0

    public :: query_exclusions_set, query_exclusions_build, query_exclusions_forget

    ! Die Kennungen, wie das Skript sie genannt hat; erst die Anfrage löst sie auf.
    integer(c_int32_t), save :: named(MAX_QUERY_EXCLUSIONS) = -1_c_int32_t
    integer, save :: named_count = 0

contains

    ! Ersetzt die Liste; eine leere Folge hebt sie auf. Doppelte Kennungen schaden nicht, gelten aber je einmal.
    subroutine query_exclusions_set(handles)
        integer(c_int32_t), intent(in) :: handles(:)

        integer :: i, n

        n = min(size(handles), MAX_QUERY_EXCLUSIONS)
        named_count = 0
        do i = 1, n
            named_count = named_count + 1
            named(named_count) = handles(i)
        end do
        excluded_place_count = 0
    end subroutine query_exclusions_set

    ! Löst die Liste für genau diese Anfrage auf: eigene Entity, ihr bewegtes Modell und dessen Körper, dazu die
    ! Glieder, die ihren Knoten folgen. Ohne lebende Kennung entsteht kein Eintrag; dieselbe Liste bleibt stehen,
    ! bis das Skript eine neue setzt.
    subroutine query_exclusions_build()
        integer :: i, j, place, handle, child, cursor, parent, limb

        excluded_place_count = 0
        do i = 1, named_count
            handle = int(named(i))
            place = scene_entities%resolve(handle)
            if (place < 0) cycle
            call add_place(place)
            ! Ein Modell an einer Kapsel hängt als Kind: Genannt wird je nach Spiel die Kapsel oder das Modell.
            if (has_rig(place + 1)) then
                parent = scene_entities%parent_of(place + 1)
                if (parent > 0) call add_place(parent - 1)
            else
                cursor = 0
                do
                    call scene_entities%next_child(place + 1, cursor, child)
                    if (child == 0) exit
                    if (has_rig(child)) then
                        call add_place(child - 1)
                        exit
                    end if
                end do
            end if
        end do
        ! Glieder einer Gliederpuppe: eigene Körper, deren Treffer als ihre Figur gemeldet werden. Der Besitzer im
        ! Eintrag ist die Entity mit dem Gerüst; genannt haben kann das Spiel die Kapsel oder das Modell — beide
        ! stehen jetzt in der Liste.
        if (drive_count > 0) then
            do j = 1, drive_count
                place = scene_entities%resolve(drive_owner(j))
                if (place < 0) cycle
                if (.not. place_listed(place + 1)) cycle
                limb = scene_entities%resolve(drive_limb(j))
                if (limb >= 0) call add_place(limb)
            end do
        end if

    contains

        function place_listed(slot) result(found)
            integer, intent(in) :: slot
            logical :: found
            integer :: k

            found = .false.
            do k = 1, excluded_place_count
                if (excluded_places(k) == slot) then
                    found = .true.
                    return
                end if
            end do
        end function place_listed

        subroutine add_place(entity)
            integer, intent(in) :: entity
            integer :: k

            if (entity < 0) return
            if (excluded_place_count >= size(excluded_places)) then
                ! Die Grenze selbst meldet sich einmal je Lauf; die Anfrage läuft mit den vorhandenen Plätzen weiter.
                call limit_miss("Ausschlussplätze", 1, size(excluded_places))
                return
            end if
            do k = 1, excluded_place_count
                if (excluded_places(k) == entity + 1) return
            end do
            excluded_place_count = excluded_place_count + 1
            excluded_places(excluded_place_count) = entity + 1
        end subroutine add_place

    end subroutine query_exclusions_build

    ! Eine Anfrage ohne `:listed` gilt ohne Ausschlüsse: Die aufgelöste Liste der vorigen Anfrage darf nicht
    ! nachwirken. Die genannten Kennungen bleiben stehen und gelten für die nächste `:listed`-Anfrage wieder.
    subroutine query_exclusions_forget()
        excluded_place_count = 0
    end subroutine query_exclusions_forget

    ! Ob die Entity auf diesem Platz (ab 1) ein bewegtes Modell mit Gerüst hat.
    function has_rig(slot) result(rigged)
        integer, intent(in) :: slot
        logical :: rigged

        type(model), pointer :: shown
        integer :: shape

        rigged = .false.
        shape = scene_entities%model_of(slot)
        if (shape < 1 .or. shape > model_files%count()) return
        shown => model_files%loaded_model(shape)
        rigged = allocated(shown%skeleton)
    end function has_rig

end module query_exclusions
