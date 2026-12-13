! Die Mischart einer einzelnen Entity je Materialteil zur Laufzeit (set-entity-blend), ohne andere Entities
! desselben Modells. Die Arten sind die von set-model-blend. Beim Zusammenstellen der Szene ersetzt der Wert nur die
! Angaben des Zeichenauftrags, die die Mischung bestimmen (durchsichtig, addierend, Zielmischung, Alphaschwelle), wie
! api_model_set_blend sie am Teil setzt (Ausnahme: entity_blend_batch); Modell, Teil und Schattenkarte bleiben. Ein
! Exemplar mit eigener Art steht in einem eigenen Lauf (entity_blend_run), Durchsichtiges geht über den gemeinsamen
! Tiefensortierweg. Ohne gesetzte Art gibt es weder Feld noch Suche, und jedes Bild bleibt, wie es war.
module api_entity_blend
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int, c_int32_t
    use :: engine_world, only: model_files, scene_entities, ENTITY_CAPACITY, MAX_MODELS
    use :: models, only: model, model_part
    use :: renderer, only: draw_batch
    use :: api_models, only: part_chosen
    implicit none
    private

    public :: api_set_entity_blend, api_entity_blend_mode, entity_blends_active, any_entity_blends, entity_blend_run, &
        entity_blend_set, entity_blend_batch, forget_entity_blends, reset_entity_blends

    ! Die Arten als Zahl (Eintrag und Rückgabe von api_entity_blend_mode): 1 opaque, 2 alpha, 3 add, 4 multiply,
    ! 5 multiply2, 6 multiply-add, 7 screen; ab 4 ist es 3 + die Zielmischung (model_part%destination_blend 1..4).
    integer, parameter :: BLEND_OPAQUE = 1, BLEND_ADD = 3, BLEND_DESTINATIONS = 3

    ! Ein Eintrag je Entity und Teil; die Entities halten eine Kette, frei gewordene Einträge liegen an der Freiliste.
    ! owner ist die Kennung beim Setzen: Eine Kette eines neu besetzten Platzes gilt nicht (forget räumt sie ohnehin).
    type :: blend_entry
        integer :: part = 0
        integer :: mode = 0
        integer :: owner = -1
        integer :: next = -1
    end type
    type(blend_entry), allocatable, save :: entries(:)
    integer, allocatable, save :: first_entry(:)
    integer, save :: entry_count = 0, live = 0, free_entry = -1

contains

    ! Die Zahl einer Art der Skript-API, 0 für leer und Unbekanntes.
    pure integer function mode_code(mode) result(code)
        character(len=*), intent(in) :: mode
        select case (mode)
        case ("opaque"); code = 1
        case ("alpha"); code = 2
        case ("add"); code = 3
        case ("multiply"); code = 4
        case ("multiply2"); code = 5
        case ("multiply-add"); code = 6
        case ("screen"); code = 7
        case default; code = 0
        end select
    end function mode_code

    ! Setzt die Mischart mode für Teil part (ab 1) der Entity; mit part 0 für alle Teile mit dem Material dieses
    ! Namens, ohne Namen für alle Teile (wie api_model_set_blend). Leer nimmt die eigene Art zurück, danach gilt wieder
    ! die des Modells (auch eine mit set-model-blend geänderte). false ohne Entity, Modell oder gemeinten Teil und bei
    ! unbekannter Art; dann ändert sich nichts.
    function api_set_entity_blend(entity, part, material, mode) result(ok)
        integer(c_int), intent(in) :: entity, part
        character(len=*), intent(in) :: material, mode
        logical(c_bool) :: ok
        integer :: slot, code, parts, k, chosen
        type(model), pointer :: shown

        ok = .false.
        code = mode_code(mode)
        if (code == 0 .and. len(mode) > 0) return
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        parts = part_count(slot)
        if (parts == 0 .or. part < 0 .or. part > parts) return
        shown => model_files%loaded_model(scene_entities%model_of(slot + 1))
        chosen = 0
        do k = 1, parts
            if (part_chosen(shown, k, int(part), material)) chosen = chosen + 1
        end do
        if (chosen == 0) return
        do k = 1, parts
            if (.not. part_chosen(shown, k, int(part), material)) cycle
            if (code > 0) then
                call put(slot, k, code)
            else
                call drop(slot, k)
            end if
        end do
        ok = .true.
    end function api_set_entity_blend

    ! Die eigene Art der Entity für Teil part (ab 1) als Zahl (1 opaque … 7 screen), 0 ohne eigene Art, -1 ohne
    ! Entity oder Teil. part 0: die Zahl der Teile mit eigener Art (ein Aufruf für Spielstände, die fast immer 0 sehen).
    function api_entity_blend_mode(entity, part) result(code)
        integer(c_int), intent(in) :: entity, part
        integer(c_int) :: code
        integer :: slot, entry
        code = -1
        slot = scene_entities%resolve(int(entity))
        if (slot < 0) return
        if (part == 0) then
            code = 0
            if (.not. entity_blend_set(slot)) return
            entry = first_entry(slot)
            do while (entry >= 0)
                code = code + 1
                entry = entries(entry)%next
            end do
            return
        end if
        if (part < 1 .or. part > part_count(slot)) return
        code = 0
        call entry_of(slot, int(part), entry)
        if (entry >= 0) code = int(entries(entry)%mode, c_int)
    end function api_entity_blend_mode

    ! Zahl der Teile des Modells der Entity slot, 0 ohne Modell.
    integer function part_count(slot) result(parts)
        integer, intent(in) :: slot
        integer :: model_index
        type(model), pointer :: shown
        parts = 0
        model_index = scene_entities%model_of(slot + 1)
        if (model_index < 1 .or. model_index > min(model_files%count(), MAX_MODELS)) return
        shown => model_files%loaded_model(model_index)
        if (.not. allocated(shown%parts)) return
        parts = size(shown%parts)
    end function part_count

    ! Eintrag der Entity slot für Teil part (-1: keiner). Nur die Kette des Platzes.
    subroutine entry_of(slot, part, entry)
        integer, intent(in) :: slot, part
        integer, intent(out) :: entry
        entry = -1
        if (.not. allocated(first_entry)) return
        if (slot < 0 .or. slot >= size(first_entry)) return
        entry = first_entry(slot)
        do while (entry >= 0)
            if (entries(entry)%owner /= scene_entities%handle_of(slot)) then
                entry = -1
                return
            end if
            if (entries(entry)%part == part) return
            entry = entries(entry)%next
        end do
    end subroutine entry_of

    ! Setzt die Art des Teils; ohne Eintrag entsteht einer vorn an der Kette des Platzes.
    subroutine put(slot, part, code)
        integer, intent(in) :: slot, part, code
        integer :: entry
        type(blend_entry), allocatable :: grown(:)
        ! Eine Kette eines früheren Besitzers des Platzes (sonst räumen Anlegen und Entfernen sie) gilt nicht mehr.
        if (allocated(first_entry)) then
            if (first_entry(slot) >= 0) then
                if (entries(first_entry(slot))%owner /= scene_entities%handle_of(slot)) call forget_entity_blends(slot)
            end if
        end if
        call entry_of(slot, part, entry)
        if (entry < 0) then
            if (.not. allocated(first_entry)) then
                allocate (first_entry(0:ENTITY_CAPACITY - 1))
                first_entry = -1
            end if
            if (free_entry >= 0) then
                entry = free_entry
                free_entry = entries(entry)%next
            else
                if (.not. allocated(entries)) then
                    allocate (entries(32))
                else if (entry_count == size(entries)) then
                    allocate (grown(2 * entry_count))
                    grown(:entry_count) = entries
                    call move_alloc(grown, entries)
                end if
                entry_count = entry_count + 1
                entry = entry_count
            end if
            entries(entry) = blend_entry(part=part, owner=scene_entities%handle_of(slot), next=first_entry(slot))
            first_entry(slot) = entry
            live = live + 1
        end if
        entries(entry)%mode = code
    end subroutine put

    ! Nimmt den Eintrag der Entity slot für Teil part heraus, falls es ihn gibt; er geht an die Freiliste.
    subroutine drop(slot, part)
        integer, intent(in) :: slot, part
        integer :: entry, previous
        if (.not. allocated(first_entry)) return
        if (slot < 0 .or. slot >= size(first_entry)) return
        previous = -1
        entry = first_entry(slot)
        do while (entry >= 0)
            if (entries(entry)%owner /= scene_entities%handle_of(slot)) return
            if (entries(entry)%part == part) then
                if (previous < 0) then
                    first_entry(slot) = entries(entry)%next
                else
                    entries(previous)%next = entries(entry)%next
                end if
                entries(entry) = blend_entry(next=free_entry)
                free_entry = entry
                live = live - 1
                return
            end if
            previous = entry
            entry = entries(entry)%next
        end do
    end subroutine drop

    ! Anlegen, Entfernen und ein anderes Modell vergessen die Arten (Teilnummern gehören zum Modell); F5 lässt sie.
    subroutine forget_entity_blends(slot)
        integer, intent(in) :: slot
        integer :: entry, following
        if (.not. allocated(first_entry)) return
        if (slot < 0 .or. slot >= size(first_entry)) return
        entry = first_entry(slot)
        do while (entry >= 0)
            following = entries(entry)%next
            entries(entry) = blend_entry(next=free_entry)
            free_entry = entry
            live = live - 1
            entry = following
        end do
        first_entry(slot) = -1
    end subroutine forget_entity_blends

    ! Weltleeren gibt alles frei.
    subroutine reset_entity_blends()
        if (allocated(entries)) deallocate (entries)
        if (allocated(first_entry)) deallocate (first_entry)
        entry_count = 0
        live = 0
        free_entry = -1
    end subroutine reset_entity_blends

    ! Ohne gesetzte Art bleibt der Zeichenweg der bisherige (keine Suche, keine zusätzlichen Aufträge).
    logical function entity_blends_active() result(active)
        active = live > 0
    end function entity_blends_active

    ! Ob der Platz slot eine eigene Art für irgendeinen Teil hat (ohne die Teile zu durchsuchen).
    logical function entity_blend_set(slot) result(set)
        integer, intent(in) :: slot
        set = .false.
        if (live == 0) return
        if (.not. allocated(first_entry)) return
        if (slot < 0 .or. slot >= size(first_entry)) return
        set = first_entry(slot) >= 0
    end function entity_blend_set

    ! Ob eine der Entities in order(first+1 … first+count) eine eigene Art hat: Dann ordnet der gemeinsame
    ! Tiefensortierweg (order_transparent) alles Durchsichtige, auch einen Teil, der erst durch sie durchsichtig wird.
    logical function any_entity_blends(order, first, count) result(any)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first, count
        integer :: i
        any = .false.
        if (live == 0) return
        do i = first + 1, first + count
            if (entity_blend_set(int(order(i)))) then
                any = .true.
                return
            end if
        end do
    end function any_entity_blends

    ! Teilt einen bestehenden Lauf wie material_param_run: Ein Exemplar mit eigener Art steht allein, sonst endet der
    ! Lauf vor dem ersten solchen. Die Art selbst setzt danach entity_blend_batch je Teil.
    subroutine entity_blend_run(order, first, count)
        integer(c_int32_t), intent(in) :: order(:)
        integer, intent(in) :: first
        integer, intent(inout) :: count
        integer :: i
        if (live == 0 .or. count <= 1) return
        if (entity_blend_set(int(order(first + 1)))) then
            count = 1
            return
        end if
        do i = 2, count
            if (entity_blend_set(int(order(first + i)))) then
                count = i - 1
                return
            end if
        end do
    end subroutine entity_blend_run

    ! Hat die Entity slot für Teil part eine eigene Art, setzt sie im Auftrag, was api_model_set_blend am Teil setzen
    ! würde; batch kommt mit den Angaben des Teils (source) herein. Eine Abweichung: Deckend auf einem deckenden Teil
    ! ändert nichts, auch nicht eine mit set-model-alpha-cutoff geänderte Schwelle (der Modellsetzer nähme die der
    ! Datei); auf einem durchsichtigen gilt wieder die Schwelle der Datei.
    subroutine entity_blend_batch(slot, part, source, batch)
        integer, intent(in) :: slot, part
        type(model_part), intent(in) :: source
        type(draw_batch), intent(inout) :: batch
        integer :: entry, code
        if (live == 0) return
        call entry_of(slot, part, entry)
        if (entry < 0) return
        code = entries(entry)%mode
        select case (code)
        case (BLEND_OPAQUE)
            if (.not. source%transparent) return
            batch%transparent = .false.
            batch%additive = .false.
            batch%destination_blend = 0
            batch%surface(4) = source%file_cutoff
        case (BLEND_ADD)
            batch%transparent = .true.
            batch%additive = .true.
            batch%destination_blend = 0
            batch%surface(4) = 0.0_c_float
        case default
            ! alpha und die Zielmischungen
            batch%transparent = .true.
            batch%additive = .false.
            batch%destination_blend = max(0, code - BLEND_DESTINATIONS)
            batch%surface(4) = 0.0_c_float
        end select
    end subroutine entity_blend_batch

end module api_entity_blend
