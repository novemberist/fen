! Skript-API: Bänder. Ein Band ist eine Strecke von a nach b mit Breite in Welteinheiten, Farbe und Deckkraft, um
! die eigene Längsachse zur Kamera gedreht, unbeleuchtet und vom Davorstehenden verdeckt (Ziellinie, Leuchtspur,
! Laser). Je Schritt neu setzbar: Das Bild mischt die Enden zwischen dem Stand vor und nach dem letzten Schritt wie
! bei Entities. Ausblenden nimmt das Band nur aus der Liste des Bildes.
!
! Kennungen aus Platz und Generation (wie Welttexte): Eine alte Kennung trifft nie einen wieder vergebenen Platz. Je
! Bild legt collect_ribbons (aus engine_viewports nach engine_collect_scene, für Hauptbild, jedes Ansichtsrechteck
! und Fotos) die sichtbaren Bänder von hinten nach vorn in ribbon_data; ohne Band entsteht im Renderer nichts.
! clear-world entfernt alle (api_clear), F5 behält sie.
module api_ribbons
    use, intrinsic :: iso_c_binding, only: c_bool, c_float, c_int
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use, intrinsic :: iso_fortran_env, only: real64
    use :: ribbons, only: pack_ribbon, ribbon_depth, RIBBON_FLOATS
    use :: draw_order, only: sort_stable
    use :: renderer, only: frame_scene, MAX_RIBBONS
    use :: runtime_limits, only: limit_miss
    use :: api_report, only: api_step_number
    implicit none
    private

    public :: api_ribbon_create, api_ribbon_remove, api_ribbon_set_ends, api_ribbon_set_width, api_ribbon_set_color, &
        api_ribbon_set_visible, api_ribbon_count
    public :: collect_ribbons, clear_ribbons, ribbon_look_sum

    ! Höchste Generation, die eine Kennung noch unterscheidet; darüber bleibt der Platz ausgemustert.
    integer, parameter :: LAST_GENERATION = huge(1) / MAX_RIBBONS - 1

    ! Je Platz (ab 1); erst mit dem ersten Band angelegt.
    logical, allocatable, save :: used(:), retired(:), shown(:)
    integer, allocatable, save :: generation(:), set_step(:)
    ! Enden jetzt und vor dem Schritt, in dem sie zuletzt gesetzt wurden; Breite, Farbe und Deckkraft.
    real(c_float), allocatable, save :: end_a(:, :), end_b(:, :), before_a(:, :), before_b(:, :)
    real(c_float), allocatable, save :: width(:), color(:, :)
    ! Belegt sind nur Plätze bis top; active zählt die lebenden Bänder.
    integer, save :: top = 0, active = 0
    ! Freie Plätze (Anlegen ohne Suche über alle Plätze): zuletzt freigegebene zuerst
    ! (free_slots bis free_count), sonst der nächste nie benutzte ab fresh. So bleiben die Plätze dicht (top höchstens
    ! die größte Zahl zugleich lebender Bänder).
    integer, allocatable, save :: free_slots(:)
    integer, save :: free_count = 0, fresh = 1
    ! Zählt jede Änderung (für das Zeichnen nur bei Änderung, ribbon_look_sum).
    integer, save :: version = 0
    ! Was ein Bild zeichnet: Einträge von hinten nach vorn, dazu Entfernung, Reihenfolge und Hilfsfeld der Sortierung.
    real(c_float), allocatable, target, save :: ribbon_data(:)
    real(c_float), allocatable, save :: packed(:, :), depth(:)
    integer, allocatable, save :: listed(:), order(:), scratch(:)

contains

    ! Platz der Kennung id (ab 1) oder 0.
    function ribbon_slot(id) result(slot)
        integer(c_int), intent(in) :: id
        integer :: slot

        slot = 0
        if (id < 0 .or. .not. allocated(used)) return
        slot = mod(int(id), MAX_RIBBONS) + 1
        if (.not. used(slot)) then
            slot = 0
            return
        end if
        if (generation(slot) /= int(id) / MAX_RIBBONS) slot = 0
    end function ribbon_slot

    subroutine ensure_store()
        if (allocated(used)) return
        allocate (used(MAX_RIBBONS), retired(MAX_RIBBONS), shown(MAX_RIBBONS), generation(MAX_RIBBONS), set_step(MAX_RIBBONS))
        allocate (end_a(3, MAX_RIBBONS), end_b(3, MAX_RIBBONS), before_a(3, MAX_RIBBONS), before_b(3, MAX_RIBBONS))
        allocate (width(MAX_RIBBONS), color(4, MAX_RIBBONS), free_slots(MAX_RIBBONS))
        free_count = 0
        fresh = 1
        used = .false.
        retired = .false.
        shown = .false.
        generation = 0
        set_step = -1
    end subroutine ensure_store

    pure function finite_all(values) result(ok)
        real(c_float), intent(in) :: values(:)
        logical :: ok

        ok = all(ieee_is_finite(values))
    end function finite_all

    ! Legt ein Band von (ax, ay, az) nach (bx, by, bz) an, Breite in Welteinheiten, Farbe linear, Deckkraft 0 bis 1.
    ! Liefert die Kennung oder -1 (kein Platz, keine Zahl).
    function api_ribbon_create(ax, ay, az, bx, by, bz, ribbon_width, red, green, blue, alpha) result(id)
        real(c_float), intent(in) :: ax, ay, az, bx, by, bz, ribbon_width, red, green, blue, alpha
        integer(c_int) :: id

        integer :: slot

        id = -1
        if (.not. finite_all([ax, ay, az, bx, by, bz, ribbon_width, red, green, blue, alpha])) then
            print '(a)', "ribbon: Enden, Breite und Farbe müssen Zahlen sein"
            return
        end if
        call ensure_store()
        slot = 0
        if (free_count > 0) then
            slot = free_slots(free_count)
            free_count = free_count - 1
        else
            do while (fresh <= MAX_RIBBONS)
                if (.not. retired(fresh)) exit
                fresh = fresh + 1
            end do
            if (fresh <= MAX_RIBBONS) then
                slot = fresh
                fresh = fresh + 1
            end if
        end if
        if (slot == 0) then
            call limit_miss("Bänder", 1, MAX_RIBBONS)
            return
        end if
        used(slot) = .true.
        shown(slot) = .true.
        end_a(:, slot) = [ax, ay, az]
        end_b(:, slot) = [bx, by, bz]
        before_a(:, slot) = end_a(:, slot)
        before_b(:, slot) = end_b(:, slot)
        set_step(slot) = -1
        width(slot) = max(ribbon_width, 0.0_c_float)
        color(:, slot) = [max(red, 0.0_c_float), max(green, 0.0_c_float), max(blue, 0.0_c_float), &
                          min(max(alpha, 0.0_c_float), 1.0_c_float)]
        top = max(top, slot)
        active = active + 1
        version = version + 1
        id = int((slot - 1) + generation(slot) * MAX_RIBBONS, c_int)
    end function api_ribbon_create

    subroutine free_slot(slot)
        integer, intent(in) :: slot

        used(slot) = .false.
        shown(slot) = .false.
        if (generation(slot) >= LAST_GENERATION) then
            retired(slot) = .true.
        else
            generation(slot) = generation(slot) + 1
            free_count = free_count + 1
            free_slots(free_count) = slot
        end if
        active = active - 1
        version = version + 1
        do while (top > 0)
            if (used(top)) exit
            top = top - 1
        end do
    end subroutine free_slot

    subroutine api_ribbon_remove(id)
        integer(c_int), intent(in) :: id
        integer :: slot

        slot = ribbon_slot(id)
        if (slot > 0) call free_slot(slot)
    end subroutine api_ribbon_remove

    ! Neue Enden. Das erste Setzen in einem Schritt merkt den Stand davor; das Bild mischt zwischen beiden.
    subroutine api_ribbon_set_ends(id, ax, ay, az, bx, by, bz)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: ax, ay, az, bx, by, bz
        integer :: slot, step

        slot = ribbon_slot(id)
        if (slot == 0) return
        if (.not. finite_all([ax, ay, az, bx, by, bz])) return
        step = int(api_step_number())
        if (set_step(slot) /= step) then
            before_a(:, slot) = end_a(:, slot)
            before_b(:, slot) = end_b(:, slot)
            set_step(slot) = step
        end if
        end_a(:, slot) = [ax, ay, az]
        end_b(:, slot) = [bx, by, bz]
        version = version + 1
    end subroutine api_ribbon_set_ends

    subroutine api_ribbon_set_width(id, ribbon_width)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: ribbon_width
        integer :: slot

        slot = ribbon_slot(id)
        if (slot == 0) return
        if (.not. ieee_is_finite(ribbon_width)) return
        width(slot) = max(ribbon_width, 0.0_c_float)
        version = version + 1
    end subroutine api_ribbon_set_width

    subroutine api_ribbon_set_color(id, red, green, blue, alpha)
        integer(c_int), intent(in) :: id
        real(c_float), intent(in) :: red, green, blue, alpha
        integer :: slot

        slot = ribbon_slot(id)
        if (slot == 0) return
        if (.not. finite_all([red, green, blue, alpha])) return
        color(:, slot) = [max(red, 0.0_c_float), max(green, 0.0_c_float), max(blue, 0.0_c_float), &
                          min(max(alpha, 0.0_c_float), 1.0_c_float)]
        version = version + 1
    end subroutine api_ribbon_set_color

    ! Ein- und Ausblenden: Das Band bleibt mit allen Werten, ein ausgeblendetes kostet im Bild nichts.
    subroutine api_ribbon_set_visible(id, visible)
        integer(c_int), intent(in) :: id
        logical(c_bool), intent(in) :: visible
        integer :: slot

        slot = ribbon_slot(id)
        if (slot == 0) return
        if (shown(slot) .eqv. logical(visible)) return
        shown(slot) = logical(visible)
        ! Eingeblendet erscheint es dort, wo es jetzt steht, ohne Zwischenlage.
        if (shown(slot)) then
            before_a(:, slot) = end_a(:, slot)
            before_b(:, slot) = end_b(:, slot)
        end if
        version = version + 1
    end subroutine api_ribbon_set_visible

    function api_ribbon_count() result(n)
        integer(c_int) :: n

        n = int(active, c_int)
    end function api_ribbon_count

    ! Alle entfernen (clear-world, Ende der Engine); die Generationen zählen weiter.
    subroutine clear_ribbons()
        integer :: slot

        if (.not. allocated(used)) return
        do slot = 1, MAX_RIBBONS
            if (used(slot)) call free_slot(slot)
        end do
        active = 0
        top = 0
        ! Nach dem Leeren wieder von vorn: kleinste Plätze zuerst, wie beim ersten Band.
        free_count = 0
        fresh = 1
    end subroutine clear_ribbons

    ! Für engine_look_sum: ändert sich mit jedem Anlegen, Setzen, Ausblenden und Entfernen.
    function ribbon_look_sum() result(sum_of)
        real(real64) :: sum_of

        sum_of = real(version, real64) * 17.0_real64 + real(active, real64)
    end function ribbon_look_sum

    ! Je Bild nach engine_collect_scene: die sichtbaren Bänder als Einträge (RIBBON_FLOATS je Band, ribbons.f90), Enden
    ! gemischt mit blend, von hinten nach vorn (Entfernung der Mitte zu eye; gleich weit in der Folge der Plätze).
    ! Ohne Band bleibt ribbon_count 0 und ribbon_data leer.
    subroutine collect_ribbons(scene, eye, blend)
        type(frame_scene), intent(inout) :: scene
        real(c_float), intent(in) :: eye(3), blend

        integer :: slot, n, i, k, step

        scene%ribbon_count = 0
        nullify(scene%ribbon_data)
        if (active == 0) return
        if (.not. allocated(listed)) then
            allocate (listed(MAX_RIBBONS), order(MAX_RIBBONS), scratch(MAX_RIBBONS), depth(MAX_RIBBONS))
            allocate (packed(RIBBON_FLOATS, MAX_RIBBONS), ribbon_data(RIBBON_FLOATS * MAX_RIBBONS))
        end if
        n = 0
        do slot = 1, top
            if (.not. used(slot) .or. .not. shown(slot)) cycle
            if (color(4, slot) <= 0.0_c_float .or. width(slot) <= 0.0_c_float) cycle
            n = n + 1
            listed(n) = slot
        end do
        if (n == 0) return
        ! Gemischt wird nur, was im letzten Schritt gesetzt wurde; sonst steht das Band seit davor.
        step = int(api_step_number())
        do concurrent (i = 1:n)
            block
                integer :: s
                real(c_float) :: own
                s = listed(i)
                own = merge(blend, 1.0_c_float, set_step(s) == step)
                call pack_ribbon(before_a(:, s), before_b(:, s), end_a(:, s), end_b(:, s), own, width(s), color(:, s), &
                                 packed(:, i))
                depth(i) = ribbon_depth(packed(:, i), eye)
            end block
        end do
        do i = 1, n
            order(i) = i
        end do
        call sort_stable(order(:n), scratch(:n), depth(:n), descending=.true.)
        do i = 1, n
            k = order(i)
            ribbon_data(RIBBON_FLOATS * (i - 1) + 1:RIBBON_FLOATS * i) = packed(:, k)
        end do
        scene%ribbon_data => ribbon_data(:RIBBON_FLOATS * n)
        scene%ribbon_count = n
    end subroutine collect_ribbons

end module api_ribbons
