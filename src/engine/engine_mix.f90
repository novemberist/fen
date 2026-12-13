! Mischprogramme je Entity. Hier liegt, was zur Entity gehört: der Vorrat der Programme (Spieler, Rampen, Masken,
! Schritte; Strukturen von Feldern, je Programm eine Spalte), ihr Vorrücken je Bild samt Synchrongruppen und
! Ereignissen, und die Arbeitsfelder des Kerns je Thread. Gerechnet wird in src/scene/mix_programs.f90 (run_mix); auch
! play mit Überblenden läuft dort als Programm (play_pose), sodass es keinen zweiten Weg zum Mischen gibt. Wie
! engine_pose_effects: Der Vorrat entsteht mit dem ersten Programm, ein Eintrag trägt Kennung und Platz seiner Entity
! (ein neu vergebener Platz erbt nichts), abgeräumt bei spawn, despawn, Modellwechsel und Weltleeren. Die Posenrechnung
! liest nur (mehrere Threads); geschrieben wird aus der Skript-API und im Vorrücken.
module engine_mix
    use, intrinsic :: iso_c_binding, only: c_float
    use :: omp_lib, only: omp_get_level, omp_get_max_threads, omp_get_num_procs, omp_get_thread_num, omp_in_parallel
    use :: animation, only: mix_plan, mix_work, play_program, reserve_mix, rig, run_mix, &
        run_plan, time_after, MIX_EVENTS, MIX_LOOP, MIX_MASKS, MIX_PLAYERS, MIX_RAMPS, MIX_SECONDS, MIX_SMOOTH, MIX_STEPS
    use :: engine_world, only: ENTITY_CAPACITY, scene_entities
    implicit none
    private

    public :: play_pose, program_pose, mix_slot, mix_used, prepare_mix_threads
    public :: claim_mix, forget_mix, forget_all_mix, advance_mix
    public :: mix_event_count, mix_event_entity, mix_event_clip, mix_event_start, mix_event_amount, mix_event_loop
    public :: player_clip, player_time, player_rate, player_duration, player_flags, player_group, player_ramp, &
        player_count, ramp_value, ramp_target, ramp_rate, ramp_shape, ramp_count, op_code, op_out, op_a, op_b, op_c, &
        op_ramp, op_mask, step_count, mask_root, program_output, program_masks, mix_pool_ready, open_mix_pool
    public :: MIX_PROGRAMS, MIX_GROUPS, mask_table

    ! So viele Entities können zugleich ein Programm haben; Synchrongruppen je Programm.
    integer, parameter :: MIX_PROGRAMS = 1024, MIX_GROUPS = 8
    ! So viele Ereignisaufträge sammelt ein Bild (je meldendem Spieler einer); darüber meldet runtime_limits.
    integer, parameter :: MIX_EVENT_JOBS = 1024

    ! Masken eines Programms: Gewicht je Knoten und Maske, beim Anlegen aus den Namen gerechnet.
    type :: mask_table
        real(c_float), allocatable :: weight(:, :)
    end type mask_table

    ! Arbeitsfelder eines Threads: Plätze des Kerns und ein Maskenfeld (play_pose braucht keine).
    type :: mix_thread
        type(mix_work) :: work
        real(c_float), allocatable :: mask(:, :)
    end type mix_thread

    logical :: mix_pool_ready = .false.
    integer, allocatable :: mix_of(:), mix_owner(:), mix_entity(:)
    integer, allocatable, target :: player_clip(:, :), player_flags(:, :), player_group(:, :), player_ramp(:, :)
    real(c_float), allocatable, target :: player_time(:, :), player_rate(:, :), player_duration(:, :)
    real(c_float), allocatable, target :: ramp_value(:, :), ramp_target(:, :), ramp_rate(:, :)
    integer, allocatable, target :: ramp_shape(:, :)
    integer, allocatable :: op_code(:, :), op_out(:, :), op_a(:, :), op_b(:, :), op_c(:, :), op_ramp(:, :), op_mask(:, :)
    integer, allocatable :: step_count(:), player_count(:), ramp_count(:), mask_root(:, :), program_output(:)
    type(mask_table), allocatable :: program_masks(:)
    integer :: mix_used = 0

    type(mix_thread), allocatable, target :: threads(:)

    ! Ereignisaufträge des letzten Vorrückens: engine_advance_animations meldet sie mit note_events.
    integer :: mix_event_count = 0
    integer :: mix_event_entity(MIX_EVENT_JOBS) = 0, mix_event_clip(MIX_EVENT_JOBS) = 0
    real(c_float) :: mix_event_start(MIX_EVENT_JOBS) = 0.0_c_float, mix_event_amount(MIX_EVENT_JOBS) = 0.0_c_float
    logical :: mix_event_loop(MIX_EVENT_JOBS) = .false.

contains

    ! Legt den Vorrat an (einmal; die Felder bleiben, damit die Adressen für die FFI gelten).
    subroutine open_mix_pool()
        if (mix_pool_ready) return
        allocate (mix_of(0:ENTITY_CAPACITY - 1), source=0)
        allocate (mix_owner(MIX_PROGRAMS), source=-1)
        allocate (mix_entity(MIX_PROGRAMS), source=-1)
        allocate (player_clip(MIX_PLAYERS, MIX_PROGRAMS), player_flags(MIX_PLAYERS, MIX_PROGRAMS), &
                  player_group(MIX_PLAYERS, MIX_PROGRAMS), player_ramp(MIX_PLAYERS, MIX_PROGRAMS), source=0)
        allocate (player_time(MIX_PLAYERS, MIX_PROGRAMS), player_rate(MIX_PLAYERS, MIX_PROGRAMS), &
                  player_duration(MIX_PLAYERS, MIX_PROGRAMS), source=0.0_c_float)
        allocate (ramp_value(MIX_RAMPS, MIX_PROGRAMS), ramp_target(MIX_RAMPS, MIX_PROGRAMS), &
                  ramp_rate(MIX_RAMPS, MIX_PROGRAMS), source=0.0_c_float)
        allocate (ramp_shape(MIX_RAMPS, MIX_PROGRAMS), source=0)
        allocate (op_code(MIX_STEPS, MIX_PROGRAMS), op_out(MIX_STEPS, MIX_PROGRAMS), op_a(MIX_STEPS, MIX_PROGRAMS), &
                  op_b(MIX_STEPS, MIX_PROGRAMS), op_c(MIX_STEPS, MIX_PROGRAMS), op_ramp(MIX_STEPS, MIX_PROGRAMS), &
                  op_mask(MIX_STEPS, MIX_PROGRAMS), source=0)
        allocate (step_count(MIX_PROGRAMS), player_count(MIX_PROGRAMS), ramp_count(MIX_PROGRAMS), &
                  program_output(MIX_PROGRAMS), source=0)
        allocate (mask_root(MIX_MASKS, MIX_PROGRAMS), source=0)
        allocate (program_masks(MIX_PROGRAMS))
        mix_pool_ready = .true.
    end subroutine open_mix_pool

    ! Das Programm der Entity (Platz ab 0), 0 ohne. Rein lesend, im Bild von mehreren Threads gerufen.
    pure function mix_slot(entity) result(slot)
        integer, intent(in) :: entity
        integer :: slot

        slot = 0
        if (mix_used == 0) return
        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        slot = mix_of(entity)
        if (slot < 1) then
            slot = 0
            return
        end if
        if (mix_owner(slot) /= scene_entities%handle_of(entity)) slot = 0
    end function mix_slot

    ! Ein Eintrag für die Entity: ihr bisheriger oder ein freier (dann geleert); 0, wenn der Vorrat voll ist.
    function claim_mix(entity) result(slot)
        integer, intent(in) :: entity
        integer :: slot

        integer :: k

        call open_mix_pool()
        slot = mix_slot(entity)
        if (slot > 0) return
        do k = 1, MIX_PROGRAMS
            if (mix_owner(k) >= 0) cycle
            slot = k
            mix_owner(k) = scene_entities%handle_of(entity)
            mix_entity(k) = entity
            mix_of(entity) = k
            mix_used = mix_used + 1
            step_count(k) = 0
            player_count(k) = 0
            ramp_count(k) = 0
            return
        end do
        slot = 0
    end function claim_mix

    ! Vergisst das Programm der Entity (Platz ab 0); ihre Pose kommt wieder aus play.
    subroutine forget_mix(entity)
        integer, intent(in) :: entity

        integer :: slot

        if (.not. mix_pool_ready) return
        if (entity < 0 .or. entity >= ENTITY_CAPACITY) return
        slot = mix_of(entity)
        mix_of(entity) = 0
        if (slot < 1) return
        if (mix_entity(slot) /= entity) return
        call free_slot(slot)
    end subroutine forget_mix

    subroutine forget_all_mix()
        integer :: k

        if (.not. mix_pool_ready) return
        mix_of = 0
        do k = 1, MIX_PROGRAMS
            if (mix_owner(k) >= 0) call free_slot(k)
        end do
        mix_used = 0
        mix_event_count = 0
    end subroutine forget_all_mix

    subroutine free_slot(slot)
        integer, intent(in) :: slot

        if (mix_owner(slot) >= 0) mix_used = max(mix_used - 1, 0)
        mix_owner(slot) = -1
        mix_entity(slot) = -1
        step_count(slot) = 0
        player_count(slot) = 0
        ramp_count(slot) = 0
        if (allocated(program_masks(slot)%weight)) deallocate (program_masks(slot)%weight)
    end subroutine free_slot

    ! Legt die Arbeitsfelder je Thread an; nur außerhalb paralleler Abschnitte (engine_advance_animations, sonst
    ! beim ersten Aufruf von play_pose im Hauptthread).
    subroutine prepare_mix_threads()
        integer :: count

        if (omp_in_parallel()) return
        count = max(omp_get_max_threads(), omp_get_num_procs(), 1)
        if (allocated(threads)) then
            if (size(threads) >= count) return
            deallocate (threads)
        end if
        allocate (threads(count))
    end subroutine prepare_mix_threads

    ! Der Eintrag des rufenden Threads in threads, 0, wenn er keinen hat (geschachtelte Abschnitte, fremde Threads).
    function thread_slot() result(slot)
        integer :: slot

        slot = 0
        if (.not. allocated(threads)) call prepare_mix_threads()
        if (.not. allocated(threads)) return
        if (omp_get_level() > 1) return
        slot = omp_get_thread_num() + 1
        if (slot > size(threads)) slot = 0
    end function thread_slot

    ! Die Pose aus dem Stand von play (siehe pose_matrices), mit den Arbeitsfeldern des Threads.
    subroutine play_pose(skeleton, clip_index, time, local, from_clip, from_time, share, source, source_share)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: clip_index
        real(c_float), intent(in) :: time
        real(c_float), intent(out) :: local(:, :, :)
        integer, intent(in), optional :: from_clip
        real(c_float), intent(in), optional :: from_time, share
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        type(mix_thread) :: own
        integer :: slot

        slot = thread_slot()
        if (slot > 0) then
            call play_in(threads(slot))
        else
            call play_in(own)
        end if

    contains

        subroutine play_in(place)
            type(mix_thread), intent(inout) :: place

            type(mix_plan) :: plan
            integer :: nodes

            nodes = size(skeleton%parent)
            call reserve_mix(place%work, nodes)
            call reserve_mask(place, nodes)
            call play_program(clip_index, time, plan, from_clip, from_time, share)
            call run_plan(skeleton, plan, place%mask(:nodes, 1:1), place%work, local, source, source_share)
        end subroutine play_in

    end subroutine play_pose

    subroutine reserve_mask(place, nodes)
        type(mix_thread), intent(inout) :: place
        integer, intent(in) :: nodes

        if (allocated(place%mask)) then
            if (size(place%mask, 1) >= nodes) return
            deallocate (place%mask)
        end if
        allocate (place%mask(max(nodes, 1), 1))
    end subroutine reserve_mask

    ! Die Pose aus dem Programm slot. Die Masken gehören zum Gerüst, mit dem es angelegt wurde; hat das Modell
    ! inzwischen andere Knoten (F6), gilt die Ruhelage.
    subroutine program_pose(slot, skeleton, local, source, source_share)
        integer, intent(in) :: slot
        type(rig), intent(in) :: skeleton
        real(c_float), intent(out) :: local(:, :, :)
        real(c_float), intent(in), optional :: source(:, :, :), source_share

        type(mix_thread) :: own
        integer :: place

        place = thread_slot()
        if (place > 0) then
            call program_in(threads(place))
        else
            call program_in(own)
        end if

    contains

        subroutine program_in(holder)
            type(mix_thread), intent(inout) :: holder

            real(c_float) :: effective(MIX_RAMPS), none(1, 0)
            integer :: nodes, steps

            nodes = size(skeleton%parent)
            call reserve_mix(holder%work, nodes)
            call effective_ramps(slot, effective)
            steps = step_count(slot)
            if (allocated(program_masks(slot)%weight)) then
                if (size(program_masks(slot)%weight, 1) /= nodes) steps = 0
                call run_mix(skeleton, steps, program_output(slot), op_code(:, slot), op_out(:, slot), op_a(:, slot), op_b(:, slot), &
                             op_c(:, slot), op_ramp(:, slot), op_mask(:, slot), player_clip(:, slot), &
                             player_time(:, slot), effective, program_masks(slot)%weight, mask_root(:, slot), &
                             holder%work, local, source, source_share)
            else
                call run_mix(skeleton, steps, program_output(slot), op_code(:, slot), op_out(:, slot), op_a(:, slot), op_b(:, slot), &
                             op_c(:, slot), op_ramp(:, slot), op_mask(:, slot), player_clip(:, slot), &
                             player_time(:, slot), effective, none, mask_root(:, slot), holder%work, local, &
                             source, source_share)
            end if
        end subroutine program_in

    end subroutine program_pose

    ! Wirksame Werte der Rampen eines Programms: linear der Wert, geglättet s²(3 − 2s) des auf 0 bis 1 begrenzten; in
    ! Sekunden dasselbe mit s = Wert / Ziel (Ziel 0: 1), derselbe Ausdruck wie der Anteil von play mit Überblenden
    ! (clip_pose: Zeit im Übergang durch seine Länge), damit eine Zustandsmaschine Bit für Bit gleich mischt.
    pure subroutine effective_ramps(slot, effective)
        integer, intent(in) :: slot
        real(c_float), intent(out) :: effective(:)

        real(c_float) :: s
        integer :: r

        do concurrent (r = 1:MIX_RAMPS)
            if (ramp_shape(r, slot) == MIX_SMOOTH) then
                s = min(max(ramp_value(r, slot), 0.0_c_float), 1.0_c_float)
                effective(r) = s * s * (3.0_c_float - 2.0_c_float * s)
            else if (ramp_shape(r, slot) == MIX_SECONDS) then
                s = 1.0_c_float
                if (ramp_target(r, slot) > 0.0_c_float) s = ramp_value(r, slot) / ramp_target(r, slot)
                s = min(max(s, 0.0_c_float), 1.0_c_float)
                effective(r) = s * s * (3.0_c_float - 2.0_c_float * s)
            else
                effective(r) = ramp_value(r, slot)
            end if
        end do
    end subroutine effective_ramps

    ! Ein Bild der Programme (Zeit des Bildes, nicht in der Pause): erst die Rampen auf ihr Ziel zu, dann die
    ! Spieler; in einer Synchrongruppe führt unter den Spielern mit Dauer der mit dem größten Gewicht (Gleichstand:
    ! wer meldet, dann die kleinere Nummer), die übrigen übernehmen seinen Anteil
    ! der Dauer. Meldende Spieler hinterlassen einen Ereignisauftrag (mix_event_*), den engine_advance_animations
    ! mit note_events abarbeitet, in Folge der Programme und Spieler.
    subroutine advance_mix(dt)
        real(c_float), intent(in) :: dt

        integer :: slot, r, p, g, leader
        real(c_float) :: effective(MIX_RAMPS), step, best, weight, phase, start, amount, lead_amount
        logical :: loop

        mix_event_count = 0
        if (mix_used == 0) return
        do slot = 1, MIX_PROGRAMS
            if (mix_owner(slot) < 0) cycle
            do r = 1, ramp_count(slot)
                if (.not. ramp_rate(r, slot) > 0.0_c_float) then
                    ramp_value(r, slot) = ramp_target(r, slot)
                else
                    step = ramp_rate(r, slot) * dt
                    if (ramp_value(r, slot) < ramp_target(r, slot)) then
                        ramp_value(r, slot) = min(ramp_value(r, slot) + step, ramp_target(r, slot))
                    else
                        ramp_value(r, slot) = max(ramp_value(r, slot) - step, ramp_target(r, slot))
                    end if
                end if
            end do
            call effective_ramps(slot, effective)
            ! Spieler ohne Gruppe.
            do p = 1, player_count(slot)
                if (player_group(p, slot) /= 0) cycle
                start = player_time(p, slot)
                call move(p, dt * player_rate(p, slot))
                call note(p, start, dt * player_rate(p, slot))
            end do
            ! Synchrongruppen.
            do g = 1, MIX_GROUPS
                leader = 0
                best = 0.0_c_float
                do p = 1, player_count(slot)
                    if (player_group(p, slot) /= g) cycle
                    weight = 1.0_c_float
                    if (player_ramp(p, slot) >= 1 .and. player_ramp(p, slot) <= MIX_RAMPS) &
                        weight = effective(player_ramp(p, slot))
                    ! Bei gleichem Gewicht führt, wer Ereignisse meldet (der Übersetzer gibt den Merker dem stärksten
                    ! Punkt eines Mischraums und dem Ziel eines Übergangs), sonst die kleinere Nummer. Ein Spieler ohne
                    ! Dauer (fehlender Ablauf, Ruhelage) führt nur, wenn keiner eine hat: Sein Anteil ist immer 0 und
                    ! hielte alle anderen am Anfang fest.
                    if (leader == 0) then
                        leader = p
                        best = weight
                    else if (timed(p) .neqv. timed(leader)) then
                        if (timed(p)) then
                            leader = p
                            best = weight
                        end if
                    else if (weight > best .or. (weight == best .and. reports(p) .and. .not. reports(leader))) then
                        leader = p
                        best = weight
                    end if
                end do
                if (leader == 0) cycle
                start = player_time(leader, slot)
                lead_amount = dt * player_rate(leader, slot)
                call move(leader, lead_amount)
                call note(leader, start, lead_amount)
                phase = 0.0_c_float
                if (player_duration(leader, slot) > 0.0_c_float) &
                    phase = player_time(leader, slot) / player_duration(leader, slot)
                do p = 1, player_count(slot)
                    if (player_group(p, slot) /= g .or. p == leader) cycle
                    start = player_time(p, slot)
                    player_time(p, slot) = phase * player_duration(p, slot)
                    amount = 0.0_c_float
                    if (player_duration(leader, slot) > 0.0_c_float) &
                        amount = lead_amount / player_duration(leader, slot) * player_duration(p, slot)
                    call note(p, start, amount)
                end do
            end do
        end do

    contains

        ! Zeit eines Spielers nach diesem Bild; Tempo 0 hält sie genau an (auch am Ende einer Schleife).
        subroutine move(p, advance)
            integer, intent(in) :: p
            real(c_float), intent(in) :: advance

            if (advance == 0.0_c_float) return
            loop = iand(player_flags(p, slot), MIX_LOOP) /= 0
            player_time(p, slot) = time_after(player_time(p, slot), dt, player_rate(p, slot), player_duration(p, slot), loop)
        end subroutine move

        subroutine note(p, from, advance)
            integer, intent(in) :: p
            real(c_float), intent(in) :: from, advance

            if (iand(player_flags(p, slot), MIX_EVENTS) == 0) return
            if (player_clip(p, slot) < 1 .or. advance == 0.0_c_float) return
            if (mix_event_count == MIX_EVENT_JOBS) return
            mix_event_count = mix_event_count + 1
            mix_event_entity(mix_event_count) = mix_entity(slot)
            mix_event_clip(mix_event_count) = player_clip(p, slot)
            mix_event_start(mix_event_count) = from
            mix_event_amount(mix_event_count) = advance
            mix_event_loop(mix_event_count) = iand(player_flags(p, slot), MIX_LOOP) /= 0
        end subroutine note

        logical function timed(p)
            integer, intent(in) :: p

            timed = player_duration(p, slot) > 0.0_c_float
        end function timed

        logical function reports(p)
            integer, intent(in) :: p

            reports = iand(player_flags(p, slot), MIX_EVENTS) /= 0
        end function reports

    end subroutine advance_mix

end module engine_mix
