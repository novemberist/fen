! Skript-API der Mischprogramme: ein Programm je Entity anlegen oder ersetzen, zurücknehmen, seinen Platz und die
! festen Felder (Zeiten, Tempi, Rampen) lesen. Das Programm kommt über zwei Eingabefelder (Zahlen und Werte) und
! einen Aufruf mit den Namen der Masken; je Schritt schreibt der Übersetzer nur in die Felder (keine Tabelle, kein
! Aufruf je Wert). Zustand: engine_mix.
module api_mix
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_loc, c_null_ptr, c_ptr
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: animation, only: node_find, subtree_mask, MIX_ADD, MIX_EXCEPTS, MIX_MASK, MIX_MASKS, MIX_MIX, MIX_PLAYERS, &
        MIX_POSE, MIX_RAMPS, MIX_REGISTERS, MIX_STEPS, MIX_TILT
    use :: models, only: model
    use :: engine_mix, only: claim_mix, forget_mix, mix_slot, open_mix_pool, mask_root, op_a, op_b, op_c, op_code, &
        op_mask, op_out, op_ramp, player_clip, player_count, player_duration, player_flags, player_group, player_ramp, &
        player_rate, player_time, program_masks, program_output, ramp_count, ramp_rate, ramp_shape, ramp_target, ramp_value, step_count, &
        MIX_GROUPS
    use :: engine_world, only: model_files, scene_entities
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: api_mix_input_numbers, api_mix_input_values, api_mix_program, api_mix_clear, api_mix_slot, &
        api_mix_array, api_mix_int_array, api_mix_limit

    ! Je Spieler 4 Zahlen und 2 Werte, je Rampe 1 Zahl und 3 Werte, je Schritt 7 Zahlen.
    integer, parameter :: PLAYER_NUMBERS = 4, PLAYER_VALUES = 2, RAMP_NUMBERS = 1, RAMP_VALUES = 3, STEP_NUMBERS = 7
    integer(c_int), target :: input_numbers(PLAYER_NUMBERS * MIX_PLAYERS + RAMP_NUMBERS * MIX_RAMPS &
                                            + STEP_NUMBERS * MIX_STEPS) = 0
    real(c_float), target :: input_values(PLAYER_VALUES * MIX_PLAYERS + RAMP_VALUES * MIX_RAMPS) = 0.0_c_float
    ! Antworten von api_mix_program.
    integer, parameter :: NO_FIGURE = -1, TOO_BIG = -2, BAD_STEP = -3, NO_NODE = -4, POOL_FULL = -5

contains

    function api_mix_input_numbers() result(address)
        type(c_ptr) :: address

        address = c_loc(input_numbers)
    end function api_mix_input_numbers

    function api_mix_input_values() result(address)
        type(c_ptr) :: address

        address = c_loc(input_values)
    end function api_mix_input_values

    ! Grenzen für die Skriptschicht: 0 Spieler, 1 Rampen, 2 Schritte, 3 Plätze, 4 Masken, 5 Ausnahmen je Maske,
    ! 6 Synchrongruppen.
    function api_mix_limit(which) result(limit)
        integer(c_int), intent(in) :: which
        integer(c_int) :: limit

        select case (which)
        case (0)
            limit = MIX_PLAYERS
        case (1)
            limit = MIX_RAMPS
        case (2)
            limit = MIX_STEPS
        case (3)
            limit = MIX_REGISTERS
        case (4)
            limit = MIX_MASKS
        case (5)
            limit = MIX_EXCEPTS
        case (6)
            limit = MIX_GROUPS
        case default
            limit = 0
        end select
    end function api_mix_limit

    ! Legt das Programm der Entity aus den Eingabefeldern an (oder ersetzt es). Platz ab 1, sonst eine der Antworten
    ! oben; dann bleibt ein bisheriges Programm, wie es war.
    function api_mix_program(entity_handle, players, ramps, steps, masks, output, mask_names) result(slot)
        integer(c_int), intent(in) :: entity_handle, players, ramps, steps, masks, output
        character(len=*), intent(in) :: mask_names
        integer(c_int) :: slot

        type(model), pointer :: shown
        integer :: entity, nodes, p, r, s, m, base, roots(MIX_MASKS), excepts(MIX_EXCEPTS, MIX_MASKS), &
            except_count(MIX_MASKS), program
        integer :: code, out, a, b, c, ramp, mask

        slot = NO_FIGURE
        entity = scene_entities%resolve(int(entity_handle))
        if (.not. scene_entities%is_alive(entity)) return
        shown => model_files%loaded_model(scene_entities%model_of(entity + 1))
        if (.not. allocated(shown%skeleton)) return
        nodes = size(shown%skeleton%parent)
        slot = TOO_BIG
        if (players < 0 .or. ramps < 0 .or. steps < 0 .or. masks < 0) return
        if (players > MIX_PLAYERS) call limit_miss("Spieler je Mischprogramm", int(players) - MIX_PLAYERS, MIX_PLAYERS)
        if (ramps > MIX_RAMPS) call limit_miss("Rampen je Mischprogramm", int(ramps) - MIX_RAMPS, MIX_RAMPS)
        if (steps > MIX_STEPS) call limit_miss("Schritte je Mischprogramm", int(steps) - MIX_STEPS, MIX_STEPS)
        if (masks > MIX_MASKS) call limit_miss("Masken je Mischprogramm", int(masks) - MIX_MASKS, MIX_MASKS)
        if (players > MIX_PLAYERS .or. ramps > MIX_RAMPS .or. steps > MIX_STEPS .or. masks > MIX_MASKS) return

        ! Prüfen, bevor etwas geschrieben wird.
        slot = BAD_STEP
        do p = 1, players
            base = (p - 1) * PLAYER_NUMBERS
            if (input_numbers(base + 1) < 0 .or. input_numbers(base + 1) > size(shown%skeleton%clips)) return
            if (input_numbers(base + 3) < 0 .or. input_numbers(base + 3) > MIX_GROUPS) return
            if (input_numbers(base + 4) < 0 .or. input_numbers(base + 4) > ramps) return
            if (.not. (ieee_is_finite(input_values((p - 1) * PLAYER_VALUES + 1)) &
                       .and. ieee_is_finite(input_values((p - 1) * PLAYER_VALUES + 2)))) return
        end do
        do r = 1, ramps
            base = PLAYER_VALUES * MIX_PLAYERS + (r - 1) * RAMP_VALUES
            if (.not. all(ieee_is_finite(input_values(base + 1:base + RAMP_VALUES)))) return
        end do
        do s = 1, steps
            base = PLAYER_NUMBERS * MIX_PLAYERS + RAMP_NUMBERS * MIX_RAMPS + (s - 1) * STEP_NUMBERS
            code = input_numbers(base + 1)
            out = input_numbers(base + 2)
            a = input_numbers(base + 3)
            b = input_numbers(base + 4)
            c = input_numbers(base + 5)
            ramp = input_numbers(base + 6)
            mask = input_numbers(base + 7)
            if (ramp < 0 .or. ramp > ramps .or. mask < 0 .or. mask > masks) return
            select case (code)
            case (MIX_POSE)
                if (.not. place(out) .or. a < 0 .or. a > players) return
            case (MIX_MIX)
                if (.not. (place(out) .and. place(a) .and. place(b))) return
            case (MIX_MASK)
                if (.not. (place(out) .and. place(a) .and. place(b)) .or. mask < 1) return
            case (MIX_ADD)
                ! c 0: Bezug ist die Ruhelage.
                if (.not. (place(out) .and. place(a) .and. place(b)) .or. (c /= 0 .and. .not. place(c))) return
            case (MIX_TILT)
                ! Neigung op_ramp, Nicken op_b, Gewicht op_c (Rampen); op_a und op_out zählen nicht.
                if (mask < 1 .or. b < 0 .or. b > ramps .or. c < 0 .or. c > ramps) return
            case default
                return
            end select
        end do
        if (output /= 0 .and. .not. place(int(output))) return
        slot = NO_NODE
        if (.not. read_masks()) return

        slot = POOL_FULL
        program = claim_mix(entity)
        if (program == 0) then
            call limit_miss("Mischprogramme", 1, 1024)
            return
        end if
        player_count(program) = players
        ramp_count(program) = ramps
        step_count(program) = steps
        program_output(program) = output
        player_clip(:, program) = 0
        player_time(:, program) = 0.0_c_float
        player_rate(:, program) = 0.0_c_float
        player_duration(:, program) = 0.0_c_float
        player_flags(:, program) = 0
        player_group(:, program) = 0
        player_ramp(:, program) = 0
        do p = 1, players
            base = (p - 1) * PLAYER_NUMBERS
            player_clip(p, program) = input_numbers(base + 1)
            player_flags(p, program) = input_numbers(base + 2)
            player_group(p, program) = input_numbers(base + 3)
            player_ramp(p, program) = input_numbers(base + 4)
            player_time(p, program) = input_values((p - 1) * PLAYER_VALUES + 1)
            player_rate(p, program) = input_values((p - 1) * PLAYER_VALUES + 2)
            if (player_clip(p, program) > 0) &
                player_duration(p, program) = shown%skeleton%clips(player_clip(p, program))%duration
        end do
        ramp_value(:, program) = 0.0_c_float
        ramp_target(:, program) = 0.0_c_float
        ramp_rate(:, program) = 0.0_c_float
        ramp_shape(:, program) = 0
        do r = 1, ramps
            base = PLAYER_VALUES * MIX_PLAYERS + (r - 1) * RAMP_VALUES
            ramp_shape(r, program) = input_numbers(PLAYER_NUMBERS * MIX_PLAYERS + r)
            ramp_value(r, program) = input_values(base + 1)
            ramp_target(r, program) = input_values(base + 2)
            ramp_rate(r, program) = input_values(base + 3)
        end do
        op_code(:, program) = 0
        do s = 1, steps
            base = PLAYER_NUMBERS * MIX_PLAYERS + RAMP_NUMBERS * MIX_RAMPS + (s - 1) * STEP_NUMBERS
            op_code(s, program) = input_numbers(base + 1)
            op_out(s, program) = input_numbers(base + 2)
            op_a(s, program) = input_numbers(base + 3)
            op_b(s, program) = input_numbers(base + 4)
            op_c(s, program) = input_numbers(base + 5)
            op_ramp(s, program) = input_numbers(base + 6)
            op_mask(s, program) = input_numbers(base + 7)
        end do
        mask_root(:, program) = 0
        if (allocated(program_masks(program)%weight)) deallocate (program_masks(program)%weight)
        allocate (program_masks(program)%weight(nodes, max(int(masks), 1)), source=0.0_c_float)
        do m = 1, masks
            mask_root(m, program) = roots(m)
            call subtree_mask(shown%skeleton, roots(m), excepts(:except_count(m), m), program_masks(program)%weight(:, m))
        end do
        slot = program

    contains

        pure function place(number) result(fine)
            integer, intent(in) :: number
            logical :: fine

            fine = number >= 1 .and. number <= MIX_REGISTERS
        end function place

        ! Die Namen der Masken: Masken durch Zeilenumbruch, Namen einer Maske durch Tabulator, die Wurzel zuerst.
        function read_masks() result(fine)
            logical :: fine

            integer :: at, finish, line_end, name_count
            character(len=:), allocatable :: line, name

            fine = .false.
            except_count = 0
            roots = 0
            excepts = 0
            at = 1
            do m = 1, masks
                if (at > len(mask_names)) then
                    print '(a, i0, a)', "mix-program: Maske ", m, " ohne Namen."
                    return
                end if
                line_end = index(mask_names(at:), new_line('a'))
                if (line_end == 0) then
                    line = mask_names(at:)
                    at = len(mask_names) + 1
                else
                    line = mask_names(at:at + line_end - 2)
                    at = at + line_end
                end if
                name_count = 0
                do while (len(line) > 0 .or. name_count == 0)
                    finish = index(line, char(9))
                    if (finish == 0) then
                        name = line
                        line = ""
                    else
                        name = line(:finish - 1)
                        line = line(finish + 1:)
                    end if
                    name_count = name_count + 1
                    if (name_count == 1) then
                        roots(m) = node_find(shown%skeleton, name)
                        if (roots(m) == 0) then
                            print '(3a)', "mix-program: Das Modell hat keinen Knoten „", name, "“."
                            return
                        end if
                    else
                        if (except_count(m) == MIX_EXCEPTS) then
                            call limit_miss("Ausnahmen je Maske", 1, MIX_EXCEPTS)
                            return
                        end if
                        except_count(m) = except_count(m) + 1
                        excepts(except_count(m), m) = node_find(shown%skeleton, name)
                        if (excepts(except_count(m), m) == 0) then
                            print '(3a)', "mix-program: Das Modell hat keinen Knoten „", name, "“."
                            return
                        end if
                    end if
                    if (len(line) == 0) exit
                end do
            end do
            fine = .true.
        end function read_masks

    end function api_mix_program

    subroutine api_mix_clear(entity_handle)
        integer(c_int), intent(in) :: entity_handle

        integer :: entity

        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        call forget_mix(entity)
    end subroutine api_mix_clear

    function api_mix_slot(entity_handle) result(slot)
        integer(c_int), intent(in) :: entity_handle
        integer(c_int) :: slot

        integer :: entity

        slot = 0
        entity = scene_entities%resolve(int(entity_handle))
        if (entity < 0) return
        slot = mix_slot(entity)
    end function api_mix_slot

    ! Feste Felder aller Programme (16 je Programm, Stelle (Platz − 1) · 16 + i − 1): 0 Zeit der Spieler, 1 ihr
    ! Tempo, 2 Wert der Rampen, 3 ihr Ziel, 4 ihre Änderung je Sekunde, 5 Dauer der Spieler (nur lesen).
    function api_mix_array(which) result(address)
        integer(c_int), intent(in) :: which
        type(c_ptr) :: address

        call open_mix_pool()
        select case (which)
        case (0)
            address = c_loc(player_time)
        case (1)
            address = c_loc(player_rate)
        case (2)
            address = c_loc(ramp_value)
        case (3)
            address = c_loc(ramp_target)
        case (4)
            address = c_loc(ramp_rate)
        case (5)
            address = c_loc(player_duration)
        case default
            address = c_null_ptr
        end select
    end function api_mix_array

    ! 0 Merker der Spieler (1 Schleife, 2 Ereignisse), 1 Form der Rampen (0 linear, 1 geglättet).
    function api_mix_int_array(which) result(address)
        integer(c_int), intent(in) :: which
        type(c_ptr) :: address

        call open_mix_pool()
        select case (which)
        case (0)
            address = c_loc(player_flags)
        case (1)
            address = c_loc(ramp_shape)
        case default
            address = c_null_ptr
        end select
    end function api_mix_int_array

end module api_mix
