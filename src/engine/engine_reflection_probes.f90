! Reflexionsproben: Tabelle der Proben einer Welt und ihr Cube-Array. Eine neue Tabelle entsteht in einem Zug: begin,
! add je Probe, commit; bis dahin gilt die alte, und ein abgebrochener Zug ändert nichts. Ohne Proben legt nichts hier
! Speicher auf der Karte an, und der Reflexionsweg bleibt der ohne Proben. Backen: engine_bake_reflections in
! engine_bake.f90 (liest probe_list, auch für Proben, deren Datei noch fehlt). Gesetzt wird die Tabelle meist aus der
! Komponente reflection-probe einer Szene.
module engine_reflection_probes
    use, intrinsic :: iso_c_binding, only: c_float, c_ptr, c_null_ptr, c_associated
    use, intrinsic :: iso_fortran_env, only: int64
    use :: engine_world, only: gpu_device
    use :: images, only: decoded_image, decode_file
    use :: reflection_probes, only: reflection_probe, probe_refusal, cube_refusal, chain_levels, pack_probe, &
        MAX_REFLECTION_PROBES, PROBE_ROWS
    use :: textures, only: create_probe_array, release_probe_array
    implicit none
    private

    public :: reflection_probes_begin, reflection_probes_add, reflection_probes_commit, reflection_probes_release
    public :: reflection_probes_switch, reflection_probes_field
    public :: probe_list, probe_count
    public :: shown_array, shown_info, shown_rows
    public :: reflection_probes_quiet

    ! Wie viele abgewiesene Würfel ein Zug einzeln nennt; die übrigen zählt eine Zeile.
    integer, parameter :: REFUSALS_NAMED = 4

    type(reflection_probe), save :: staged(MAX_REFLECTION_PROBES)
    integer, save :: staged_count = 0
    ! Die Tabelle, wie sie gesetzt ist.
    type(reflection_probe), save :: probe_list(MAX_REFLECTION_PROBES)
    integer, save :: probe_count = 0
    ! Was davon im Bild ist: Array, Zahl und höchste Stufe, je Probe drei Vierer.
    type(c_ptr), save :: probe_array = c_null_ptr
    real(c_float), save :: array_info(4) = 0.0_c_float
    real(c_float), target, save :: shown_rows(4, PROBE_ROWS, MAX_REFLECTION_PROBES) = 0.0_c_float
    integer(int64), save :: array_bytes = 0
    integer, save :: usable_count = 0
    logical, save :: switched_on = .true.
    ! Im Backlauf (--bake-reflections, gesetzt vom Hauptprogramm) schweigt commit: Dort fehlt anfangs jeder Würfel.
    logical, save :: reflection_probes_quiet = .false.

contains

    subroutine reflection_probes_begin()
        staged_count = 0
    end subroutine reflection_probes_begin

    ! Merkt eine Probe für den laufenden Zug; 0 oder der Grund, aus dem sie abgewiesen ist (REFUSED_*).
    function reflection_probes_add(probe) result(reason)
        type(reflection_probe), intent(in) :: probe
        integer :: reason

        reason = probe_refusal(probe, staged(:staged_count))
        if (reason /= 0) return
        staged_count = staged_count + 1
        staged(staged_count) = probe
    end function reflection_probes_add

    ! Ersetzt die Tabelle durch den Zug und liest die Würfel. Fehlende Würfel (noch nicht gebacken) zählt eine Zeile,
    ! einer, der nicht passt, wird genannt (höchstens vier einzeln); seine Probe bleibt in der Tabelle (backbar), aber
    ! aus dem Bild. Liefert die Zahl der Proben im Bild.
    function reflection_probes_commit() result(usable)
        integer :: usable

        type(decoded_image) :: read_cubes(MAX_REFLECTION_PROBES)
        character(len=:), allocatable :: reason
        integer :: k, refused, missing, levels
        logical :: found

        call reflection_probes_release()
        probe_count = staged_count
        probe_list(:probe_count) = staged(:staged_count)
        staged_count = 0
        usable = 0
        refused = 0
        missing = 0
        do k = 1, probe_count
            inquire (file=probe_list(k)%cube, exist=found)
            if (.not. found) then
                missing = missing + 1
                cycle
            end if
            read_cubes(usable + 1) = decode_file(probe_list(k)%cube)
            if (.not. read_cubes(usable + 1)%valid()) then
                reason = "nicht lesbar"
            else if (.not. read_cubes(usable + 1)%mips%valid) then
                reason = "keine FMIP-Datei"
            else
                reason = cube_refusal(read_cubes(usable + 1)%mips, read_cubes(usable + 1)%mip_pixels, probe_list(k)%edge)
            end if
            if (len(reason) > 0) then
                call read_cubes(usable + 1)%release()
                refused = refused + 1
                if (refused <= REFUSALS_NAMED .and. .not. reflection_probes_quiet) print '(a, i0, 4a)', &
                    "Reflexionsprobe ", probe_list(k)%number, ": ", probe_list(k)%cube, ": ", reason
                cycle
            end if
            usable = usable + 1
            shown_rows(:, :, usable) = pack_probe(probe_list(k))
        end do
        if (.not. reflection_probes_quiet) then
            if (refused > REFUSALS_NAMED) print '(a, i0, a)', "Reflexionsproben: ", refused, " Würfel abgewiesen"
            if (missing > 0) print '(a, i0, a)', "Reflexionsproben: ", missing, &
                " Würfel fehlen (noch nicht gebacken), ihre Proben fehlen im Bild"
        end if
        usable_count = usable
        if (usable > 0) then
            levels = chain_levels(maxval(read_cubes(:usable)%width))
            array_info = [real(usable, c_float), real(levels - 1, c_float), 0.0_c_float, 0.0_c_float]
            probe_array = create_probe_array(gpu_device, read_cubes(:usable), levels, array_bytes)
            do k = 1, usable
                call read_cubes(k)%release()
            end do
            ! Die Karte hat das Array abgelehnt (gemeldet): Dann ist auch keine Probe im Bild. Ohne Gerät (--headless,
            ! Backen) zählt, was lesbar war.
            if (c_associated(gpu_device) .and. .not. c_associated(probe_array)) then
                usable = 0
                usable_count = 0
            end if
        end if
    end function reflection_probes_commit

    ! Weltleeren und Ende: nichts mehr im Bild, die Tabelle leer.
    subroutine reflection_probes_release()
        call release_probe_array(gpu_device, probe_array, array_bytes)
        array_bytes = 0
        array_info = 0.0_c_float
        probe_count = 0
        usable_count = 0
    end subroutine reflection_probes_release

    ! Schaltet die Proben im Bild ab und an (die Tabelle bleibt); aus ist jedes Bild wie ohne Proben.
    subroutine reflection_probes_switch(on)
        logical, intent(in) :: on

        switched_on = on
    end subroutine reflection_probes_switch

    ! Das Array für den Renderer: NULL, wenn keine Proben im Bild sind.
    type(c_ptr) function shown_array() result(texture)
        texture = c_null_ptr
        if (switched_on) texture = probe_array
    end function shown_array

    pure function shown_info() result(info)
        real(c_float) :: info(4)

        info = array_info
    end function shown_info

    ! Stand für Skripte: 0 an (1) oder aus (0), 1 Proben in der Tabelle, 2 Proben im Bild, 3 Kante des Arrays,
    ! 4 Mibibytes des Arrays auf der Karte, 5 Backlauf (1: Meldungen schweigen).
    real(c_float) function reflection_probes_field(field) result(value)
        integer, intent(in) :: field

        value = 0.0_c_float
        select case (field)
        case (0); value = merge(1.0_c_float, 0.0_c_float, switched_on)
        case (1); value = real(probe_count, c_float)
        case (2); value = real(usable_count, c_float)
        case (3); if (usable_count > 0) value = 2.0_c_float**array_info(2)
        case (4); value = real(real(array_bytes) / 1048576.0, c_float)
        case (5); value = merge(1.0_c_float, 0.0_c_float, reflection_probes_quiet)
        end select
    end function reflection_probes_field

end module engine_reflection_probes
