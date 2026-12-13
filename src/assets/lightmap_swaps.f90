! Vorberechnete Lichtkarten anstelle derer aus den Modelldateien: eine Liste, die je Lichtkarte (ihr Name, wie der
! Lader ihn führt: ein Pfad oder der Name eines eingebetteten Bilds) eine Bilddatei und ihren Faktor nennt. Die Engine
! schreibt sie beim Vorberechnen (engine_bake.f90, Option --bake-lightmaps), ein Skript lädt sie mit
! use-baked-lightmaps, und der Modell-Cache fragt beim Bau jedes Teils mit einer Lichtkarte hier nach.
! Datei: je Karte eine Zeile aus Faktor, Pfad des Bilds und Name der ersetzten Karte, durch Tabulatoren getrennt.
! Der Faktor muss endlich und positiv sein (gfortran liest „NaN“ und „Inf“ als Zahl, und jeder Vergleich mit NaN
! ist falsch; sonst käme beides durch „<= 0“ und verdürbe jede Karte, die den Eintrag nutzt).
module lightmap_swaps
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_LIGHTMAPS
    use :: scratch_files, only: scratch_claim, scratch_discard, scratch_finish
    implicit none
    private

    public :: load_lightmap_swaps, clear_lightmap_swaps, swapped_lightmap, write_lightmap_swaps, lightmap_swap
    public :: lightmap_list_name

    type :: lightmap_swap
        character(len=:), allocatable :: key
        character(len=:), allocatable :: path
        real(c_float) :: scale = 1.0_c_float
    end type lightmap_swap

    type(lightmap_swap), allocatable, save :: swaps(:)
    ! Name der geladenen Liste, wie der Aufrufer ihn nannte (leer ohne Liste).
    character(len=:), allocatable, save :: list_name

contains

    ! Vergisst alle Einträge: Modelle, die danach geladen werden, bekommen wieder die Karten ihrer Datei.
    subroutine clear_lightmap_swaps()
        if (allocated(swaps)) deallocate (swaps)
        list_name = ""
    end subroutine clear_lightmap_swaps

    ! Name der zuletzt geladenen Liste (name von load_lightmap_swaps, sonst ihr Pfad); leer ohne Liste.
    function lightmap_list_name() result(name)
        character(len=:), allocatable :: name
        name = ""
        if (allocated(list_name)) name = list_name
    end function lightmap_list_name

    ! Liest die Liste aus der Datei path und ersetzt die bisherige; count nennt ihre Einträge, error die Ursache, wenn
    ! es nicht geht (leer bei Erfolg; die bisherige Liste bleibt dann).
    subroutine load_lightmap_swaps(path, count, error, name)
        character(len=*), intent(in) :: path
        integer, intent(out) :: count
        character(len=:), allocatable, intent(out) :: error
        ! Unter diesem Namen meldet lightmap_list_name die Liste (der Pfad, wie das Skript ihn nannte).
        character(len=*), intent(in), optional :: name

        type(lightmap_swap), allocatable :: read_swaps(:), larger(:)
        type(lightmap_swap) :: entry
        character(len=4096) :: line
        integer :: unit, status, first_tab, second_tab, used, i, filled

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_LIGHTMAPS)
        count = 0
        error = ""
        open (newunit=unit, file=path, status="old", action="read", iostat=status)
        if (status /= 0) then
            error = "Datei nicht lesbar"
            return
        end if
        ! Die Liste wächst durch Verdoppeln: Wüchse sie je Zeile um eins (read_swaps = [read_swaps, entry]), kopierten
        ! 5.000 Zeilen rund 12 Millionen Einträge samt Texten, im Profil sanitize über 900 MB.
        allocate (read_swaps(16))
        used = 0
        do
            ! Ohne Vorschub: Endet der Satz nicht im Puffer, ist die Zeile länger als 4096 Zeichen; sonst schnitte das
            ! Lesen sie still ab (Pfad oder Name verstümmelt).
            line = ""
            read (unit, '(a)', advance='no', size=filled, iostat=status) line
            if (status == 0) then
                error = "Zeile länger als 4096 Zeichen: " // line(:60) // " …"
                exit
            end if
            if (is_iostat_end(status) .and. filled == 0) exit
            if (.not. is_iostat_eor(status) .and. .not. is_iostat_end(status)) exit
            if (len_trim(line) == 0) cycle
            first_tab = index(line, achar(9))
            second_tab = 0
            if (first_tab > 0) second_tab = first_tab + index(line(first_tab + 1:), achar(9))
            if (first_tab < 2 .or. second_tab <= first_tab + 1 .or. second_tab >= len_trim(line)) then
                error = "Zeile ohne Faktor, Pfad und Name: " // trim(line)
                exit
            end if
            read (line(:first_tab - 1), *, iostat=status) entry%scale
            ! NaN und Inf liest gfortran als Zahl; „<= 0“ fängt sie nicht (jeder Vergleich mit NaN ist falsch), und ein
            ! solcher Faktor verdürbe jede Lichtkarte, die ihn nutzt. Deshalb endlich und positiv verlangen.
            if (status /= 0) then
                error = "Zeile ohne gültigen Faktor: " // trim(line)
                exit
            end if
            if (.not. ieee_is_finite(entry%scale)) then
                error = "Zeile mit keinem endlichen Faktor: " // trim(line)
                exit
            end if
            if (entry%scale <= 0.0_c_float) then
                error = "Zeile ohne gültigen Faktor: " // trim(line)
                exit
            end if
            entry%path = line(first_tab + 1:second_tab - 1)
            entry%key = trim(line(second_tab + 1:))
            if (used == size(read_swaps)) then
                allocate (larger(2 * used))
                do i = 1, used
                    call move_alloc(read_swaps(i)%path, larger(i)%path)
                    call move_alloc(read_swaps(i)%key, larger(i)%key)
                    larger(i)%scale = read_swaps(i)%scale
                end do
                call move_alloc(larger, read_swaps)
            end if
            used = used + 1
            read_swaps(used) = entry
        end do
        close (unit)
        if (len(error) > 0) return
        if (allocated(swaps)) deallocate (swaps)
        allocate (swaps(used))
        do i = 1, used
            call move_alloc(read_swaps(i)%path, swaps(i)%path)
            call move_alloc(read_swaps(i)%key, swaps(i)%key)
            swaps(i)%scale = read_swaps(i)%scale
        end do
        count = size(swaps)
        if (present(name)) then
            list_name = name
        else
            list_name = path
        end if
    end subroutine load_lightmap_swaps

    ! Schreibt eine Liste als Datei, wie load_lightmap_swaps sie liest.
    subroutine write_lightmap_swaps(path, entries, error)
        character(len=*), intent(in) :: path
        type(lightmap_swap), intent(in) :: entries(:)
        character(len=:), allocatable, intent(out) :: error

        integer :: unit, status, i
        character(len=:), allocatable :: temporary, text
        character(len=64) :: number
        logical :: claimed

        error = ""
        ! Der Text im Speicher, dann als Strom in eine eigene Nebendatei und umbenannt (scratch_files.f90): Ein Abbruch
        ! oder eine volle Platte mitten im Schreiben lässt die alte Liste stehen, und die Größe der Datei zeigt einen
        ! Schreibfehler, den gfortran nicht meldet.
        text = ""
        do i = 1, size(entries)
            write (number, '(f0.4)') entries(i)%scale
            text = text // trim(number) // achar(9) // entries(i)%path // achar(9) // entries(i)%key // achar(10)
        end do
        call scratch_claim(path, temporary, claimed)
        if (.not. claimed) then
            error = "Datei nicht schreibbar"
            return
        end if
        open (newunit=unit, file=temporary, access="stream", form="unformatted", status="old", action="write", &
              iostat=status)
        if (status /= 0) then
            call scratch_discard(temporary)
            error = "Datei nicht schreibbar"
            return
        end if
        write (unit, iostat=status) text
        if (.not. scratch_finish(unit, temporary, path, status == 0)) status = 1
        if (status /= 0) error = "Datei nicht schreibbar"
    end subroutine write_lightmap_swaps

    ! Ob es für die Lichtkarte key einen Eintrag gibt; path und scale nennen dann Bild und Faktor.
    function swapped_lightmap(key, path, scale) result(found)
        character(len=*), intent(in) :: key
        character(len=:), allocatable, intent(out) :: path
        real(c_float), intent(out) :: scale
        logical :: found

        integer :: i

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_LIGHTMAPS)
        found = .false.
        path = ""
        scale = 1.0_c_float
        if (.not. allocated(swaps)) return
        do i = 1, size(swaps)
            if (swaps(i)%key /= key) cycle
            found = .true.
            path = swaps(i)%path
            scale = swaps(i)%scale
            return
        end do
    end function swapped_lightmap

end module lightmap_swaps
