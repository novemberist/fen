! Laufweite Grenzen außerhalb der Szenenaufbereitung. Kürzungen und begrenzte Vorräte rufen limit_miss auf.
! Rechenkerne zählen auch aus Threads; Ausgabe erfolgt gesammelt im Hauptthread, einmal je Lauf und Name.
! Namen bleiben sortiert, damit Threadfolge weder Meldungen noch Abzüge ordnet. Weltleeren/F5 löschen nichts.
! Bei abgebrochener Suche zählt ein Vorfall, nicht ein nur vermuteter Rest; bekannte Reste zählen einzeln.
module runtime_limits
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private
    public :: limit_miss, runtime_limits_close, runtime_limits_report, runtime_limits_text, runtime_limit_count

    type :: limit_record
        character(len=:), allocatable :: name, detail
        integer(int64) :: missed = 0
        integer :: room = 0
        logical :: told = .false.
    end type limit_record
    type(limit_record), allocatable :: records(:)

contains

    subroutine limit_miss(name, count, room, detail, peak)
        character(len=*), intent(in) :: name
        integer, intent(in) :: count, room
        ! Optionaler Kontext des ersten Vorfalls; der feste Name bleibt der Schlüssel für einmal je Lauf.
        character(len=*), intent(in), optional :: detail
        ! Wiederkehrende Bestände (Lichter je Ansicht): Maximum statt Summe über Bilder.
        logical, intent(in), optional :: peak
        logical :: maximum
        type(limit_record), allocatable :: larger(:)
        integer :: i, n, at

        maximum = .false.
        if (present(peak)) maximum = peak
        if (count <= 0) return
        !$omp critical(runtime_limit_guard)
        if (.not. allocated(records)) allocate (records(0))
        n = size(records)
        at = n + 1
        do i = 1, n
            if (records(i)%name >= name) then
                at = i
                exit
            end if
        end do
        if (at <= n) then
            if (records(at)%name /= name) call insert()
        else
            call insert()
        end if
        ! Sättigung statt Integerüberlauf in beliebig langen Läufen.
        if (maximum) then
            records(at)%missed = max(records(at)%missed, int(count, int64))
        else
            records(at)%missed = records(at)%missed + min(int(count, int64), huge(0_int64) - records(at)%missed)
        end if
        records(at)%room = min(records(at)%room, room)
        !$omp end critical(runtime_limit_guard)

    contains
        subroutine insert()
            allocate (larger(n + 1))
            larger(:at - 1) = records(:at - 1)
            larger(at + 1:) = records(at:)
            larger(at)%name = name
            if (present(detail)) larger(at)%detail = detail
            larger(at)%room = room
            call move_alloc(larger, records)
        end subroutine insert
    end subroutine limit_miss

    ! Nur im Hauptthread, nach Abschluss aller Rechenaufträge.
    subroutine runtime_limits_close()
        integer :: i
        if (.not. allocated(records)) return
        do i = 1, size(records)
            if (records(i)%told) cycle
            records(i)%told = .true.
            if (allocated(records(i)%detail)) then
                print '(a, i0, a, i0, a)', "Grenze erreicht: " // records(i)%name // ": Vorrat ", &
                    records(i)%room, " voll, ", records(i)%missed, " Kürzungen gezählt. " // records(i)%detail
                cycle
            end if
            print '(a, i0, a, i0, a)', "Grenze erreicht: " // records(i)%name // ": Vorrat ", &
                records(i)%room, " voll, ", records(i)%missed, " Kürzungen gezählt."
        end do
    end subroutine runtime_limits_close

    subroutine runtime_limits_report()
        integer :: i
        call runtime_limits_close()
        if (.not. allocated(records)) return
        do i = 1, size(records)
            print '(a, i0, a, i0, a)', "Grenzen: " // records(i)%name // ": ", records(i)%missed, &
                " Kürzungen (Vorrat ", records(i)%room, "); gemeldet 1 mal"
            if (allocated(records(i)%detail)) print '(a)', "Grenzen-Kontext: " // records(i)%name // ": " // records(i)%detail
        end do
    end subroutine runtime_limits_report

    ! Nur lesend; leere Zähler erzeugen weder eine neue Zeile noch einen Schlussumbruch.
    function runtime_limits_text() result(text)
        character(len=:), allocatable :: text
        character(len=32) :: count_text, room_text
        integer :: i
        text = ""
        if (.not. allocated(records)) return
        do i = 1, size(records)
            write (count_text, '(i0)') records(i)%missed
            write (room_text, '(i0)') records(i)%room
            if (len(text) > 0) text = text // new_line("a")
            text = text // "limit " // records(i)%name // "  Kürzungen " // trim(count_text) &
                // "  Vorrat " // trim(room_text)
            if (allocated(records(i)%detail)) text = text // "  " // records(i)%detail
        end do
    end function runtime_limits_text

    function runtime_limit_count(name) result(count)
        character(len=*), intent(in) :: name
        integer(int64) :: count
        integer :: i
        count = 0
        if (.not. allocated(records)) return
        do i = 1, size(records)
            if (records(i)%name == name) count = records(i)%missed
        end do
    end function runtime_limit_count
end module runtime_limits
