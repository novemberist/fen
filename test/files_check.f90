! Area: core
! Modultest für files: die Kennzahl einer Datei (in Blöcken gelesen, vier Bahnen) und wie lange sie bekannt bleibt.
program files_check
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: files, only: file_signature, forget_file_signature, read_binary_file
    implicit none

    character(len=*), parameter :: PATH = "build/files_check.bin", OTHER = "build/files_check_other.bin"
    ! Ein Block von file_signature hat ein Megabyte: Die große Datei reicht über zwei Blöcke und endet schief.
    integer, parameter :: BLOCK = 1048576, LARGE = 2 * BLOCK + 7
    integer, parameter :: SIZES(8) = [0, 1, 3, 4, 5, 17, BLOCK + 4, LARGE]
    integer, parameter :: SPOTS(9) = [1, 2, 4, 5, BLOCK, BLOCK + 1, 2 * BLOCK + 4, LARGE - 2, LARGE]
    integer(c_int8_t), allocatable :: bytes(:), back(:)
    integer(int64) :: first, again, changed, seen(size(SIZES))
    integer :: failures, i, k

    failures = 0
    call check("eine fehlende Datei hat die Kennzahl -1", file_signature("build/files_check_missing.bin") == -1)

    ! Jede Länge um die Grenzen der Worte und Blöcke: dieselbe Kennzahl bei gleichem Inhalt, eine andere je Länge.
    do i = 1, size(SIZES)
        call fill(SIZES(i))
        call write_file(PATH)
        call forget_file_signature()
        seen(i) = file_signature(PATH)
        call forget_file_signature()
        call check("gleicher Inhalt, gleiche Kennzahl", file_signature(PATH) == seen(i) .and. seen(i) /= -1)
        call check("die Datei ist lesbar", read_binary_file(PATH, back))
        call check("und gelesen wird, was geschrieben wurde", size(back) == SIZES(i))
    end do
    do i = 2, size(SIZES)
        call check("andere Länge, andere Kennzahl", all(seen(:i - 1) /= seen(i)))
    end do

    ! Ein einzelnes geändertes Byte, wo immer es steht (Anfang, Wortgrenze, Blockgrenze, die letzten Bytes).
    call fill(LARGE)
    call write_file(PATH)
    call check("Datei über dem Lesebudget wird abgewiesen", .not. read_binary_file(PATH, back, 1024_int64))
    call check("bei Abweisung bleibt kein Inhalt verfügbar", size(back) == 0)
    call check("genau das Lesebudget ist erlaubt", read_binary_file(PATH, back, int(LARGE, int64)))
    call forget_file_signature()
    first = file_signature(PATH)
    again = first
    do k = 1, size(SPOTS)
        bytes(SPOTS(k)) = ieor(bytes(SPOTS(k)), 1_c_int8_t)
        call write_file(PATH)
        ! Ohne zu vergessen gilt die bekannte Kennzahl weiter: Die Datei ist gleich groß, gelesen wird nicht.
        call check("bis zum Vergessen bleibt die Kennzahl die bekannte", file_signature(PATH) == again)
        call forget_file_signature()
        changed = file_signature(PATH)
        call check("ein geändertes Byte ändert die Kennzahl", changed /= first .and. changed /= again .and. changed /= -1)
        again = changed
        bytes(SPOTS(k)) = ieor(bytes(SPOTS(k)), 1_c_int8_t)
    end do
    ! Zwei vertauschte Worte aus verschiedenen Bahnen und zwei aus derselben Bahn.
    call swap(9, 13)
    call write_file(PATH)
    call forget_file_signature()
    call check("zwei vertauschte Worte verschiedener Bahnen ändern die Kennzahl", file_signature(PATH) /= first)
    call swap(9, 13)
    call swap(9, 25)
    call write_file(PATH)
    call forget_file_signature()
    call check("zwei vertauschte Worte derselben Bahn auch", file_signature(PATH) /= first)
    call swap(9, 25)
    call write_file(PATH)
    call forget_file_signature()
    call check("zurückgeschrieben: wieder die erste Kennzahl", file_signature(PATH) == first)

    ! Mehrere Dateien sind zugleich bekannt (eine Welt und die Modelle daneben wechseln sich beim Laden ab).
    bytes(1) = ieor(bytes(1), 1_c_int8_t)
    call write_file(OTHER)
    again = file_signature(OTHER)
    call check("eine zweite Datei hat ihre eigene Kennzahl", again /= first .and. again /= -1)
    call write_file(PATH)
    call check("die erste bleibt daneben bekannt (obwohl inzwischen überschrieben)", file_signature(PATH) == first)
    call check("und die zweite auch", file_signature(OTHER) == again)
    ! Eine andere Länge gilt sofort als andere Datei.
    call fill(LARGE + 1)
    call write_file(PATH)
    call check("andere Länge: neu gelesen, ohne zu vergessen", file_signature(PATH) /= first)
    call forget_file_signature()
    call check("nach dem Vergessen stimmt alles wieder mit dem Inhalt", file_signature(OTHER) == again)

    call remove(PATH)
    call remove(OTHER)
    if (failures == 0) then
        print '(a)', "files_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "files_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    ! Füllt bytes mit n Bytes einer festen Folge, die sich nicht nach vier oder sechzehn Bytes wiederholt.
    subroutine fill(n)
        integer, intent(in) :: n

        integer :: j, state

        if (allocated(bytes)) deallocate (bytes)
        allocate (bytes(n))
        state = 12345
        do j = 1, n
            state = mod(state * 1103 + 12347, 65521)
            bytes(j) = int(mod(state, 256) - 128, c_int8_t)
        end do
    end subroutine fill

    ! Vertauscht die Worte zu vier Bytes, die bei den Bytes a und b beginnen.
    subroutine swap(a, b)
        integer, intent(in) :: a, b

        integer(c_int8_t) :: held(4)

        held = bytes(a:a + 3)
        bytes(a:a + 3) = bytes(b:b + 3)
        bytes(b:b + 3) = held
    end subroutine swap

    subroutine write_file(name)
        character(len=*), intent(in) :: name

        integer :: unit

        open (newunit=unit, file=name, access="stream", form="unformatted", status="replace", action="write")
        write (unit) bytes
        close (unit)
    end subroutine write_file

    subroutine remove(name)
        character(len=*), intent(in) :: name

        integer :: unit, status

        open (newunit=unit, file=name, status="old", iostat=status)
        if (status == 0) close (unit, status="delete")
    end subroutine remove

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program files_check
