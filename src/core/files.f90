! Kleine Helfer für Dateien.
module files
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: int32, int64
    use :: sdl3_filesystem, only: path_information, sdl_path_info
    implicit none
    private

    public :: file_signature, file_time, forget_file_signature, read_binary_file

    ! Die bekannten Kennzahlen (siehe file_signature): je Datei Pfad, Größe, Zeitstempel und Kennzahl.
    type :: known_file
        character(len=:), allocatable :: path
        integer(int64) :: size = -1
        integer(int64) :: time = -1
        integer(int64) :: signature = -1
    end type known_file
    type(known_file), allocatable, save :: known(:)
    integer, save :: known_count = 0
    ! Die zuletzt gefragte Datei steht meist wieder an: dort beginnt die Suche.
    integer, save :: known_last = 0
    ! So viele Worte zu vier Bytes liest file_signature auf einmal (ein Megabyte).
    integer, parameter :: BLOCK_WORDS = 262144

contains

    ! Liest eine ganze Datei als Bytes; bei Fehler bleibt das Ergebnis leer.
    function read_binary_file(path, bytes, max_bytes) result(ok)
        character(len=*), intent(in) :: path
        integer(c_int8_t), allocatable, intent(out) :: bytes(:)
        integer(int64), intent(in), optional :: max_bytes
        logical :: ok

        integer :: unit, status
        integer(int64) :: file_size, limit

        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        ok = status == 0
        if (.not. ok) then
            allocate (bytes(0))
            return
        end if
        limit = int(huge(0), int64)
        if (present(max_bytes)) limit = min(limit, max_bytes)
        inquire (unit=unit, size=file_size, iostat=status)
        if (status == 0) then
            if (file_size < 0 .or. file_size > limit) status = 1
        end if
        if (status == 0) allocate (bytes(file_size), stat=status)
        if (status == 0) then
            if (file_size > 0) read (unit, iostat=status) bytes
        end if
        ok = status == 0
        close (unit)
        if (ok) return
        if (allocated(bytes)) deallocate (bytes)
        allocate (bytes(0))
    end function read_binary_file

    ! Kennzahl für den Inhalt einer Datei: ändert sich der Inhalt, ändert sie sich (so gut wie sicher) auch; wird
    ! genau eine Stelle von bis zu vier Bytes überschrieben, sicher. -1, wenn die Datei nicht lesbar ist. Daran
    ! erkennt die Engine beim Neuladen (engine_reload_assets), welche geladenen Dateien neu zu lesen sind.
    !
    ! Eine einmal bestimmte Kennzahl gilt weiter, solange die Datei gleich groß ist, bis forget_file_signature sie
    ! verwirft; das tut nur das Neuladen, bevor es vergleicht. Dazwischen wird keine Datei ein zweites Mal gelesen:
    ! Eine Welt, die aus einer großen Datei nachlädt, fragt bei jedem neuen Modell, und das Lesen von 1,5 GB hielt
    ! das Bild jedes Mal für Sekunden an. Was das kostet: Wird eine Datei gleich lang überschrieben und danach
    ! noch etwas aus ihr geladen, trägt das Geladene die alte Kennzahl, obwohl es den neuen Inhalt hat. Das
    ! nächste Neuladen bestimmt die Kennzahl neu, findet sie verschieden und liest es noch einmal: einmal zu viel,
    ! nie zu wenig. Den umgekehrten Fehler (alter Inhalt mit neuer Kennzahl, der beim Neuladen unentdeckt bliebe)
    ! kann das Behalten nicht hervorrufen.
    function file_signature(path) result(signature)
        character(len=*), intent(in) :: path
        integer(int64) :: signature

        integer(int64), parameter :: PRIME = 16777619_int64, MASK = 4294967295_int64, BASIS = 2166136261_int64
        integer(int32), allocatable :: block(:)
        integer(c_int8_t) :: rest(3)
        type(known_file), allocatable :: more(:)
        integer(int64) :: file_size, time, lane(4), hash, words, done
        integer :: unit, status, i, n, slot

        signature = -1
        inquire (file=path, size=file_size)
        slot = known_slot(path)
        if (slot > 0) then
            if (known(slot)%size == file_size .and. file_size >= 0) then
                signature = known(slot)%signature
                return
            end if
        end if
        time = file_time(path)
        open (newunit=unit, file=path, access="stream", form="unformatted", status="old", action="read", iostat=status)
        if (status /= 0) return
        inquire (unit=unit, size=file_size)
        file_size = max(file_size, 0_int64)

        ! FNV-1a in vier Bahnen über Worte zu vier Bytes: Jede Bahn nimmt jedes vierte Wort, in 64 Bit gerechnet
        ! und nach jedem Schritt auf 32 Bit gekürzt, damit nichts überläuft. Die Bahnen hängen nicht voneinander
        ! ab, der Prozessor rechnet sie nebeneinander (1,5 GB in einer halben statt in 2,7 Sekunden, bisher ein Byte
        ! je Schritt). Jeder Schritt ist umkehrbar: Ein einzelnes geändertes Wort ändert seine Bahn mit Sicherheit.
        ! Gelesen wird in Blöcken; die Datei liegt dafür nie ganz im Speicher.
        allocate (block(BLOCK_WORDS))
        lane = BASIS
        words = file_size / 4
        done = 0
        do while (done < words .and. status == 0)
            n = int(min(int(BLOCK_WORDS, int64), words - done))
            ! Jeder Block außer dem letzten hat ein Vielfaches von vier Worten: So bleibt jedes Wort in seiner Bahn;
            ! die bis zu drei übrigen des letzten nimmt die erste.
            read (unit, iostat=status) block(:n)
            if (status /= 0) exit
            do i = 1, n - 3, 4
                lane(1) = iand(ieor(lane(1), iand(int(block(i), int64), MASK)) * PRIME, MASK)
                lane(2) = iand(ieor(lane(2), iand(int(block(i + 1), int64), MASK)) * PRIME, MASK)
                lane(3) = iand(ieor(lane(3), iand(int(block(i + 2), int64), MASK)) * PRIME, MASK)
                lane(4) = iand(ieor(lane(4), iand(int(block(i + 3), int64), MASK)) * PRIME, MASK)
            end do
            do i = n - mod(n, 4) + 1, n
                lane(1) = iand(ieor(lane(1), iand(int(block(i), int64), MASK)) * PRIME, MASK)
            end do
            done = done + n
        end do
        ! Die letzten ein bis drei Bytes.
        n = int(file_size - 4 * words)
        if (status == 0 .and. n > 0) then
            read (unit, iostat=status) rest(:n)
            do i = 1, merge(n, 0, status == 0)
                lane(1) = iand(ieor(lane(1), iand(int(rest(i), int64), 255_int64)) * PRIME, MASK)
            end do
        end if
        close (unit)
        if (status /= 0) return
        hash = BASIS
        do i = 1, 4
            hash = iand(ieor(hash, lane(i)) * PRIME, MASK)
        end do
        signature = iand(file_size, 2147483647_int64) * 4294967296_int64 + hash

        if (slot == 0) then
            if (.not. allocated(known)) allocate (known(16))
            if (known_count == size(known)) then
                allocate (more(2 * known_count))
                more(:known_count) = known
                call move_alloc(more, known)
            end if
            known_count = known_count + 1
            slot = known_count
            known(slot)%path = path
        end if
        known(slot)%size = file_size
        known(slot)%time = time
        known(slot)%signature = signature
        known_last = slot
    end function file_signature

    ! Wann die Datei zuletzt geschrieben wurde, in Nanosekunden; -1, wenn es sie nicht gibt.
    function file_time(path) result(time)
        character(len=*), intent(in) :: path
        integer(int64) :: time

        type(sdl_path_info) :: information

        time = -1
        if (path_information(path, information)) time = int(information%modify_time, int64)
    end function file_time

    ! Der Platz der Datei path unter den bekannten Kennzahlen; 0, wenn sie nicht dabei ist.
    function known_slot(path) result(slot)
        character(len=*), intent(in) :: path
        integer :: slot

        integer :: i

        slot = 0
        if (known_last >= 1 .and. known_last <= known_count) then
            if (len(known(known_last)%path) == len(path)) then
                if (known(known_last)%path == path) slot = known_last
            end if
        end if
        if (slot > 0) return
        do i = 1, known_count
            if (len(known(i)%path) /= len(path)) cycle
            if (known(i)%path /= path) cycle
            slot = i
            known_last = i
            return
        end do
    end function known_slot

    ! Verwirft alle bekannten Kennzahlen: Die nächste Frage liest jede Datei wieder wirklich. Für das Neuladen
    ! geänderter Dateien, das am Inhalt erkennen muss, was sich geändert hat. Mit path nur die dieser Datei, und nur
    ! wenn sie seit dem Lesen überschrieben wurde (Zeitstempel): für den Neubau eines einzelnen Modells.
    subroutine forget_file_signature(path)
        character(len=*), intent(in), optional :: path

        integer :: slot

        if (present(path)) then
            slot = known_slot(path)
            if (slot == 0) return
            if (known(slot)%time /= file_time(path) .or. known(slot)%time == -1) known(slot)%size = -1
            return
        end if
        known_count = 0
        known_last = 0
    end subroutine forget_file_signature

end module files
