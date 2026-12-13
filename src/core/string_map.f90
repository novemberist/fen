! Zuordnung von Zeichenketten zu ganzen Zahlen (Hash-Tabelle mit offener Adressierung).
! Gedacht für Nachschlagen nach Namen oder Pfaden, etwa im Textur-Cache.
module string_map_module
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: string_map

    integer, parameter :: INITIAL_CAPACITY = 16

    type :: slot
        character(len=:), allocatable :: key   ! nicht alloziert: Platz ist frei
        integer :: value = 0
    end type slot

    type :: string_map
        private
        type(slot), allocatable :: slots(:)
        integer :: used = 0
    contains
        procedure :: set
        procedure :: find
        procedure :: remove
        procedure :: count => entry_count
        procedure, private :: locate
        procedure, private :: grow
    end type string_map

contains

    ! Trägt key mit value ein oder ersetzt den bisherigen Wert.
    subroutine set(self, key, value)
        class(string_map), intent(inout) :: self
        character(len=*), intent(in) :: key
        integer, intent(in) :: value

        integer :: position

        if (.not. allocated(self%slots)) allocate (self%slots(INITIAL_CAPACITY))
        ! Höchstens zwei Drittel belegt, damit die Suche kurz bleibt.
        if (3 * (self%used + 1) > 2 * size(self%slots)) call self%grow()

        position = self%locate(key)
        if (.not. allocated(self%slots(position)%key)) then
            self%slots(position)%key = key
            self%used = self%used + 1
        end if
        self%slots(position)%value = value
    end subroutine set

    ! Liefert .true. und den Wert, wenn key eingetragen ist; sonst .false., value bleibt dann 0.
    function find(self, key, value) result(found)
        class(string_map), intent(in) :: self
        character(len=*), intent(in) :: key
        integer, intent(out) :: value
        logical :: found

        integer :: position

        value = 0
        found = .false.
        if (.not. allocated(self%slots)) return
        position = self%locate(key)
        found = allocated(self%slots(position)%key)
        if (found) value = self%slots(position)%value
    end function find

    ! Entfernt key; liefert, ob es ihn gab. Die Einträge dahinter rücken nach, damit die Suche sie weiter findet.
    function remove(self, key) result(found)
        class(string_map), intent(inout) :: self
        character(len=*), intent(in) :: key
        logical :: found

        integer :: hole, next, home, capacity

        found = .false.
        if (.not. allocated(self%slots)) return
        hole = self%locate(key)
        if (.not. allocated(self%slots(hole)%key)) return
        found = .true.
        capacity = size(self%slots)
        deallocate (self%slots(hole)%key)
        self%used = self%used - 1
        next = modulo(hole, capacity) + 1
        do while (allocated(self%slots(next)%key))
            ! Ein Eintrag darf in die Lücke rücken, wenn sein eigentlicher Platz nicht zwischen Lücke und ihm liegt.
            home = int(modulo(hash(self%slots(next)%key), int(capacity, int64))) + 1
            if (modulo(next - home, capacity) >= modulo(next - hole, capacity)) then
                call move_alloc(self%slots(next)%key, self%slots(hole)%key)
                self%slots(hole)%value = self%slots(next)%value
                hole = next
            end if
            next = modulo(next, capacity) + 1
        end do
    end function remove

    pure function entry_count(self) result(count)
        class(string_map), intent(in) :: self
        integer :: count

        count = self%used
    end function entry_count

    ! Platz von key oder der freie Platz, an den key gehört. Es gibt immer freie Plätze.
    pure function locate(self, key) result(position)
        class(string_map), intent(in) :: self
        character(len=*), intent(in) :: key
        integer :: position

        position = int(modulo(hash(key), int(size(self%slots), int64))) + 1
        do while (allocated(self%slots(position)%key))
            if (self%slots(position)%key == key) then
                ! Der Vergleich == ignoriert Leerzeichen am Ende; die Länge unterscheidet solche Schlüssel.
                if (len(self%slots(position)%key) == len(key)) return
            end if
            position = modulo(position, size(self%slots)) + 1
        end do
    end function locate

    ! Verdoppelt die Tabelle und trägt alle Einträge neu ein.
    subroutine grow(self)
        class(string_map), intent(inout) :: self

        type(slot), allocatable :: old(:)
        integer :: i, position

        call move_alloc(self%slots, old)
        allocate (self%slots(2 * size(old)))
        do i = 1, size(old)
            if (allocated(old(i)%key)) then
                position = self%locate(old(i)%key)
                call move_alloc(old(i)%key, self%slots(position)%key)
                self%slots(position)%value = old(i)%value
            end if
        end do
    end subroutine grow

    ! FNV-1a mit 32 Bit, gerechnet in 64 Bit, weil Fortran keine vorzeichenlosen Zahlen kennt.
    pure function hash(key) result(value)
        character(len=*), intent(in) :: key
        integer(int64) :: value

        integer(int64), parameter :: OFFSET_BASIS = 2166136261_int64, PRIME = 16777619_int64
        integer(int64), parameter :: MASK = 4294967295_int64
        integer :: i

        value = OFFSET_BASIS
        do i = 1, len(key)
            value = iand(ieor(value, int(iachar(key(i:i)), int64)) * PRIME, MASK)
        end do
    end function hash

end module string_map_module
