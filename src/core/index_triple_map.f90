! Zuordnung von Tripeln ganzer Zahlen zu einer ganzen Zahl (Hash-Tabelle mit offener Adressierung).
! Gebraucht beim Modell-Import: Ein Eckpunkt ist dort durch drei Indizes bestimmt (Position, Texturkoordinate,
! Normale), und gleiche Tripel sollen denselben Vertex ergeben.
module index_triple_map
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: triple_map

    integer, parameter :: INITIAL_CAPACITY = 1024

    type :: triple_map
        private
        integer, allocatable :: keys(:, :)    ! (3, Plätze)
        integer, allocatable :: values(:)     ! 0: Platz ist frei; eingetragen werden nur positive Werte
        integer :: used = 0
    contains
        procedure :: find_or_add
        procedure :: count => entry_count
        procedure, private :: locate
        procedure, private :: grow
    end type triple_map

contains

    ! Liefert den Wert zu key. Ist key neu, wird new_value (größer als 0) eingetragen und zurückgegeben;
    ! added sagt, welcher der beiden Fälle vorlag.
    function find_or_add(self, key, new_value, added) result(value)
        class(triple_map), intent(inout) :: self
        integer, intent(in) :: key(3), new_value
        logical, intent(out) :: added
        integer :: value

        integer :: position

        if (.not. allocated(self%values)) then
            allocate (self%keys(3, INITIAL_CAPACITY), self%values(INITIAL_CAPACITY))
            self%values = 0
        end if
        ! Höchstens zwei Drittel belegt, damit die Suche kurz bleibt.
        if (3 * (self%used + 1) > 2 * size(self%values)) call self%grow()

        position = self%locate(key)
        added = self%values(position) == 0
        if (added) then
            self%keys(:, position) = key
            self%values(position) = new_value
            self%used = self%used + 1
        end if
        value = self%values(position)
    end function find_or_add

    pure function entry_count(self) result(count)
        class(triple_map), intent(in) :: self
        integer :: count

        count = self%used
    end function entry_count

    ! Platz von key oder der freie Platz, an den key gehört.
    pure function locate(self, key) result(position)
        class(triple_map), intent(in) :: self
        integer, intent(in) :: key(3)
        integer :: position

        integer(int64), parameter :: MASK = 4294967295_int64
        integer(int64) :: hash

        ! Multiplikationen mit ungeraden Zahlen mischen die Indizes. Gerechnet wird in 64 Bit; die Faktoren
        ! bleiben unter 2**27, damit das Produkt mit einem 32-Bit-Wert nicht überläuft.
        hash = iand(int(key(1), int64) * 73856093_int64, MASK)
        hash = iand(ieor(hash, int(key(2), int64) * 19349663_int64), MASK)
        hash = iand(ieor(hash, int(key(3), int64) * 83492791_int64), MASK)
        hash = iand(ieor(hash, shiftr(hash, 16)) * 73244475_int64, MASK)
        hash = ieor(hash, shiftr(hash, 16))

        position = int(modulo(hash, int(size(self%values), int64))) + 1
        do while (self%values(position) /= 0)
            if (all(self%keys(:, position) == key)) return
            position = modulo(position, size(self%values)) + 1
        end do
    end function locate

    ! Verdoppelt die Tabelle und trägt alle Einträge neu ein.
    subroutine grow(self)
        class(triple_map), intent(inout) :: self

        integer, allocatable :: old_keys(:, :), old_values(:)
        integer :: i, position

        call move_alloc(self%keys, old_keys)
        call move_alloc(self%values, old_values)
        allocate (self%keys(3, 2 * size(old_values)), self%values(2 * size(old_values)))
        self%values = 0
        do i = 1, size(old_values)
            if (old_values(i) /= 0) then
                position = self%locate(old_keys(:, i))
                self%keys(:, position) = old_keys(:, i)
                self%values(position) = old_values(i)
            end if
        end do
    end subroutine grow

end module index_triple_map
