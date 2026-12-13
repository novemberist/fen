! Listen von Paaren sich berührender Körper: aus Schlüsseln (zwei Nummern in einer Zahl) sortieren, doppelte
! streichen, zwei Listen zusammenführen.
module pair_lists
    use, intrinsic :: iso_c_binding, only: c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: unique_pairs, merge_pairs

contains

    ! Sortiert die gesammelten Paare und trägt jedes einmal ein.
    ! Nicht pure: meldet eine Kürzung über limit_miss; nur seriell rufen (Zusammenführen nach den Kernen).
    subroutine unique_pairs(keys, first, second, count, overflow)
        integer(int64), intent(inout) :: keys(:)
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(out) :: count
        logical, intent(out), optional :: overflow

        integer :: i

        if (present(overflow)) overflow = .false.
        call sort_keys(keys)
        count = 0
        do i = 1, size(keys)
            if (i > 1) then
                if (keys(i) == keys(i - 1)) cycle
            end if
            if (count == size(first)) then
                if (present(overflow)) overflow = .true.
                call limit_miss("Berührungen", 1, size(first))
                exit
            end if
            count = count + 1
            first(count) = int(keys(i) / 2_int64**32, c_int32_t)
            second(count) = int(modulo(keys(i), 2_int64**32), c_int32_t)
        end do
    end subroutine unique_pairs

    ! Nimmt die Paare extra_first/extra_second in die Liste first/second mit count Einträgen auf. Das Ergebnis ist
    ! nach der ersten, dann nach der zweiten Nummer geordnet und nennt jedes Paar einmal.
    subroutine merge_pairs(first, second, count, extra_first, extra_second, overflow)
        integer(c_int32_t), intent(inout) :: first(:), second(:)
        integer, intent(inout) :: count
        integer(c_int32_t), intent(in) :: extra_first(:), extra_second(:)
        logical, intent(out), optional :: overflow

        integer(int64) :: keys(count + size(extra_first))
        integer :: i

        do i = 1, count
            keys(i) = int(first(i), int64) * 2_int64**32 + int(second(i), int64)
        end do
        do i = 1, size(extra_first)
            keys(count + i) = int(extra_first(i), int64) * 2_int64**32 + int(extra_second(i), int64)
        end do
        call unique_pairs(keys, first, second, count, overflow)
    end subroutine merge_pairs

    ! Heapsort, aufsteigend.
    pure subroutine sort_keys(keys)
        integer(int64), intent(inout) :: keys(:)

        integer(int64) :: held
        integer :: n, start, last

        n = size(keys)
        do start = n / 2, 1, -1
            call sift(keys, start, n)
        end do
        do last = n, 2, -1
            held = keys(1)
            keys(1) = keys(last)
            keys(last) = held
            call sift(keys, 1, last - 1)
        end do
    end subroutine sort_keys

    ! Lässt den Eintrag an der Stelle root_start im Haufen bis bottom an seinen Platz sinken.
    pure subroutine sift(keys, root_start, bottom)
        integer(int64), intent(inout) :: keys(:)
        integer, intent(in) :: root_start, bottom

        integer(int64) :: moving
        integer :: root, child

        root = root_start
        moving = keys(root)
        do
            child = 2 * root
            if (child > bottom) exit
            if (child < bottom) then
                if (keys(child + 1) > keys(child)) child = child + 1
            end if
            if (keys(child) <= moving) exit
            keys(root) = keys(child)
            root = child
        end do
        keys(root) = moving
    end subroutine sift

end module pair_lists
