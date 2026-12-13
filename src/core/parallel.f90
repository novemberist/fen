! Arbeit auf mehrere Kerne verteilen. Die Rechenkerne der Engine sind Schleifen über zusammenhängende Arrays ohne
! Abhängigkeiten zwischen den Elementen; verteilt wird, indem das Array in Stücke geteilt und derselbe Kern auf
! jedem Stück in einem eigenen Thread gerufen wird (OpenMP):
!
!     chunks = chunk_count(n)
!     !$omp parallel do schedule(static) private(first, last) num_threads(chunks) if (chunks > 1)
!     do chunk = 1, chunks
!         call chunk_range(n, chunks, chunk, first, last)
!         call kernel(a(first:last), b(first:last))
!     end do
!
! Kleine Arrays bleiben in einem Stück: Threads zu wecken kostet mehr, als ein paar tausend Elemente bringen.
! Das Ergebnis hängt nicht von der Zahl der Threads ab.
module parallel
    use :: omp_lib, only: omp_get_num_procs, omp_set_num_threads
    implicit none
    private

    public :: chunk_count, chunk_range, set_thread_count, thread_count

    ! Mindestens so viele Elemente pro Stück (gemessen mit tools/bench_swarm.sh).
    integer, parameter, public :: MIN_CHUNK = 4096
    integer, parameter :: DEFAULT_LIMIT = 8
    integer :: threads = 1

contains

    ! Legt die Zahl der Threads fest. count 0 wählt selbst: die Hälfte der logischen Prozessoren (das sind bei
    ! Hyperthreading die echten Kerne), höchstens acht.
    subroutine set_thread_count(count)
        integer, intent(in) :: count

        threads = count
        if (count <= 0) threads = max(1, min(DEFAULT_LIMIT, omp_get_num_procs() / 2))
        call omp_set_num_threads(threads)
    end subroutine set_thread_count

    pure function thread_count() result(count)
        integer :: count

        count = threads
    end function thread_count

    ! In wie viele Stücke n Elemente geteilt werden; smallest ist die Mindestgröße eines Stücks (Vorgabe MIN_CHUNK).
    pure function chunk_count(n, smallest) result(chunks)
        integer, intent(in) :: n
        integer, intent(in), optional :: smallest
        integer :: chunks

        integer :: least

        least = MIN_CHUNK
        if (present(smallest)) least = max(1, smallest)
        chunks = max(1, min(threads, n / least))
    end function chunk_count

    ! Grenzen des Stücks chunk von chunks gleich großen Stücken über 1..n.
    pure subroutine chunk_range(n, chunks, chunk, first, last)
        integer, intent(in) :: n, chunks, chunk
        integer, intent(out) :: first, last

        first = int(int(n, 8) * (chunk - 1) / chunks) + 1
        last = int(int(n, 8) * chunk / chunks)
    end subroutine chunk_range

end module parallel
