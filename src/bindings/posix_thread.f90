! Eigene Schnittstellen zur libc für die Zeitstatistik des Ton-Threads: die CPU-Zeit des aufrufenden Threads
! (CLOCK_THREAD_CPUTIME_ID) und, einmal im Rückruf, Politik und Priorität dieses Threads. Kein C-Code, kein Aufruf in
! libgomp. clock_gettime mit CLOCK_THREAD_CPUTIME_ID ist ein echter Syscall (die vDSO bedient diese Uhr nicht), je Block
! zwei, zusammen wenige µs, die in die gemessene Rechenzeit eingehen; er allokiert und blockiert nicht, ist also im
! Ton-Thread erlaubt. Die Symbole liefert
! die libc direkt (clock_gettime seit glibc 2.17, sched_*- und getpriority seit jeher; kein -lrt nötig).
!
! Die Strukturen sind die der Linux-ABI: struct timespec mit time_t/long in Sekunden und Nanosekunden, struct
! sched_param mit einem int. Keine Ausgabe, kein Zustand über den Aufruf hinaus.
module posix_thread
    use, intrinsic :: iso_c_binding, only: c_f_pointer, c_int, c_long, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    ! Werte der Linux-ABI (sched.h, time.h). SCHED_OTHER ist die Vorgabe ohne Echtzeitpriorität; FIFO und RR sind
    ! Echtzeitpolitiken mit einer Priorität 1 bis 99; BATCH und IDLE sind wie OTHER nice-gesteuert, DEADLINE hat keine
    ! Priorität. PRIO_PROCESS wählt für getpriority den aufrufenden Thread. SCHED_RESET_ON_FORK ist ein Zusatzbit, das
    ! sched_getscheduler mitliefert, wenn rtkit oder PipeWire es gesetzt haben.
    integer, parameter, public :: POSIX_SCHED_OTHER = 0
    integer, parameter, public :: POSIX_SCHED_FIFO = 1
    integer, parameter, public :: POSIX_SCHED_RR = 2
    integer, parameter, public :: POSIX_SCHED_BATCH = 3
    integer, parameter, public :: POSIX_SCHED_IDLE = 5
    integer, parameter, public :: POSIX_SCHED_DEADLINE = 6
    integer, parameter :: POSIX_SCHED_RESET_ON_FORK = int(z'40000000')
    ! Unbekannte Priorität: außerhalb von nice (-20 bis 19) und Echtzeit (1 bis 99), weil -1 ein gültiger nice-Wert
    ! ist und von einem Fehler nicht zu unterscheiden wäre.
    integer, parameter, public :: POSIX_PRIORITY_UNKNOWN = -1000
    integer, parameter :: POSIX_CLOCK_THREAD_CPUTIME = 3
    integer, parameter :: POSIX_PRIO_PROCESS = 0

    type, bind(C) :: posix_timespec
        integer(c_long) :: tv_sec
        integer(c_long) :: tv_nsec
    end type posix_timespec

    type, bind(C) :: posix_sched_param
        integer(c_int) :: sched_priority
    end type posix_sched_param

    public :: posix_thread_cpu_nanoseconds, posix_thread_scheduling

    interface
        ! int clock_gettime(clockid_t clockid, struct timespec *tp)
        ! 0 bei Erfolg. CLOCK_THREAD_CPUTIME_ID ist die verbrauchte CPU-Zeit des aufrufenden Threads.
        function c_clock_gettime(clock_id, value) bind(C, name="clock_gettime") result(status)
            import :: c_int, posix_timespec
            implicit none
            integer(c_int), value, intent(in) :: clock_id
            type(posix_timespec), intent(out) :: value
            integer(c_int) :: status
        end function c_clock_gettime

        ! int sched_getscheduler(pid_t pid): Politik des Threads; 0 (pid 0) ist der aufrufende Thread. -1 bei Fehler.
        function c_sched_getscheduler(pid) bind(C, name="sched_getscheduler") result(policy)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: pid
            integer(c_int) :: policy
        end function c_sched_getscheduler

        ! int sched_getparam(pid_t pid, struct sched_param *param): 0 bei Erfolg.
        function c_sched_getparam(pid, param) bind(C, name="sched_getparam") result(status)
            import :: c_int, posix_sched_param
            implicit none
            integer(c_int), value, intent(in) :: pid
            type(posix_sched_param), intent(out) :: param
            integer(c_int) :: status
        end function c_sched_getparam

        ! int getpriority(int which, id_t who): nice-Wert des Threads (PRIO_PROCESS, 0). -1 kann auch ein gültiger
        ! Wert sein; errno prüfen wir nicht, weil -1 als „unbekannt“ genügt.
        function c_getpriority(which, who) bind(C, name="getpriority") result(priority)
            import :: c_int
            implicit none
            integer(c_int), value, intent(in) :: which, who
            integer(c_int) :: priority
        end function c_getpriority

        ! int *__errno_location(void): die thread-lokale errno der glibc. getpriority liefert -1 auch als gültigen
        ! nice-Wert; nur errno unterscheidet den Fehlerfall.
        function c_errno_location() bind(C, name="__errno_location") result(address)
            import :: c_ptr
            implicit none
            type(c_ptr) :: address
        end function c_errno_location
    end interface

contains

    ! CPU-Zeit des aufrufenden Threads in Nanosekunden seit dem Start des Threads; -1, wenn die Uhr nicht verfügbar
    ! ist. Ein Syscall ohne Allokation; im Ton-Thread erlaubt.
    function posix_thread_cpu_nanoseconds() result(nanoseconds)
        integer(int64) :: nanoseconds

        type(posix_timespec) :: value
        integer(c_int) :: status

        nanoseconds = -1_int64
        status = c_clock_gettime(POSIX_CLOCK_THREAD_CPUTIME, value)
        if (status /= 0_c_int) return
        nanoseconds = int(value%tv_sec, int64) * 1000000000_int64 + int(value%tv_nsec, int64)
    end function posix_thread_cpu_nanoseconds

    ! Politik (ohne das Zusatzbit SCHED_RESET_ON_FORK) und Priorität des aufrufenden Threads: für OTHER, BATCH und IDLE
    ! der nice-Wert, sonst die Priorität aus sched_getparam (FIFO/RR 1 bis 99, DEADLINE 0).
    ! -1 bzw. POSIX_PRIORITY_UNKNOWN, wenn die libc nichts liefert. Nur zur Anzeige; die Engine setzt keine Priorität.
    subroutine posix_thread_scheduling(policy, priority)
        integer, intent(out) :: policy, priority

        integer(c_int) :: current, status, value
        integer(c_int), pointer :: error_number
        type(posix_sched_param) :: param

        policy = -1
        priority = POSIX_PRIORITY_UNKNOWN
        current = c_sched_getscheduler(0_c_int)
        if (current < 0_c_int) return
        current = iand(current, not(int(POSIX_SCHED_RESET_ON_FORK, c_int)))
        policy = int(current)
        if (current == POSIX_SCHED_OTHER .or. current == POSIX_SCHED_BATCH .or. current == POSIX_SCHED_IDLE) then
            call c_f_pointer(c_errno_location(), error_number)
            error_number = 0_c_int
            value = c_getpriority(POSIX_PRIO_PROCESS, 0_c_int)
            if (value == -1_c_int) then
                ! -1 ist ein gültiger nice-Wert; nur eine gesetzte errno zeigt den Fehler.
                if (error_number /= 0_c_int) return
            end if
            priority = int(value)
        else
            param%sched_priority = 0_c_int
            status = c_sched_getparam(0_c_int, param)
            if (status == 0_c_int) priority = int(param%sched_priority)
        end if
    end subroutine posix_thread_scheduling

end module posix_thread
