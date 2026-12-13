! Monotone Uhr des Prozesses in Nanosekunden: eine Quelle für die Skript-API (monotonic_ns in api_time) und
! die Fristen des Umwandlers (convert_setup, convert_video; src/convert hängt nicht an SDL, deshalb system_clock).
! Ursprung ist der erste Aufruf im Prozess; Laden, Weltleeren und Pause setzen sie nicht zurück. Nicht
! wiederholbar: Was in Spielzustand oder Bild einfließt, zählt in Schritten der Spiellogik.
module monotonic_clock
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: monotonic_ns

    integer(int64), parameter :: NS_PER_SECOND = 1000000000_int64

    integer(int64), save :: origin = 0
    logical, save :: started = .false.

contains

    ! Nanosekunden seit dem ersten Aufruf; -1, wenn das System keine Uhr meldet (rate 0, count -huge).
    ! Von jedem Thread lesbar; den Ursprung schützt ein benannter kritischer Abschnitt.
    function monotonic_ns() result(nanoseconds)
        integer(int64) :: nanoseconds
        integer(int64) :: count, rate

        call system_clock(count, rate)
        nanoseconds = -1
        if (rate <= 0) return
        if (count < 0) return
        if (rate == NS_PER_SECOND) then
            nanoseconds = count
        else
            ! Ohne Überlauf: modulo(count, rate) * 1e9 bleibt unter rate * 1e9.
            nanoseconds = count / rate * NS_PER_SECOND + modulo(count, rate) * NS_PER_SECOND / rate
        end if
        ! Den Ursprung legt genau ein Thread fest; wer mit einer früheren Lesung danach ankommt, bekommt 0 statt
        ! einer negativen Zahl (-1 hieße „keine Uhr“).
        !$omp critical (monotonic_origin)
        if (.not. started) then
            origin = nanoseconds
            started = .true.
        end if
        !$omp end critical (monotonic_origin)
        nanoseconds = max(nanoseconds - origin, 0_int64)
    end function monotonic_ns

end module monotonic_clock
