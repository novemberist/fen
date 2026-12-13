! Area: core
! Modultest für frame_steps: die Schrittplanung unter redraw = on-demand.
! Vorgegebene Uhr statt echter Zeit: 144 Ereignisse je Sekunde über zwei Sekunden ergeben 120 ± 1 Schritte (nicht
! einen je Ereignis), nach einer Ruhephase zieht das erste Ereignis sofort einen Schritt vor, der Zeitrest wird nicht
! verworfen, und nur echter Rückstand über max_steps Schritte wird begrenzt.
program frame_steps_check
    use, intrinsic :: iso_fortran_env, only: real64
    use :: frame_steps
    implicit none

    real(real64), parameter :: TICK = 1.0_real64 / 60.0_real64
    real(real64), parameter :: EVENT_RATE = 144.0_real64
    integer, parameter :: MAX_STEPS = 5
    integer :: failures

    failures = 0

    call check_events_follow_time()
    call check_wake_step()
    call check_rest_kept()
    call check_overload_bounded()
    call check_time_scale()

    if (failures > 0) then
        print '(a, i0, a)', "frame_steps_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if
    print '(a)', "frame_steps_check: alle Prüfungen bestanden"

contains

    ! 288 Ereignisse in zwei Sekunden (144 je Sekunde): Die Schritte folgen der echten Zeit, jedes Ereignis gibt
    ! keinen eigenen Schritt. Vor der Behebung liefen 144 Schritte je Sekunde.
    subroutine check_events_follow_time()
        type(step_plan) :: plan
        real(real64) :: dt, blend
        integer :: i, ticks, steps
        steps = 0
        dt = 1.0_real64 / EVENT_RATE
        do i = 1, nint(2.0_real64 * EVENT_RATE)
            call plan_on_demand(plan, dt, 1.0_real64, MAX_STEPS, i == 1, .true., ticks, blend)
            steps = steps + ticks
        end do
        call check("144 Ereignisse je Sekunde über 2 s ergeben 120 ± 1 Schritte", abs(steps - 120) <= 1)
    end subroutine check_events_follow_time

    ! Nach der Ruhe löst das erste Ereignis sofort einen Schritt aus, und das Bild zeigt den neuen Stand (blend 1).
    subroutine check_wake_step()
        type(step_plan) :: plan
        real(real64) :: blend
        integer :: ticks
        call plan_on_demand(plan, 0.5_real64 * TICK, 1.0_real64, MAX_STEPS, .true., .true., ticks, blend)
        call check("nach der Ruhe sofort ein Schritt", ticks == 1)
        call check("das Bild zeigt dabei den neuen Stand", blend == 1.0_real64)
        ! Danach ist die Zeit geliehen: kein zweiter Schritt, bis der Vorschuss zurückgezahlt ist.
        call plan_on_demand(plan, 0.25_real64 * TICK, 1.0_real64, MAX_STEPS, .false., .true., ticks, blend)
        call check("kein zweiter Schritt auf Kredit", ticks == 0)
        call check("bis dahin steht das Bild auf dem neuen Stand", blend == 1.0_real64)
    end subroutine check_wake_step

    ! 144 Durchgänge je Sekunde ohne Ereignis: Der Rest von einem halben Schritt darf nicht verfallen (vorher 48
    ! statt 60 Schritte je Sekunde). Zwei Sekunden ergeben 120 Schritte.
    subroutine check_rest_kept()
        type(step_plan) :: plan
        real(real64) :: blend
        integer :: i, ticks, steps
        steps = 0
        do i = 1, nint(2.0_real64 * EVENT_RATE)
            call plan_on_demand(plan, 1.0_real64 / EVENT_RATE, 1.0_real64, MAX_STEPS, .false., .false., ticks, blend)
            steps = steps + ticks
        end do
        call check("144 Durchgänge je Sekunde ergeben 60 Schritte je Sekunde", steps == 120)
    end subroutine check_rest_kept

    ! Ein Durchgang von einer Viertelsekunde staut 15 Schritte auf; wie bisher bleiben höchstens max_steps übrig,
    ! und je Durchgang läuft höchstens einer.
    subroutine check_overload_bounded()
        type(step_plan) :: plan
        real(real64) :: blend
        integer :: i, ticks, steps
        call plan_on_demand(plan, 0.25_real64, 1.0_real64, MAX_STEPS, .false., .false., ticks, blend)
        call check("ein langer Durchgang läuft einen Schritt", ticks == 1)
        call check("der Rückstand bleibt auf max_steps Schritte begrenzt", plan%accumulator <= real(MAX_STEPS, real64) * TICK)
        steps = ticks
        do i = 1, 10
            call plan_on_demand(plan, 0.25_real64, 1.0_real64, MAX_STEPS, .false., .false., ticks, blend)
            call check("höchstens ein Schritt je Durchgang", ticks <= 1)
            steps = steps + ticks
        end do
        call check("lange Durchgänge holen nicht mehr als einen Schritt je Durchgang nach", steps == 11)
    end subroutine check_overload_bounded

    ! Der Zeitfaktor staucht die Zeit: Bei doppelter Geschwindigkeit und halben Abständen sind es doppelte Schritte.
    subroutine check_time_scale()
        type(step_plan) :: plan
        real(real64) :: blend
        integer :: i, ticks, steps
        steps = 0
        do i = 1, 120
            call plan_on_demand(plan, 0.5_real64 * TICK, 2.0_real64, MAX_STEPS, .false., .false., ticks, blend)
            steps = steps + ticks
        end do
        call check("Zeitfaktor 2 verdoppelt die Schritte", steps == 120)
    end subroutine check_time_scale

    subroutine check(name, condition)
        character(len=*), intent(in) :: name
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(a)', "FEHLER: " // name
        end if
    end subroutine check
end program frame_steps_check
