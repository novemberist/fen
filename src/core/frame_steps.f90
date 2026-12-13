! Planung der Schritte der Spiellogik je Durchgang unter redraw = on-demand (app/main.f90). Die Spiellogik läuft in
! festen Schritten von 1/60 s, nie schneller als die echte Zeit: Der Akkumulator zählt die vergangene Zeit, ein
! Durchgang läuft höchstens einen Schritt, und der Zeitrest bleibt stehen (er wird nicht nach jedem Schritt
! verworfen). Nur echter Rückstand über max_steps Schritte wird wie bisher begrenzt. Ein Ereignis, das die Schleife
! aus dem Ruhezustand weckt (der vorige Durchgang zeichnete nicht), zieht den nächsten Schritt vor, damit das Bild
! den neuen Stand zeigt; die geliehene Zeit steht als Vorschuss im Akkumulator, der nächste Schritt zahlt sie zurück.
! Ohne SDL, Grafik oder Skripte; mit vorgegebener Uhr prüfbar (test/frame_steps_check.f90).
module frame_steps
    use, intrinsic :: iso_fortran_env, only: real64
    implicit none
    private
    public :: step_plan, plan_on_demand

    ! Länge eines Schritts der Spiellogik (1/60 s, TICK in engine_world).
    real(real64), parameter :: STEP_SECONDS = 1.0_real64 / 60.0_real64
    ! Zwei Zeiten, die sich um weniger als diesen Anteil eines Schritts unterscheiden, gelten als gleich (Rundung).
    real(real64), parameter :: STEP_SNAP = 0.999_real64

    type :: step_plan
        ! Aufgelaufene Zeit seit dem vorigen Schritt; nach einem vorgezogenen Schritt kurz negativ (Vorschuss).
        real(real64) :: accumulator = 0.0_real64
        ! Ein Ereignis hat nach der Ruhe einen Schritt vorgezogen; bis zum nächsten regulären Schritt zeigt das Bild
        ! dessen Stand (blend 1, nicht 0).
        logical :: jumped = .false.
    end type
contains
    ! Ein Durchgang: dt ist die Zeit des Bildes, scale der Zeitfaktor, max_steps die Grenze des Rückstands
    ! (MAX_TICKS in main), rested sagt, ob der vorige Durchgang nichts zeichnete, event, ob ein SDL-Ereignis kam.
    ! Liefert die Zahl der Schritte (0 oder 1) und das Mischverhältnis des Bildes.
    subroutine plan_on_demand(plan, dt, scale, max_steps, rested, event, ticks, blend)
        type(step_plan), intent(inout) :: plan
        real(real64), intent(in) :: dt, scale
        integer, intent(in) :: max_steps
        logical, intent(in) :: rested, event
        integer, intent(out) :: ticks
        real(real64), intent(out) :: blend

        ticks = 0
        plan%accumulator = plan%accumulator + dt * scale
        ! Echte Überlast wie in den übrigen Modi: mehr als max_steps Schritte Rückstand werden verworfen.
        if (plan%accumulator > real(max_steps, real64) * STEP_SECONDS) then
            plan%accumulator = real(max_steps, real64) * STEP_SECONDS
        end if
        if (rested .and. event .and. plan%accumulator < STEP_SECONDS * STEP_SNAP) then
            plan%accumulator = plan%accumulator - STEP_SECONDS
            plan%jumped = .true.
            ticks = 1
        else if (plan%accumulator >= STEP_SECONDS * STEP_SNAP) then
            plan%accumulator = max(0.0_real64, plan%accumulator - STEP_SECONDS)
            plan%jumped = .false.
            ticks = 1
        end if
        if (plan%jumped) then
            blend = 1.0_real64
        else
            blend = min(1.0_real64, max(0.0_real64, plan%accumulator / STEP_SECONDS))
        end if
    end subroutine plan_on_demand
end module frame_steps
