! Wünsche an das Zeichnen im Ruhezustand: Mit redraw = on-demand
! zeichnet das Hauptprogramm nur, wenn sich etwas geändert hat. Was die Engine selbst bemerkt (Ereignisse, die
! Zeichenliste der Oberfläche, Lage der Entities, Kamera, Kanal), kennt dieses Modul nicht; es hält nur, was Skripte
! sagen: ein Bild jetzt (request_redraw), ein Bild nach so vielen Sekunden der Wanduhr (wake_in), ein Bild in jedem
! Durchgang (keep_awake), und zählt die gezeichneten Bilder. Ohne Grafik und ohne Engine-Zustand, deshalb allein
! prüfbar (test/redraw_check.f90).
module redraw
    use, intrinsic :: iso_c_binding, only: c_double
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: redraw_request, redraw_wake_in, redraw_keep, redraw_kept, redraw_take, redraw_pending, redraw_count_drawn, &
              redraw_drawn, redraw_reset, redraw_until, redraw_set_active, redraw_active
    public :: WAKE_FAR

    ! Kein Weckzeitpunkt (Nanosekunden der Wanduhr).
    integer(int64), parameter :: WAKE_FAR = huge(0_int64)
    ! Längste Zeit, die wake_in annimmt: eine Stunde (länger meint wohl einen Fehler; das Skript ruft es neu).
    real(c_double), parameter :: WAKE_LONGEST = 3600.0_c_double

    logical :: wanted = .false., kept = .false., active = .false.
    integer(int64) :: deadline = WAKE_FAR
    integer(int64) :: drawn = 0_int64

contains

    ! Ein Bild beim nächsten Durchgang.
    subroutine redraw_request()
        wanted = .true.
    end subroutine redraw_request

    ! Ein Bild, sobald seconds Sekunden der Wanduhr vergangen sind (now: Nanosekunden der Wanduhr jetzt). Mehrere Rufe
    ! gelten zusammen: Es gilt der früheste Zeitpunkt. Eine Zahl, die keine ist, oder eine negative zählt als sofort.
    subroutine redraw_wake_in(seconds, now)
        real(c_double), intent(in) :: seconds
        integer(int64), intent(in) :: now

        real(c_double) :: wait
        integer(int64) :: at

        if (seconds /= seconds) then
            wait = 0.0_c_double
        else
            wait = min(max(seconds, 0.0_c_double), WAKE_LONGEST)
        end if
        at = now + int(wait * 1.0e9_c_double, int64)
        deadline = min(deadline, at)
    end subroutine redraw_wake_in

    ! Ein Bild in jedem Durchgang, bis das Skript es zurücknimmt (laufende Anzeige, die die Engine nicht von selbst
    ! bemerkt).
    subroutine redraw_keep(on)
        logical, intent(in) :: on

        kept = on
    end subroutine redraw_keep

    function redraw_kept() result(on)
        logical :: on

        on = kept
    end function redraw_kept

    ! Ob ein Wunsch vorliegt (ein Ruf von request_redraw, ein erreichter Weckzeitpunkt oder keep_awake), und nimmt
    ! die einmaligen zurück. Der Weckzeitpunkt bleibt, bis er erreicht ist; danach ist er verbraucht.
    function redraw_take(now) result(due)
        integer(int64), intent(in) :: now
        logical :: due

        due = wanted .or. kept
        wanted = .false.
        if (deadline <= now) then
            due = .true.
            deadline = WAKE_FAR
        end if
    end function redraw_take

    ! Ob ein einmaliger Wunsch aussteht, ohne ihn zu verbrauchen.
    function redraw_pending(now) result(yes)
        integer(int64), intent(in) :: now
        logical :: yes

        yes = wanted .or. kept .or. deadline <= now
    end function redraw_pending

    ! Wie lange noch (Nanosekunden) bis zum nächsten Weckzeitpunkt; WAKE_FAR, wenn keiner gesetzt ist.
    function redraw_until(now) result(wait)
        integer(int64), intent(in) :: now
        integer(int64) :: wait

        wait = WAKE_FAR
        if (deadline /= WAKE_FAR) wait = max(deadline - now, 0_int64)
    end function redraw_until

    subroutine redraw_count_drawn()
        drawn = drawn + 1_int64
    end subroutine redraw_count_drawn

    ! Wie viele Bilder seit dem Start wirklich gezeichnet wurden.
    function redraw_drawn() result(count)
        integer(int64) :: count

        count = drawn
    end function redraw_drawn

    ! Ob das Hauptprogramm im Ruhezustand wartet (redraw = on-demand gilt für diesen Lauf); es setzt es nach dem Start.
    subroutine redraw_set_active(on)
        logical, intent(in) :: on

        active = on
    end subroutine redraw_set_active

    function redraw_active() result(on)
        logical :: on

        on = active
    end function redraw_active

    ! Alles zurück (für Prüfungen).
    subroutine redraw_reset()
        wanted = .false.
        kept = .false.
        deadline = WAKE_FAR
        drawn = 0_int64
        active = .false.
    end subroutine redraw_reset

end module redraw
