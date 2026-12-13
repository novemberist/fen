! Wind: eine Grundströmung über dem Boden und Böen, die mit ihr wandern. Reine Rechnung; die Engine reicht den
! Stand an alles weiter, was sich im Wind bewegt (Wolken, Bewuchs, Partikel), und Skripte fragen ihn mit wind_at ab.
! Dieselbe Formel für die Böen steht in shaders/mesh.vert (gust), wo sich Halme nach ihr neigen; beide müssen
! zusammenpassen.
module wind
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: wind_state, wind_at, gust, advance, aim

    ! In dieser Zeit (Sekunden) hat der Wind rund zwei Drittel des Wegs zu einer neuen Einstellung hinter sich.
    real(c_float), parameter :: EASE = 2.5_c_float

    type :: wind_state
        ! Grundströmung entlang x und z in Einheiten pro Sekunde.
        real(c_float) :: flow(2) = [3.0_c_float, 1.0_c_float]
        ! Böen von 0 (gleichmäßig) bis 1: Um diesen Anteil schwankt die Stärke um die Grundströmung.
        real(c_float) :: gusts = 0.5_c_float
        ! Wohin Grundströmung und Böen unterwegs sind: Eine neue Einstellung gilt nicht schlagartig, der Wind
        ! frischt über einige Sekunden auf oder flaut ab (advance). started: Es ist schon Zeit vergangen; davor
        ! gilt eine Einstellung sofort.
        real(c_float) :: wanted_flow(2) = [3.0_c_float, 1.0_c_float]
        real(c_float) :: wanted_gusts = 0.5_c_float
        logical :: started = .false.
        ! Weg, den die Böen mit dem Wind schon gezogen sind, und Stand des Zitterns einzelner Halme. Beides wird
        ! aufsummiert statt aus der Zeit gerechnet: So springt nichts, wenn der Wind sich ändert.
        real(c_float) :: travel = 0.0_c_float
        real(c_float) :: flutter = 0.0_c_float
    end type wind_state

contains

    ! Wie stark der Wind am Ort (x, z) gerade von der Grundströmung abweicht, von -1 bis 1: drei Wellen
    ! verschiedener Länge, die mit dem Wind über das Land ziehen, die kürzeren leicht schräg dazu.
    pure function gust(state, x, z) result(swell)
        type(wind_state), intent(in) :: state
        real(c_float), intent(in) :: x, z
        real(c_float) :: swell

        real(c_float) :: speed, along(2), run, across

        speed = norm2(state%flow)
        swell = 0.0_c_float
        if (speed < 1.0e-4_c_float) return
        along = state%flow / speed
        ! Weg entlang des Winds, vom Wind mitgenommen, und quer dazu.
        run = along(1) * x + along(2) * z - state%travel
        across = along(1) * z - along(2) * x
        swell = 0.5_c_float * sin(0.045_c_float * run) &
                + 0.3_c_float * sin(0.13_c_float * run + 0.05_c_float * across + 1.7_c_float) &
                + 0.2_c_float * sin(0.37_c_float * run - 0.11_c_float * across + 4.1_c_float)
    end function gust

    ! Stellt den Wind ein: Grundströmung und Böen von 0 bis 1. Läuft die Zeit schon, nähert er sich dem an.
    pure subroutine aim(state, flow, gusts)
        type(wind_state), intent(inout) :: state
        real(c_float), intent(in) :: flow(2), gusts

        state%wanted_flow = flow
        state%wanted_gusts = min(max(gusts, 0.0_c_float), 1.0_c_float)
        if (state%started) return
        state%flow = state%wanted_flow
        state%gusts = state%wanted_gusts
    end subroutine aim

    ! Lässt dt Sekunden vergehen: Der Wind nähert sich seiner Einstellung, die Böen ziehen weiter.
    pure subroutine advance(state, dt)
        type(wind_state), intent(inout) :: state
        real(c_float), intent(in) :: dt

        real(c_float) :: share, speed

        state%started = .true.
        share = 1.0_c_float - exp(-dt / EASE)
        state%flow = state%flow + (state%wanted_flow - state%flow) * share
        state%gusts = state%gusts + (state%wanted_gusts - state%gusts) * share
        speed = norm2(state%flow)
        ! Auf lange Sicht klein gehalten, damit die Wellen im Shader genau bleiben; die Längen sind so gewählt,
        ! dass dabei nichts springt, was auffiele (ein Sprung alle paar Stunden).
        state%travel = modulo(state%travel + speed * dt, 65536.0_c_float)
        state%flutter = modulo(state%flutter + (2.5_c_float + 0.25_c_float * speed) * dt, 6283.1853_c_float)
    end subroutine advance

    ! Der Wind am Ort position als Geschwindigkeit (die Höhe spielt keine Rolle; er weht waagerecht).
    pure function wind_at(state, position) result(velocity)
        type(wind_state), intent(in) :: state
        real(c_float), intent(in) :: position(3)
        real(c_float) :: velocity(3)

        real(c_float) :: strength

        strength = 1.0_c_float + state%gusts * gust(state, position(1), position(3))
        velocity = [state%flow(1) * strength, 0.0_c_float, state%flow(2) * strength]
    end function wind_at

end module wind
