! Zeit zum Hinsehen: Zeitfaktor (Zeitlupe, Zeitraffer), die Pause der Entwicklung, Einzelschritt und die freie Kamera,
! die das Bild übernimmt, ohne die Kamera des Spiels anzufassen. Das Modul hält nur die Wünsche (Zustand in
! engine_world); umgesetzt werden sie in der Schleife des Hauptprogramms (app/main.f90, „Zeit zum Hinsehen“), die
! Tasten dazu und die Anzeige liegen in der Skriptschicht. Die Prozeduren api_<name> setzen
! api/script_api.txt um; sie dürfen keine Lua-Fehler auslösen.
!
! Zwei Pausen, nicht zu verwechseln: set_paused (api_view) ist die Pause eines Spiels: Körper und Abläufe stehen,
! das Skript läuft weiter und bedient sein Menü. pause_time hier hält alles an, auch das Skript; deshalb gibt es
! sie nur im Entwicklungsmodus, wo Tasten, Konsole und REPL wieder herausführen.
module api_time
    use, intrinsic :: iso_c_binding, only: c_bool, c_double, c_float, c_int, c_int64_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: sdl3_timer, only: sdl_get_ticks_ns
    use :: monotonic_clock, only: monotonic_ns
    use :: engine_world, only: camera, free_camera_on, free_view, previous_camera, time_paused, time_scale, time_steps, &
        time_tools
    use :: redraw, only: redraw_active, redraw_drawn, redraw_keep, redraw_request, redraw_wake_in
    use :: renderer, only: camera_view
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: api_set_time_scale, api_time_scale, api_pause_time, api_resume_time, api_time_paused, api_step_once, &
        api_set_free_camera, api_remove_free_camera, api_free_camera_active
    public :: api_request_redraw, api_wake_in, api_keep_awake, api_drawn_frames, api_redraw_on_demand
    public :: api_monotonic_ns
    public :: time_view_begin, time_view_end, TIME_SCALE_MIN, TIME_SCALE_MAX

    ! Grenzen des Faktors: Darunter sähe man minutenlang nichts, darüber kommt die Spiellogik nicht mehr nach.
    real(c_float), parameter :: TIME_SCALE_MIN = 1.0_c_float / 256.0_c_float, TIME_SCALE_MAX = 16.0_c_float
    ! Höchstens so viele Einzelschritte auf Vorrat.
    integer, parameter :: MAX_STEPS = 100000

    ! Die Kamera des Spiels, während das Bild aus der freien entsteht.
    type(camera_view) :: kept_camera, kept_previous
    logical :: told_release = .false.

contains

    ! Zeichnen nur bei Änderung: Wünsche der Skripte an das Hauptprogramm.
    subroutine api_request_redraw()
        call redraw_request()
    end subroutine api_request_redraw

    subroutine api_wake_in(seconds)
        real(c_float), intent(in) :: seconds

        call redraw_wake_in(real(seconds, c_double), int(sdl_get_ticks_ns(), int64))
    end subroutine api_wake_in

    subroutine api_keep_awake(on)
        logical(c_bool), intent(in) :: on

        call redraw_keep(logical(on))
    end subroutine api_keep_awake

    ! Echte Zeit zum Messen und für Fristen (src/core/monotonic_clock.f90), nicht für Spielzustand.
    function api_monotonic_ns() result(nanoseconds)
        integer(c_int64_t) :: nanoseconds

        nanoseconds = int(monotonic_ns(), c_int64_t)
    end function api_monotonic_ns

    function api_drawn_frames() result(count)
        integer(c_int) :: count

        count = int(min(redraw_drawn(), int(huge(0_c_int), int64)), c_int)
    end function api_drawn_frames

    function api_redraw_on_demand() result(on)
        logical(c_bool) :: on

        on = redraw_active()
    end function api_redraw_on_demand

    ! Faktor auf die Zeit: 1 wie immer, 0.1 Zehntelzeit, 4 vierfach. 0 oder weniger hält an wie pause_time; der
    ! Faktor bleibt dann, wie er war.
    subroutine api_set_time_scale(scale)
        real(c_float), intent(in) :: scale

        if (scale /= scale) return
        if (scale <= 0.0_c_float) then
            call api_pause_time()
        else
            time_scale = min(max(scale, TIME_SCALE_MIN), TIME_SCALE_MAX)
        end if
    end subroutine api_set_time_scale

    function api_time_scale() result(scale)
        real(c_float) :: scale

        scale = time_scale
    end function api_time_scale

    ! Hält die Zeit an: keine Schritte der Spiellogik, kein Skript, nichts, was mit der Zeit des Bildes läuft, kein
    ! Ton. Das Bild entsteht weiter (freie Kamera, Konsole).
    subroutine api_pause_time()
        if (.not. allowed("pause-time")) return
        time_paused = .true.
    end subroutine api_pause_time

    ! Lässt die Zeit weiterlaufen; offene Einzelschritte verfallen.
    subroutine api_resume_time()
        time_paused = .false.
        time_steps = 0
    end subroutine api_resume_time

    function api_time_paused() result(flag)
        logical(c_bool) :: flag

        flag = time_paused
    end function api_time_paused

    ! Geht in der Pause count Schritte der Spiellogik, je Bild einen, und hält danach wieder; läuft die Zeit, hält
    ! der Aufruf sie zuerst an.
    subroutine api_step_once(count)
        integer(c_int), intent(in) :: count

        if (.not. allowed("step-once")) return
        time_paused = .true.
        if (max(int(count), 0) > MAX_STEPS - time_steps) &
            call limit_miss("Einzelschritte auf Vorrat", max(int(count), 0) - (MAX_STEPS - time_steps), MAX_STEPS)
        time_steps = min(time_steps + max(int(count), 0), MAX_STEPS)
    end subroutine api_step_once

    ! Die freie Kamera übernimmt das Bild: Standort und Blickziel. Die Kamera des Spiels (set_camera, camera_values)
    ! bleibt, wie das Spiel sie gesetzt hat.
    subroutine api_set_free_camera(eye_x, eye_y, eye_z, target_x, target_y, target_z)
        real(c_float), intent(in) :: eye_x, eye_y, eye_z, target_x, target_y, target_z

        if (.not. allowed("set-free-camera")) return
        free_view = [eye_x, eye_y, eye_z, target_x, target_y, target_z]
        free_camera_on = .true.
    end subroutine api_set_free_camera

    subroutine api_remove_free_camera()
        free_camera_on = .false.
    end subroutine api_remove_free_camera

    function api_free_camera_active() result(flag)
        logical(c_bool) :: flag

        flag = free_camera_on
    end function api_free_camera_active

    ! Vor dem Zusammenstellen des Bildes: Mit freier Kamera steht sie für dieses Bild an der Stelle der Kamera des
    ! Spiels (ohne Mischen: Stand vor dem Schritt und danach sind derselbe). time_view_end stellt die des Spiels
    ! wieder her, Bit für Bit.
    subroutine time_view_begin()
        if (.not. free_camera_on) return
        kept_camera = camera
        kept_previous = previous_camera
        camera%eye = free_view(1:3)
        camera%target = free_view(4:6)
        ! Die freie Kamera steht aufrecht, auch wenn das Spiel seine neigt (set_camera_roll).
        camera%roll = 0.0_c_float
        previous_camera = camera
    end subroutine time_view_begin

    subroutine time_view_end()
        if (.not. free_camera_on) return
        camera = kept_camera
        previous_camera = kept_previous
    end subroutine time_view_end

    ! Pause, Einzelschritt und freie Kamera gibt es nur im Entwicklungsmodus; sonst eine Zeile, einmal.
    function allowed(name) result(flag)
        character(len=*), intent(in) :: name
        logical :: flag

        flag = time_tools
        if (flag .or. told_release) return
        told_release = .true.
        print '(2a)', name, ": Pause, Einzelschritt und freie Kamera gibt es nur im Entwicklungsmodus (ohne --release)."
    end function allowed

end module api_time
