! Skript-API der eigenen Fensterleiste (window-decoration = own): Ziehflächen und Rand für die
! Trefferabfrage (Zustand und Rückruf in src/core/window_frame.f90), Minimieren, Maximieren, Wiederherstellen und
! der Doppelklick auf eine Ziehfläche. Schließen ist engine.quit (wie das Schließen des Fensters). Alles gehört zum
! Fenster, nicht zur Welt: Weltleeren und F5 lassen es stehen.
module api_window_frame
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float
    use :: sdl3_video, only: sdl_get_window_flags, sdl_maximize_window, sdl_minimize_window, sdl_restore_window, &
        SDL_WINDOW_MAXIMIZED, SDL_WINDOW_MINIMIZED
    use :: engine_world, only: window_handle
    use :: window_frame, only: frame_add_drag_area, frame_clear_drag_areas, frame_requested, frame_set_border, &
        frame_take_double_click, frame_set_close_asks, frame_take_close
    implicit none
    private

    public :: api_window_own_frame, api_window_clear_drag_areas, api_window_add_drag_area, api_window_set_resize_border, &
        api_window_double_clicked, api_window_minimize, api_window_maximize, api_window_restore, api_window_maximized, &
        api_window_minimized, api_set_window_close_asks, api_window_close_requested

contains

    function api_window_own_frame() result(own)
        logical(c_bool) :: own

        own = logical(frame_requested(), c_bool)
    end function api_window_own_frame

    subroutine api_window_clear_drag_areas()
        call frame_clear_drag_areas()
    end subroutine api_window_clear_drag_areas

    function api_window_add_drag_area(x, y, width, height) result(ok)
        real(c_float), intent(in) :: x, y, width, height
        logical(c_bool) :: ok

        ok = logical(frame_add_drag_area(x, y, width, height), c_bool)
    end function api_window_add_drag_area

    subroutine api_window_set_resize_border(width)
        real(c_float), intent(in) :: width

        ! Was keine Zahl ist, bleibt ohne Wirkung.
        if (width == width) call frame_set_border(width)
    end subroutine api_window_set_resize_border

    function api_window_double_clicked() result(happened)
        logical(c_bool) :: happened

        happened = logical(frame_take_double_click(), c_bool)
    end function api_window_double_clicked

    ! Die drei Wünsche an das System warten nicht (kein SDL_SyncWindow): Ein Klick auf einen Knopf soll das Bild nicht
    ! anhalten; was gilt, melden window_maximized und window_minimized in einem der nächsten Bilder.
    function api_window_minimize() result(ok)
        logical(c_bool) :: ok

        ok = .false._c_bool
        if (c_associated(window_handle)) ok = sdl_minimize_window(window_handle)
    end function api_window_minimize

    function api_window_maximize() result(ok)
        logical(c_bool) :: ok

        ok = .false._c_bool
        if (c_associated(window_handle)) ok = sdl_maximize_window(window_handle)
    end function api_window_maximize

    function api_window_restore() result(ok)
        logical(c_bool) :: ok

        ok = .false._c_bool
        if (c_associated(window_handle)) ok = sdl_restore_window(window_handle)
    end function api_window_restore

    function api_window_maximized() result(on)
        logical(c_bool) :: on

        on = .false._c_bool
        if (c_associated(window_handle)) on = iand(sdl_get_window_flags(window_handle), SDL_WINDOW_MAXIMIZED) /= 0
    end function api_window_maximized

    function api_window_minimized() result(on)
        logical(c_bool) :: on

        on = .false._c_bool
        if (c_associated(window_handle)) on = iand(sdl_get_window_flags(window_handle), SDL_WINDOW_MINIMIZED) /= 0
    end function api_window_minimized

    ! Mit on wartet der Schließwunsch des Fensters auf das Skript (window_close_requested), statt zu beenden.
    subroutine api_set_window_close_asks(on)
        logical(c_bool), intent(in) :: on

        call frame_set_close_asks(logical(on))
    end subroutine api_set_window_close_asks

    function api_window_close_requested() result(wanted)
        logical(c_bool) :: wanted

        wanted = logical(frame_take_close(), c_bool)
    end function api_window_close_requested

end module api_window_frame
