! Skript-API: der Mauszeiger. Ein Spiel kann den Zeiger des Systems durch ein eigenes Bild ersetzen, ihn ausblenden
! und zum Zeiger des Systems zurückkehren. Der eigene Zeiger ist ein Zeiger des Systems (SDL_CreateColorCursor),
! kein Bild der Engine: Er folgt der Maus ohne Verzögerung, gleich wie schnell die Bilder entstehen, liegt aber
! nicht im Bild (ein Bildschirmfoto zeigt ihn nicht).
!
! Aus dem Bild wird der verlangte Ausschnitt in den Hauptspeicher kopiert (cursor_source) und von dort in der
! Größe des Fensters gerechnet (image_scale). Die Größe ist die Höhe des Zeigers, in Einheiten der Zeichenfläche
! (720 hoch, wächst mit dem Fenster wie Menüs und Anzeigen) oder in Bildpunkten des Fensters; ändert das Fenster
! seine Höhe, baut follow_cursor den Zeiger neu.
!
! Der Zeiger gehört zum Fenster, nicht zur Welt: world_clear lässt ihn stehen, wie Belegungen und Einstellungen.
! Ohne Fenster (--headless) prüft set_cursor Datei, Ausschnitt und Spitze wie sonst und merkt sich alles, legt aber
! nichts bei SDL an.
module api_cursor
    use, intrinsic :: iso_c_binding, only: c_associated, c_bool, c_float, c_int, c_int8_t, c_loc, c_null_ptr, c_ptr
    use :: sdl3_error, only: sdl_get_error
    use :: sdl3_mouse, only: sdl_create_color_cursor, sdl_destroy_cursor, sdl_get_default_cursor, sdl_hide_cursor, &
        sdl_set_cursor, sdl_show_cursor
    use :: sdl3_mouse, only: sdl_create_system_cursor, SDL_SYSTEM_CURSOR_TEXT, SDL_SYSTEM_CURSOR_POINTER, &
        SDL_SYSTEM_CURSOR_EW_RESIZE, SDL_SYSTEM_CURSOR_NS_RESIZE, SDL_SYSTEM_CURSOR_NWSE_RESIZE, &
        SDL_SYSTEM_CURSOR_NESW_RESIZE, SDL_SYSTEM_CURSOR_MOVE
    use :: sdl3_pixels, only: SDL_PIXELFORMAT_ABGR8888
    use :: sdl3_surface, only: sdl_create_surface_from, sdl_destroy_surface
    use :: engine_world, only: cursor_custom, cursor_hot, cursor_in_pixels, cursor_shown, cursor_size, cursor_source, &
        window_handle, window_pixels
    use :: images, only: CHANNELS, decoded_image, decode_file
    use :: image_scale, only: scale_image, scale_point
    use :: project, only: asset_path
    use :: text_overlay, only: CANVAS_HEIGHT
    implicit none
    private

    public :: api_set_cursor, api_reset_cursor, api_set_cursor_visible, api_cursor_visible, api_cursor_custom, &
        api_cursor_height, follow_cursor, close_cursor
    public :: follow_ui_cursor

    ! Größte Höhe und Breite eines Zeigers in Bildpunkten: Darüber lehnen Fenstersysteme ihn ab oder zeichnen ihn
    ! selbst langsam.
    integer, parameter :: LARGEST = 256

    ! Was gerade bei SDL liegt: Zeiger, seine Oberfläche und deren Bildpunkte. Die Oberfläche zeigt in pixels, und
    ! manche Fenstersysteme lesen sie erst später: Alle drei leben deshalb, bis der Zeiger ersetzt ist.
    type(c_ptr) :: handle = c_null_ptr
    type(c_ptr) :: surface = c_null_ptr
    integer(c_int8_t), allocatable, target :: pixels(:, :, :)
    integer :: built_height = 0
    type(c_ptr) :: ui_cursors(7) = c_null_ptr
    logical :: ui_tried(7) = .false.
    integer :: ui_shape = 0

contains

    ! Systemformen nur auf Wunsch der neuen Oberfläche. Ein eigenes Bild des Spiels hat Vorrang.
    subroutine follow_ui_cursor(shape)
        integer, intent(in) :: shape
        integer(c_int), parameter :: forms(7) = [SDL_SYSTEM_CURSOR_TEXT, SDL_SYSTEM_CURSOR_POINTER, &
            SDL_SYSTEM_CURSOR_EW_RESIZE, SDL_SYSTEM_CURSOR_NS_RESIZE, SDL_SYSTEM_CURSOR_NWSE_RESIZE, &
            SDL_SYSTEM_CURSOR_NESW_RESIZE, SDL_SYSTEM_CURSOR_MOVE]
        type(c_ptr) :: next
        if (cursor_custom .or. .not. c_associated(window_handle)) return
        if (shape < 0 .or. shape > 7 .or. shape == ui_shape) return
        next = sdl_get_default_cursor()
        if (shape > 0) then
            if (.not. ui_tried(shape)) then
                ui_cursors(shape) = sdl_create_system_cursor(forms(shape))
                ui_tried(shape) = .true.
            end if
            if (c_associated(ui_cursors(shape))) next = ui_cursors(shape)
        end if
        if (sdl_set_cursor(next)) ui_shape = shape
    end subroutine

    ! Macht den Ausschnitt (x, y, width, height in Bildpunkten des Bilds; width oder height 0: bis zum Rand) der
    ! Bilddatei zum Mauszeiger. hot_x, hot_y ist die Spitze, gezählt ab der linken oberen Ecke des Ausschnitts.
    ! size ist die Höhe des Zeigers: in Einheiten der Zeichenfläche oder, mit in_pixels, in Bildpunkten des
    ! Fensters; 0 heißt: so viele Bildpunkte des Fensters, wie der Ausschnitt hoch ist. Liefert, ob es gelang; sonst
    ! bleibt der bisherige Zeiger.
    function api_set_cursor(path, x, y, width, height, hot_x, hot_y, size, in_pixels) result(ok)
        character(len=*), intent(in) :: path
        integer(c_int), intent(in) :: x, y, width, height, hot_x, hot_y
        real(c_float), intent(in) :: size
        logical(c_bool), intent(in) :: in_pixels
        logical(c_bool) :: ok

        type(decoded_image) :: picture
        integer(c_int8_t), allocatable :: region(:, :, :)
        integer :: region_width, region_height, row, column

        ok = .false.
        if (len_trim(path) == 0) then
            print '(a)', "set_cursor: kein Bild genannt"
            return
        end if
        picture = decode_file(asset_path(path))
        if (.not. picture%valid()) return
        ! Erst jede Zahl einzeln gegen das Bild, dann die Summen: So läuft keine über.
        region_width = -1
        region_height = -1
        if (x >= 0 .and. y >= 0 .and. x < picture%width .and. y < picture%height .and. width >= 0 .and. height >= 0 &
            .and. width <= picture%width .and. height <= picture%height) then
            region_width = merge(picture%width - int(x), int(width), width == 0)
            region_height = merge(picture%height - int(y), int(height), height == 0)
            if (int(x) + region_width > picture%width .or. int(y) + region_height > picture%height) region_width = -1
        end if
        if (region_width < 1 .or. region_height < 1) then
            print '(3a)', "set_cursor: Ausschnitt außerhalb des Bilds (", path, ")"
            call picture%release()
            return
        end if
        if (hot_x < 0 .or. hot_y < 0 .or. hot_x >= region_width .or. hot_y >= region_height) then
            print '(3a)', "set_cursor: Spitze außerhalb des Ausschnitts (", path, ")"
            call picture%release()
            return
        end if
        if (.not. size >= 0.0_c_float .or. size > 100000.0_c_float) then
            print '(3a)', "set_cursor: unbrauchbare Größe (", path, ")"
            call picture%release()
            return
        end if
        allocate (region(CHANNELS, region_width, region_height))
        do row = 1, region_height
            do column = 1, region_width
                region(:, column, row) = picture%rows(CHANNELS * (int(x) + column - 1) + 1:CHANNELS * (int(x) + column), &
                                                      int(y) + row)
            end do
        end do
        call picture%release()

        if (c_associated(window_handle)) then
            if (.not. build(region, [int(hot_x), int(hot_y)], real(size, c_float), logical(in_pixels))) return
        end if
        call move_alloc(region, cursor_source)
        cursor_hot = [int(hot_x), int(hot_y)]
        cursor_size = size
        cursor_in_pixels = logical(in_pixels)
        cursor_custom = .true.
        ui_shape = -1
        ok = .true.
    end function api_set_cursor

    ! Zurück zum Zeiger des Systems. Ob er zu sehen ist, bleibt, wie es war.
    subroutine api_reset_cursor()
        if (c_associated(window_handle) .and. (c_associated(handle) .or. ui_shape /= 0)) then
            if (.not. sdl_set_cursor(sdl_get_default_cursor())) print '(2a)', "SDL_SetCursor: ", sdl_get_error()
        end if
        call discard()
        if (allocated(cursor_source)) deallocate (cursor_source)
        cursor_custom = .false.
        ui_shape = 0
    end subroutine api_reset_cursor

    ! Blendet den Zeiger aus oder ein, den eigenen wie den des Systems. Die Maus bleibt frei und meldet weiter
    ! ihren Ort (anders als set_mouse_captured).
    subroutine api_set_cursor_visible(visible)
        logical(c_bool), intent(in) :: visible

        logical(c_bool) :: done

        cursor_shown = logical(visible)
        if (.not. c_associated(window_handle)) return
        if (cursor_shown) then
            done = sdl_show_cursor()
        else
            done = sdl_hide_cursor()
        end if
        if (.not. done) print '(2a)', "Mauszeiger ein- oder ausblenden: ", sdl_get_error()
    end subroutine api_set_cursor_visible

    function api_cursor_visible() result(visible)
        logical(c_bool) :: visible

        visible = cursor_shown
    end function api_cursor_visible

    function api_cursor_custom() result(custom)
        logical(c_bool) :: custom

        custom = cursor_custom
    end function api_cursor_custom

    ! Höhe des eigenen Zeigers in Bildpunkten des Fensters, so wie er bei dieser Fenstergröße entsteht; 0 ohne
    ! eigenen Zeiger.
    function api_cursor_height() result(height)
        integer(c_int) :: height

        height = 0
        if (cursor_custom .and. allocated(cursor_source)) then
            height = int(pixel_height(size(cursor_source, 3), cursor_size, cursor_in_pixels), c_int)
        end if
    end function api_cursor_height

    ! Je Schritt nach dem Lesen der Fenstergröße: Hat sich die Höhe geändert, die der Zeiger haben soll, entsteht
    ! er neu. Gelingt das nicht, bleibt der alte.
    subroutine follow_cursor()
        if (.not. cursor_custom .or. .not. allocated(cursor_source) .or. .not. c_associated(window_handle)) return
        if (pixel_height(size(cursor_source, 3), cursor_size, cursor_in_pixels) == built_height) return
        if (.not. build(cursor_source, cursor_hot, cursor_size, cursor_in_pixels)) then
            ! Nicht in jedem Schritt wieder versuchen.
            built_height = pixel_height(size(cursor_source, 3), cursor_size, cursor_in_pixels)
        end if
    end subroutine follow_cursor

    ! Am Ende des Programms, vor dem Schließen des Fensters.
    subroutine close_cursor()
        integer :: i
        call api_reset_cursor()
        if (c_associated(window_handle)) then
            if (any(ui_tried)) then
                if (.not. sdl_set_cursor(sdl_get_default_cursor())) print '(2a)', "SDL_SetCursor: ", sdl_get_error()
            end if
        end if
        do i = 1, size(ui_cursors)
            if (c_associated(ui_cursors(i))) call sdl_destroy_cursor(ui_cursors(i))
        end do
        ui_cursors = c_null_ptr
        ui_tried = .false.
    end subroutine close_cursor

    ! Höhe in Bildpunkten des Fensters für einen Ausschnitt dieser Höhe und die verlangte Größe.
    function pixel_height(source_height, wanted, in_pixels) result(height)
        integer, intent(in) :: source_height
        real(c_float), intent(in) :: wanted
        logical, intent(in) :: in_pixels
        integer :: height

        if (wanted <= 0.0_c_float) then
            height = source_height
        else if (in_pixels) then
            height = nint(min(wanted, real(LARGEST, c_float)))
        else
            height = nint(min(wanted * window_pixels / CANVAS_HEIGHT, real(LARGEST, c_float)))
        end if
        height = min(max(height, 1), LARGEST)
    end function pixel_height

    ! Rechnet region auf die Größe des Fensters, legt daraus einen Zeiger an und setzt ihn; erst danach geht der
    ! bisherige. Bei einem Fehler bleibt alles, wie es war.
    function build(region, hot, wanted, in_pixels) result(ok)
        integer(c_int8_t), intent(in) :: region(:, :, :)
        integer, intent(in) :: hot(2)
        real(c_float), intent(in) :: wanted
        logical, intent(in) :: in_pixels
        logical :: ok

        integer(c_int8_t), allocatable, target :: fresh(:, :, :)
        type(c_ptr) :: fresh_surface, fresh_handle
        integer :: height, width

        ok = .false.
        height = pixel_height(size(region, 3), wanted, in_pixels)
        ! Die Breite folgt dem Seitenverhältnis des Ausschnitts.
        width = nint(real(height) * real(size(region, 2)) / real(size(region, 3)))
        width = min(max(width, 1), LARGEST)
        allocate (fresh(CHANNELS, width, height))
        call scale_image(region, fresh)
        fresh_surface = sdl_create_surface_from(int(width, c_int), int(height, c_int), int(SDL_PIXELFORMAT_ABGR8888, c_int), &
                                                c_loc(fresh), int(CHANNELS * width, c_int))
        if (.not. c_associated(fresh_surface)) then
            print '(2a)', "SDL_CreateSurfaceFrom: ", sdl_get_error()
            return
        end if
        fresh_handle = sdl_create_color_cursor(fresh_surface, int(scale_point(hot(1), size(region, 2), width), c_int), &
                                               int(scale_point(hot(2), size(region, 3), height), c_int))
        if (.not. c_associated(fresh_handle)) then
            print '(2a)', "SDL_CreateColorCursor: ", sdl_get_error()
            call sdl_destroy_surface(fresh_surface)
            return
        end if
        if (.not. sdl_set_cursor(fresh_handle)) then
            print '(2a)', "SDL_SetCursor: ", sdl_get_error()
            call sdl_destroy_cursor(fresh_handle)
            call sdl_destroy_surface(fresh_surface)
            return
        end if
        call discard()
        handle = fresh_handle
        surface = fresh_surface
        call move_alloc(fresh, pixels)
        built_height = height
        ok = .true.
    end function build

    ! Gibt den Zeiger bei SDL, seine Oberfläche und deren Bildpunkte frei. Vorher muss ein anderer Zeiger gesetzt
    ! sein.
    subroutine discard()
        if (c_associated(handle)) call sdl_destroy_cursor(handle)
        if (c_associated(surface)) call sdl_destroy_surface(surface)
        handle = c_null_ptr
        surface = c_null_ptr
        if (allocated(pixels)) deallocate (pixels)
        built_height = 0
    end subroutine discard
end module api_cursor
