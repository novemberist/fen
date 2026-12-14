! Eigene Fensterleiste (window-decoration = own in project.game): Das Fenster hat keinen Rahmen des
! Systems (SDL_WINDOW_BORDERLESS); Verschieben und Größenänderung erledigt der Fenstermanager über die Trefferzonen,
! die SDL bei jedem Druck der linken Taste und bei Bewegung (Form des Mauszeigers) mit frame_hit_test abfragt.
!
! Der Zustand gilt je Fenster (Platz 0 ist das Hauptfenster, 1 bis FRAME_MAX_SLOT sind weitere Fenster). Jedes Fenster hat eigene Ziehflächen, einen eigenen
! Rand, eigene Größe und Skalierung und einen eigenen Doppelklickzustand. Der Rückruf bekommt den Fensterzeiger als
! Daten (SDL_SetWindowHitTest) und findet darüber seinen Platz (frame_bind); ohne Bindung gilt Platz 0, damit ein
! Aufruf ohne Fenster wie bisher wirkt.
!
! Zonen: Ziehflächen sind Rechtecke in dp (das Skript setzt sie, etwa die Titelleiste ohne ihre Knöpfe), dazu ein
! Rand für die Größenänderung (Vorgabe 6 dp; die Ecken nehmen auf jeder Seite das Doppelte, damit sie leicht zu
! treffen sind). Der Rand hat Vorrang vor den Ziehflächen; maximiert gibt es keinen Rand, im Vollbild keine Zone.
!
! Der Rückruf läuft innerhalb von SDL_PollEvent (Wayland, X11: im Hauptthread beim Abholen der Ereignisse; unter
! Windows aus der Fensterprozedur). Er liest deshalb nur Werte, die vorher gesetzt sind (feste Felder hier), legt
! nichts an, ruft kein Lua und kein SDL.
!
! Doppelklick: Unter Wayland ruft SDL den Rückruf nur bei
! Bewegung und merkt sich das Ergebnis; beim Druck nimmt Wayland_ProcessHitTest dieses gemerkte Ergebnis, beginnt das
! Verschieben und schluckt Druck und Loslassen. Ein Druck auf eine Ziehfläche zeigt sich der App nur so: Der Zeiger
! verlässt das Fenster über einer Ziehfläche (der Compositor übernimmt ihn) und betritt es erst beim Loslassen wieder.
! Ein Doppelklick sind zwei Drücke, die beide als Klick gelten (kein Zug), der zweite binnen DOUBLE_CLICK_MS nach dem
! Loslassen des ersten und höchstens DOUBLE_CLICK_POINTS daneben:
! - Klick über den Compositor: Verlassen über einer Ziehfläche, Betreten ohne andere Fensterlage, und die erste
!   Bewegung danach (oder CONFIRM_MS ohne Bewegung) höchstens DOUBLE_CLICK_POINTS vom Ort des Verlassens. Sonst war
!   es ein Zug, und der ganze Klickzustand fällt weg. Ab dem Verlassen bis zur Bestätigung und danach
!   DOUBLE_CLICK_MS lang ruhen die Ziehflächen im Rückruf (NORMAL, drag_paused), damit der nächste Druck als
!   gewöhnlicher Druck bei der App ankommt.
! - Klick, den die App sieht (Druck und Loslassen auf der ruhenden Ziehfläche am selben Ort).
! Ist ein Druck der zweite (sichtbar: sofort; über den Compositor: erst bei seiner Bestätigung als Klick), zählt der
! Doppelklick (window-double-clicked?). Grenze: SDL fragt den Rückruf erst bei der nächsten Bewegung neu; steht der
! Zeiger nach Ablauf der Zeit still, gilt bis zur nächsten Bewegung noch NORMAL (ein Druck dort verschiebt nicht).
module window_frame
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_int, c_int64_t, c_null_ptr, c_ptr
    use :: sdl3_rect, only: sdl_point
    use :: sdl3_video, only: SDL_HITTEST_NORMAL, SDL_HITTEST_DRAGGABLE, SDL_HITTEST_RESIZE_TOPLEFT, &
        SDL_HITTEST_RESIZE_TOP, SDL_HITTEST_RESIZE_TOPRIGHT, SDL_HITTEST_RESIZE_RIGHT, SDL_HITTEST_RESIZE_BOTTOMRIGHT, &
        SDL_HITTEST_RESIZE_BOTTOM, SDL_HITTEST_RESIZE_BOTTOMLEFT, SDL_HITTEST_RESIZE_LEFT
    implicit none
    private

    public :: frame_hit_test, frame_hit
    public :: frame_request, frame_requested, frame_set_window, frame_set_scale
    public :: frame_clear_drag_areas, frame_add_drag_area, frame_drag_area_count, frame_set_border, frame_border
    public :: frame_take_double_click, frame_set_close_asks, frame_close_asks, frame_note_close, frame_take_close
    public :: frame_reset, frame_reset_window, frame_bind, frame_unbind
    public :: frame_note_pointer, frame_pointer_left, frame_pointer_entered, frame_button_down, frame_button_up, &
        frame_tick, frame_drag_paused, frame_leave_second
    public :: frame_set_trace, frame_trace, frame_trace_callback, frame_trace_flush, frame_check_note

    ! Höchstens so viele Ziehflächen je Fenster (Titelleiste, freie Stellen zwischen Menütiteln, ein Griff in der
    ! Statuszeile …).
    integer, parameter, public :: MAX_DRAG_AREAS = 16
    ! Platz 0 ist das Fenster des Programms; 1 bis FRAME_MAX_SLOT sind Plätze für weitere Fenster.
    integer, parameter, public :: FRAME_MAX_SLOT = 8
    ! Doppelklick: zweiter Druck höchstens so viele Millisekunden und so viele Punkte des Fensters nach dem ersten
    ! (GNOME nimmt 400 ms; SDL kennt keine Abfrage der Einstellung des Systems).
    integer(c_int64_t), parameter, public :: DOUBLE_CLICK_MS = 500_c_int64_t
    real(c_float), parameter, public :: DOUBLE_CLICK_POINTS = 6.0_c_float
    ! Was das Betreten nach dem Verlassen über einer Ziehfläche war (frame_pointer_entered).
    integer, parameter, public :: ENTER_PLAIN = 0, ENTER_CLICK = 1, ENTER_DRAG = 2
    ! Was die Bestätigung nach dem Betreten ergab (frame_note_pointer, frame_tick).
    integer, parameter, public :: CHECK_NONE = 0, CHECK_DRAG = 1, CHECK_CLICK = 2, CHECK_DOUBLE = 3
    ! Ohne Bewegung nach dem Betreten gilt der Klick nach so vielen Millisekunden als bestätigt.
    integer(c_int64_t), parameter, public :: CONFIRM_MS = 100_c_int64_t
    ! Vorgabe des Randes für die Größenänderung in dp.
    real(c_float), parameter, public :: DEFAULT_BORDER = 6.0_c_float
    ! Diagnose (FEN_FRAME_TRACE): die letzten so vielen Zeilen, ausgegeben am Ende des Laufs.
    integer, parameter :: TRACE_LINES = 36
    integer, parameter :: TRACE_WIDTH = 240

    ! Was zu einem Fenster gehört: Zonen, Größe, Skalierung und der Doppelklickzustand. Der Zustand überlebt
    ! Weltleeren und F5 (er gehört zum Fenster, nicht zur Welt).
    type :: frame_window_state
        ! Ziehflächen in dp: x, y, Breite, Höhe; Ursprung links oben im Fenster.
        real(c_float) :: drag_areas(4, MAX_DRAG_AREAS) = 0.0_c_float
        integer :: drag_count = 0
        real(c_float) :: border_dp = DEFAULT_BORDER
        ! Punkte des Fensters (Einheit von SDL_GetWindowSize und der Trefferabfrage) je dp; je Bild gesetzt.
        real(c_float) :: points_per_dp = 1.0_c_float
        ! Größe des Fensters in Punkten und sein Zustand, je Bild beziehungsweise je Ereignis gelesen.
        real(c_float) :: window_points(2) = 0.0_c_float
        logical :: maximized = .false., fullscreen = .false.
        ! Der letzte bestätigte Klick auf eine Ziehfläche (Zeit seines Loslassens, Ort) und die Zahl erkannter
        ! Doppelklicks. visible_down: ein Druck, den die App sah, wartet auf sein Loslassen.
        logical :: click_open = .false., visible_down = .false.
        integer(c_int64_t) :: click_release = 0_c_int64_t
        real(c_float) :: click_at(2) = 0.0_c_float, visible_at(2) = 0.0_c_float
        integer :: double_clicks = 0, double_clicks_taken = 0
        ! Ort des Zeigers in Punkten (letzte Bewegung) und die Pause der Ziehflächen nach einem ersten Druck.
        real(c_float) :: pointer_at(2) = -1.0_c_float
        logical :: drag_paused = .false.
        integer(c_int64_t) :: pause_until = 0_c_int64_t
        ! Verlassen über einer Ziehfläche, auf dessen Betreten noch gewartet wird: Ort des Zeigers und Lage des
        ! Fensters (window_known: SDL nannte eine). enter_check: Die erste Bewegung nach dem Betreten prüft den Ort.
        ! leave_second: Das Verlassen war der zweite Druck nach einem Klick (zählt, wenn er sich als Klick bestätigt).
        logical :: leave_pending = .false., window_known = .false., enter_check = .false., leave_second = .false.
        real(c_float) :: leave_at(2) = 0.0_c_float
        integer :: leave_window(2) = 0
        integer(c_int64_t) :: enter_time = 0_c_int64_t
        ! Diagnose: letztes Ergebnis des Rückrufs dieses Fensters und wie oft es sich änderte (der Rückruf schreibt
        ! nur diese zwei Zahlen; gedruckt wird in frame_trace_callback aus der Hauptschleife).
        integer(c_int) :: callback_region = -1, traced_region = -1
    end type frame_window_state

    type(frame_window_state), save :: frames(0:FRAME_MAX_SLOT)
    ! SDL-Fenster je Platz (für die Zuordnung des Rückrufs: Fensterzeiger als Daten). Das Hauptfenster bindet
    ! platform%open; ohne Bindung gilt Platz 0.
    type(c_ptr), save :: bound(0:FRAME_MAX_SLOT) = c_null_ptr

    ! Ob project.game (oder --window-decoration) die eigene Leiste verlangt; gilt für den ganzen Prozess.
    logical :: requested = .false.
    ! Diagnose: an oder aus, geschriebene Zeilen, Ringpuffer.
    logical :: tracing = .false.
    integer :: trace_count = 0
    character(len=TRACE_WIDTH) :: trace_ring(TRACE_LINES) = ""

    ! Mit close_asks beendet der Schließwunsch des Fensters (Knopf der Leiste des Systems) das Programm nicht selbst;
    ! er wartet als close_wanted auf das Skript (frame_take_close), das nach einer Rückfrage quit ruft.
    logical, save :: close_asks = .false., close_wanted = .false.

contains

    ! Der Rückruf für SDL_SetWindowHitTest (Schnittstelle sdl_hit_test des Bindings). area in Punkten des Fensters;
    ! data ist der Fensterzeiger aus SDL_SetWindowHitTest und nennt den Platz (frame_bind).
    function frame_hit_test(window, area, data) bind(C) result(region)
        type(c_ptr), intent(in), value :: window
        type(sdl_point), intent(in) :: area
        type(c_ptr), intent(in), value :: data
        integer(c_int) :: region

        integer :: s

        s = slot_of_pointer(data)
        region = frame_hit(real(area%x, c_float), real(area%y, c_float), s)
        if (region == SDL_HITTEST_DRAGGABLE .and. frames(s)%drag_paused) region = SDL_HITTEST_NORMAL
        frames(s)%callback_region = region
    end function frame_hit_test

    ! Zone des Punkts (x, y) in Punkten des Fensters: eine der Zahlen SDL_HITTEST_*. window ist der Platz
    ! (Vorgabe 0: Hauptfenster). Ohne verlangte Leiste, ohne bekannte Fenstergröße und im Vollbild immer
    ! SDL_HITTEST_NORMAL.
    function frame_hit(x, y, window) result(region)
        real(c_float), intent(in) :: x, y
        integer, intent(in), optional :: window
        integer(c_int) :: region

        real(c_float) :: edge, corner, left, top, width, height
        logical :: at_left, at_right, at_top, at_bottom
        integer :: k, s

        region = SDL_HITTEST_NORMAL
        s = slot_of(window)
        if (s < 0) return
        associate (st => frames(s))
            if (.not. requested .or. st%fullscreen) return
            if (st%window_points(1) <= 0.0_c_float .or. st%window_points(2) <= 0.0_c_float) return
            if (x < 0.0_c_float .or. y < 0.0_c_float .or. x >= st%window_points(1) .or. &
                y >= st%window_points(2)) return
            if (.not. st%maximized .and. st%border_dp > 0.0_c_float) then
                ! Wenigstens ein Punkt, damit ein schmaler Rand bei kleiner Skalierung nicht verschwindet.
                edge = max(st%border_dp * st%points_per_dp, 1.0_c_float)
                corner = 2.0_c_float * edge
                at_left = x < edge
                at_right = x >= st%window_points(1) - edge
                at_top = y < edge
                at_bottom = y >= st%window_points(2) - edge
                if (at_left .or. at_right) then
                    if (y < corner) then
                        region = merge(SDL_HITTEST_RESIZE_TOPLEFT, SDL_HITTEST_RESIZE_TOPRIGHT, at_left)
                    else if (y >= st%window_points(2) - corner) then
                        region = merge(SDL_HITTEST_RESIZE_BOTTOMLEFT, SDL_HITTEST_RESIZE_BOTTOMRIGHT, at_left)
                    else
                        region = merge(SDL_HITTEST_RESIZE_LEFT, SDL_HITTEST_RESIZE_RIGHT, at_left)
                    end if
                    return
                end if
                if (at_top .or. at_bottom) then
                    if (x < corner) then
                        region = merge(SDL_HITTEST_RESIZE_TOPLEFT, SDL_HITTEST_RESIZE_BOTTOMLEFT, at_top)
                    else if (x >= st%window_points(1) - corner) then
                        region = merge(SDL_HITTEST_RESIZE_TOPRIGHT, SDL_HITTEST_RESIZE_BOTTOMRIGHT, at_top)
                    else
                        region = merge(SDL_HITTEST_RESIZE_TOP, SDL_HITTEST_RESIZE_BOTTOM, at_top)
                    end if
                    return
                end if
            end if
            do k = 1, st%drag_count
                left = st%drag_areas(1, k) * st%points_per_dp
                top = st%drag_areas(2, k) * st%points_per_dp
                width = st%drag_areas(3, k) * st%points_per_dp
                height = st%drag_areas(4, k) * st%points_per_dp
                if (x >= left .and. x < left + width .and. y >= top .and. y < top + height) then
                    region = SDL_HITTEST_DRAGGABLE
                    return
                end if
            end do
        end associate
    end function frame_hit

    ! Platz zum optionalen Argument; -1 außerhalb von 0 bis FRAME_MAX_SLOT.
    pure function slot_of(window) result(s)
        integer, intent(in), optional :: window
        integer :: s

        s = 0
        if (present(window)) s = window
        if (s < 0 .or. s > FRAME_MAX_SLOT) s = -1
    end function slot_of

    ! Platz zu einem Fensterzeiger der Trefferabfrage; ohne Zeiger oder ohne Bindung 0 (das Hauptfenster).
    function slot_of_pointer(data) result(s)
        type(c_ptr), intent(in) :: data
        integer :: s

        integer :: k

        s = 0
        if (.not. c_associated(data)) return
        do k = 0, FRAME_MAX_SLOT
            if (c_associated(bound(k), data)) then
                s = k
                return
            end if
        end do
    end function slot_of_pointer

    ! Merkt das SDL-Fenster eines Platzes (Rückruf der Trefferabfrage). Ohne Bindung gilt Platz 0.
    subroutine frame_bind(window, handle)
        integer, intent(in) :: window
        type(c_ptr), intent(in) :: handle

        if (window < 0 .or. window > FRAME_MAX_SLOT) return
        bound(window) = handle
    end subroutine frame_bind

    subroutine frame_unbind(window)
        integer, intent(in) :: window

        if (window < 0 .or. window > FRAME_MAX_SLOT) return
        bound(window) = c_null_ptr
    end subroutine frame_unbind

    ! Ob ein Druck zur Zeit now am Ort (x, y) des Fensters s der zweite eines Doppelklicks wäre (ohne etwas zu
    ! ändern).
    logical function is_second(s, now, x, y)
        integer, intent(in) :: s
        integer(c_int64_t), intent(in) :: now
        real(c_float), intent(in) :: x, y

        is_second = .false.
        if (.not. frames(s)%click_open) return
        if (now < frames(s)%click_release) return
        if (now - frames(s)%click_release > DOUBLE_CLICK_MS) return
        is_second = abs(x - frames(s)%click_at(1)) <= DOUBLE_CLICK_POINTS .and. &
                    abs(y - frames(s)%click_at(2)) <= DOUBLE_CLICK_POINTS
    end function is_second

    ! Vergisst jeden Klick (nach einem Zug und nach einem Doppelklick).
    subroutine forget_clicks(s)
        integer, intent(in) :: s

        frames(s)%click_open = .false.
        frames(s)%visible_down = .false.
        frames(s)%leave_second = .false.
        frames(s)%enter_check = .false.
    end subroutine forget_clicks

    subroutine count_double(s)
        integer, intent(in) :: s

        frames(s)%double_clicks = frames(s)%double_clicks + 1
        call forget_clicks(s)
        frames(s)%drag_paused = .false.
    end subroutine count_double

    ! Ein bestätigter Klick, losgelassen zur Zeit now am Ort at: Ab jetzt läuft die Doppelklickzeit, die Ziehflächen
    ! ruhen so lange.
    subroutine open_click(s, now, at)
        integer, intent(in) :: s
        integer(c_int64_t), intent(in) :: now
        real(c_float), intent(in) :: at(2)

        frames(s)%click_open = .true.
        frames(s)%click_release = now
        frames(s)%click_at = at
        frames(s)%drag_paused = .true.
        frames(s)%pause_until = now + DOUBLE_CLICK_MS
    end subroutine open_click

    ! Das Betreten bestätigt sich als Klick: zweiter Druck eines Doppelklicks oder erster Klick.
    function confirm_click(s) result(outcome)
        integer, intent(in) :: s
        integer :: outcome

        frames(s)%enter_check = .false.
        if (frames(s)%leave_second) then
            call count_double(s)
            outcome = CHECK_DOUBLE
        else
            call open_click(s, frames(s)%enter_time, frames(s)%leave_at)
            outcome = CHECK_CLICK
        end if
        frames(s)%leave_second = .false.
    end function confirm_click

    ! Steht nach einem Betreten noch die Bestätigung aus, entscheidet der Ort (x, y): nah am Ort des Verlassens ein
    ! Klick, sonst ein Zug. Liefert CHECK_* (CHECK_NONE ohne offene Bestätigung).
    function settle_enter(s, x, y) result(outcome)
        integer, intent(in) :: s
        real(c_float), intent(in) :: x, y
        integer :: outcome

        outcome = CHECK_NONE
        if (.not. frames(s)%enter_check) return
        if (max(abs(x - frames(s)%leave_at(1)), abs(y - frames(s)%leave_at(2))) > DOUBLE_CLICK_POINTS) then
            call forget_clicks(s)
            frames(s)%drag_paused = .false.
            outcome = CHECK_DRAG
        else
            outcome = confirm_click(s)
        end if
    end function settle_enter

    ! Ort des Zeigers in Punkten des Fensters (je Bewegung). Die erste Bewegung nach einem Betreten prüft den Ort:
    ! Liefert den Abstand zum Ort des Verlassens (sonst -1) und in outcome, was daraus wurde (CHECK_*): mehr als
    ! DOUBLE_CLICK_POINTS ist ein Zug.
    function frame_note_pointer(x, y, outcome, window) result(distance)
        real(c_float), intent(in) :: x, y
        integer, intent(out), optional :: outcome
        integer, intent(in), optional :: window
        real(c_float) :: distance

        integer :: result_kind, s

        distance = -1.0_c_float
        result_kind = CHECK_NONE
        s = slot_of(window)
        if (s >= 0) then
            frames(s)%pointer_at = [x, y]
            if (frames(s)%enter_check) then
                distance = max(abs(x - frames(s)%leave_at(1)), abs(y - frames(s)%leave_at(2)))
                result_kind = settle_enter(s, x, y)
            end if
        end if
        if (present(outcome)) outcome = result_kind
    end function frame_note_pointer

    ! Der Zeiger hat das Fenster zur Zeit now (ms) verlassen; position ist die Lage des Fensters, known ob SDL eine
    ! nannte. Stand der Zeiger auf einer Ziehfläche, hat der Compositor ihn für einen Zug übernommen: ein Druck, die
    ! Ziehflächen ruhen bis zum Betreten. Liefert, ob es als Druck zählt.
    function frame_pointer_left(now, position, known, window) result(pressed)
        integer(c_int64_t), intent(in) :: now
        integer, intent(in) :: position(2)
        logical, intent(in) :: known
        integer, intent(in), optional :: window
        logical :: pressed

        integer :: s

        pressed = .false.
        s = slot_of(window)
        if (s < 0) return
        frames(s)%leave_pending = .false.
        frames(s)%visible_down = .false.
        if (settle_enter(s, frames(s)%pointer_at(1), frames(s)%pointer_at(2)) == CHECK_DOUBLE) return
        pressed = frame_hit(frames(s)%pointer_at(1), frames(s)%pointer_at(2), s) == SDL_HITTEST_DRAGGABLE
        if (.not. pressed) return
        frames(s)%leave_pending = .true.
        frames(s)%leave_second = is_second(s, now, frames(s)%pointer_at(1), frames(s)%pointer_at(2))
        frames(s)%leave_at = frames(s)%pointer_at
        frames(s)%leave_window = position
        frames(s)%window_known = known
        frames(s)%drag_paused = .true.
    end function frame_pointer_left

    ! Ob das letzte Verlassen des Fensters der zweite Druck nach einem Klick war (für die Diagnose).
    logical function frame_leave_second(window)
        integer, intent(in), optional :: window
        integer :: s

        s = slot_of(window)
        frame_leave_second = s >= 0 .and. frames(s)%leave_second
    end function frame_leave_second

    ! Der Zeiger betritt das Fenster zur Zeit now wieder (Lage des Fensters wie bei frame_pointer_left). Nach einem
    ! Verlassen über einer Ziehfläche: ENTER_DRAG, wenn das Fenster anders steht (Zug: Klickzustand weg), sonst
    ! ENTER_CLICK (vorläufig; die erste Bewegung oder frame_tick bestätigt); ohne ein solches Verlassen ENTER_PLAIN.
    function frame_pointer_entered(now, position, known, window) result(kind)
        integer(c_int64_t), intent(in) :: now
        integer, intent(in) :: position(2)
        logical, intent(in) :: known
        integer, intent(in), optional :: window
        integer :: kind

        integer :: s

        kind = ENTER_PLAIN
        s = slot_of(window)
        if (s < 0) return
        if (.not. frames(s)%leave_pending) return
        frames(s)%leave_pending = .false.
        kind = ENTER_CLICK
        if (known .and. frames(s)%window_known) then
            if (any(position /= frames(s)%leave_window)) kind = ENTER_DRAG
        end if
        if (kind == ENTER_DRAG) then
            call forget_clicks(s)
            frames(s)%drag_paused = .false.
            return
        end if
        frames(s)%enter_check = .true.
        frames(s)%enter_time = now
        frames(s)%drag_paused = .true.
    end function frame_pointer_entered

    ! Ein Druck der linken Taste, den die App sieht, zur Zeit now am Ort (x, y) in Punkten (auf der ruhenden
    ! Ziehfläche). Liefert, ob er einen Doppelklick vollendet; sonst wartet er auf sein Loslassen.
    function frame_button_down(now, x, y, window) result(double)
        integer(c_int64_t), intent(in) :: now
        real(c_float), intent(in) :: x, y
        integer, intent(in), optional :: window
        logical :: double

        integer :: s

        double = .false.
        s = slot_of(window)
        if (s < 0) return
        frames(s)%visible_down = .false.
        ! Ein schneller Druck vor der ersten Bewegung nach dem Betreten entscheidet über das Betreten mit.
        if (settle_enter(s, x, y) == CHECK_DOUBLE) return
        if (frame_hit(x, y, s) /= SDL_HITTEST_DRAGGABLE) return
        double = is_second(s, now, x, y)
        if (double) then
            call count_double(s)
            return
        end if
        frames(s)%visible_down = .true.
        frames(s)%visible_at = [x, y]
    end function frame_button_down

    ! Das Loslassen dazu: am selben Ort ein Klick (die Doppelklickzeit läuft ab jetzt). Liefert, ob es einer war.
    function frame_button_up(now, x, y, window) result(clicked)
        integer(c_int64_t), intent(in) :: now
        real(c_float), intent(in) :: x, y
        integer, intent(in), optional :: window
        logical :: clicked

        integer :: s

        clicked = .false.
        s = slot_of(window)
        if (s < 0) return
        if (.not. frames(s)%visible_down) return
        frames(s)%visible_down = .false.
        if (abs(x - frames(s)%visible_at(1)) > DOUBLE_CLICK_POINTS .or. &
            abs(y - frames(s)%visible_at(2)) > DOUBLE_CLICK_POINTS) return
        clicked = .true.
        call open_click(s, now, frames(s)%visible_at)
    end function frame_button_up

    ! Je Bild: bestätigt ein Betreten ohne Bewegung nach CONFIRM_MS als Klick und hebt die Pause nach Ablauf auf.
    ! Liefert, was eine solche Bestätigung ergab (CHECK_*).
    function frame_tick(now, window) result(outcome)
        integer(c_int64_t), intent(in) :: now
        integer, intent(in), optional :: window
        integer :: outcome

        integer :: s

        outcome = CHECK_NONE
        s = slot_of(window)
        if (s < 0) return
        if (frames(s)%enter_check) then
            if (now > frames(s)%enter_time + CONFIRM_MS) outcome = confirm_click(s)
        end if
        if (frames(s)%drag_paused .and. .not. frames(s)%leave_pending .and. .not. frames(s)%enter_check &
            .and. now > frames(s)%pause_until) then
            frames(s)%drag_paused = .false.
        end if
    end function frame_tick

    logical function frame_drag_paused(window)
        integer, intent(in), optional :: window
        integer :: s

        s = slot_of(window)
        frame_drag_paused = s >= 0 .and. frames(s)%drag_paused
    end function frame_drag_paused

    ! Der Text zu einem Ergebnis der Bestätigung (CHECK_*), gemeinsam für die Diagnose aller Fenster.
    function frame_check_note(outcome) result(text)
        integer, intent(in) :: outcome
        character(len=:), allocatable :: text

        select case (outcome)
        case (CHECK_DRAG)
            text = "Zug, Klickzustand weg"
        case (CHECK_CLICK)
            text = "Klick, Doppelklickzeit läuft"
        case default
            text = "Doppelklick erkannt"
        end select
    end function frame_check_note

    ! Diagnose ein oder aus (aus, solange niemand sie einschaltet; der Modultest tut es).
    subroutine frame_set_trace(on)
        logical, intent(in) :: on

        tracing = on
        trace_count = 0
    end subroutine frame_set_trace

    ! Eine Zeile der Diagnose: Zeit (ms), Ereignis, Ort in Punkten, Zone dort und was daraus wurde. Gesammelt bis
    ! TRACE_LINES, danach eine Schlusszeile. window nennt bei Nebenfenstern den Platz.
    subroutine frame_trace(now, what, x, y, outcome, window)
        integer(c_int64_t), intent(in) :: now
        character(len=*), intent(in) :: what, outcome
        real(c_float), intent(in) :: x, y
        integer, intent(in), optional :: window

        real(c_float) :: px, py
        integer :: status, s
        character(len=16) :: tag

        if (.not. tracing) return
        s = slot_of(window)
        if (s < 0) return
        tag = ""
        if (s > 0) write (tag, '(a, i0, a)') "(Fenster ", s, ") "
        ! Ohne Ort (negativ, etwa beim Verlassen) gilt der letzte Ort des Zeigers.
        px = x
        py = y
        if (x < 0.0_c_float) then
            px = frames(s)%pointer_at(1)
            py = frames(s)%pointer_at(2)
        end if
        trace_count = trace_count + 1
        ! Eine zu lange Zeile endet am Rand des Puffers (iostat), statt den Lauf abzubrechen.
        write (trace_ring(mod(trace_count - 1, TRACE_LINES) + 1), &
               '(a, a, i0, 4a, f0.1, a, f0.1, 4a)', iostat=status) &
            "Fensterleiste: ", trim(tag), now, " ms ", what, " bei ", "", px, ",", py, " Zone ", &
            zone_name(frame_hit(px, py, s)), trim(merge(" (Pause)", "        ", frames(s)%drag_paused)), &
            ": " // trim(outcome)
    end subroutine frame_trace

    ! Am Ende des Laufs: die letzten TRACE_LINES Zeilen der Diagnose in ihrer Folge.
    subroutine frame_trace_flush()
        integer :: first, k

        if (.not. tracing .or. trace_count == 0) return
        first = max(1, trace_count - TRACE_LINES + 1)
        print '(a, i0, a, i0, a)', "Fensterleiste: Diagnose, Zeilen ", first, " bis ", trace_count, ":"
        do k = first, trace_count
            print '(a)', trim(trace_ring(mod(k - 1, TRACE_LINES) + 1))
        end do
        trace_count = 0
    end subroutine frame_trace_flush

    ! Diagnose aus der Hauptschleife: was der Rückruf zuletzt geliefert hat, sobald es sich ändert (je Fenster).
    subroutine frame_trace_callback(now, window)
        integer(c_int64_t), intent(in) :: now
        integer, intent(in), optional :: window

        integer :: s

        if (.not. tracing) return
        s = slot_of(window)
        if (s < 0) return
        if (frames(s)%callback_region == frames(s)%traced_region) return
        frames(s)%traced_region = frames(s)%callback_region
        call frame_trace(now, "Rückruf", frames(s)%pointer_at(1), frames(s)%pointer_at(2), &
                         "liefert " // zone_name(frames(s)%callback_region), s)
    end subroutine frame_trace_callback

    function zone_name(region) result(name)
        integer(c_int), intent(in) :: region
        character(len=:), allocatable :: name

        select case (region)
        case (SDL_HITTEST_NORMAL)
            name = "normal"
        case (SDL_HITTEST_DRAGGABLE)
            name = "Ziehen"
        case (SDL_HITTEST_RESIZE_TOPLEFT, SDL_HITTEST_RESIZE_TOP, SDL_HITTEST_RESIZE_TOPRIGHT, &
              SDL_HITTEST_RESIZE_RIGHT, SDL_HITTEST_RESIZE_BOTTOMRIGHT, SDL_HITTEST_RESIZE_BOTTOM, &
              SDL_HITTEST_RESIZE_BOTTOMLEFT, SDL_HITTEST_RESIZE_LEFT)
            name = "Rand"
        case default
            name = "?"
        end select
    end function zone_name

    ! Ob seit der letzten Abfrage ein Doppelklick dieses Fensters kam (mehrere zählen einmal).
    function frame_take_double_click(window) result(happened)
        integer, intent(in), optional :: window
        logical :: happened

        integer :: s

        happened = .false.
        s = slot_of(window)
        if (s < 0) return
        happened = frames(s)%double_clicks /= frames(s)%double_clicks_taken
        frames(s)%double_clicks_taken = frames(s)%double_clicks
    end function frame_take_double_click

    ! Ob der Schließwunsch des Fensters auf das Skript wartet, statt selbst zu beenden (Vorgabe nein).
    subroutine frame_set_close_asks(on)
        logical, intent(in) :: on

        close_asks = on
        if (.not. on) close_wanted = .false.
    end subroutine frame_set_close_asks

    function frame_close_asks() result(asks)
        logical :: asks

        asks = close_asks
    end function frame_close_asks

    ! platform%poll meldet den Schließwunsch des Fensters (nur mit close_asks).
    subroutine frame_note_close()
        close_wanted = .true.
    end subroutine frame_note_close

    ! Ob seit der letzten Abfrage ein Schließwunsch kam (einmal je Wunsch).
    function frame_take_close() result(wanted)
        logical :: wanted

        wanted = close_wanted
        close_wanted = .false.
    end function frame_take_close

    ! Merkt sich, ob die eigene Leiste verlangt ist (platform%open, vor dem Fenster).
    subroutine frame_request(own)
        logical, intent(in) :: own

        requested = own
    end subroutine frame_request

    logical function frame_requested()
        frame_requested = requested
    end function frame_requested

    ! Größe des Fensters in Punkten und sein Zustand (je Bild beziehungsweise je Ereignis gelesen).
    subroutine frame_set_window(width, height, is_maximized, is_fullscreen, window)
        real(c_float), intent(in) :: width, height
        logical, intent(in) :: is_maximized, is_fullscreen
        integer, intent(in), optional :: window

        integer :: s

        s = slot_of(window)
        if (s < 0) return
        frames(s)%window_points = [width, height]
        frames(s)%maximized = is_maximized
        frames(s)%fullscreen = is_fullscreen
    end subroutine frame_set_window

    ! Punkte des Fensters je dp (Skalierung der Oberfläche durch Pixeldichte des Fensters); nur positive Werte.
    subroutine frame_set_scale(points, window)
        real(c_float), intent(in) :: points
        integer, intent(in), optional :: window

        integer :: s

        s = slot_of(window)
        if (s < 0) return
        if (points > 0.0_c_float) frames(s)%points_per_dp = points
    end subroutine frame_set_scale

    subroutine frame_clear_drag_areas(window)
        integer, intent(in), optional :: window
        integer :: s

        s = slot_of(window)
        if (s < 0) return
        frames(s)%drag_count = 0
    end subroutine frame_clear_drag_areas

    ! Hängt eine Ziehfläche an (dp). Falsch, wenn kein Platz mehr ist oder Breite oder Höhe nicht positiv sind.
    function frame_add_drag_area(x, y, width, height, window) result(ok)
        real(c_float), intent(in) :: x, y, width, height
        integer, intent(in), optional :: window
        logical :: ok

        integer :: s

        ok = .false.
        s = slot_of(window)
        if (s < 0) return
        ok = frames(s)%drag_count < MAX_DRAG_AREAS .and. width > 0.0_c_float .and. height > 0.0_c_float
        if (.not. ok) return
        frames(s)%drag_count = frames(s)%drag_count + 1
        frames(s)%drag_areas(:, frames(s)%drag_count) = [x, y, width, height]
    end function frame_add_drag_area

    function frame_drag_area_count(window) result(count)
        integer, intent(in), optional :: window
        integer :: count

        integer :: s

        count = 0
        s = slot_of(window)
        if (s >= 0) count = frames(s)%drag_count
    end function frame_drag_area_count

    ! Breite des Randes für die Größenänderung in dp (0: kein Rand; höchstens 64).
    subroutine frame_set_border(width, window)
        real(c_float), intent(in) :: width
        integer, intent(in), optional :: window

        integer :: s

        s = slot_of(window)
        if (s < 0) return
        frames(s)%border_dp = min(max(width, 0.0_c_float), 64.0_c_float)
    end subroutine frame_set_border

    function frame_border(window) result(width)
        integer, intent(in), optional :: window
        real(c_float) :: width

        integer :: s

        width = 0.0_c_float
        s = slot_of(window)
        if (s >= 0) width = frames(s)%border_dp
    end function frame_border

    ! Setzt den Zustand eines Fensters auf den Anfang (beim Öffnen eines Nebenfensters).
    subroutine frame_reset_window(window)
        integer, intent(in) :: window

        if (window < 0 .or. window > FRAME_MAX_SLOT) return
        frames(window) = frame_window_state()
    end subroutine frame_reset_window

    ! Alles auf den Anfang (für den Modultest).
    subroutine frame_reset()
        integer :: s

        requested = .false.
        do s = 0, FRAME_MAX_SLOT
            frames(s) = frame_window_state()
            bound(s) = c_null_ptr
        end do
        tracing = .false.
        trace_count = 0
        trace_ring = ""
    end subroutine frame_reset

end module window_frame
