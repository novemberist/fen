! Area: core
! Eigene Fensterleiste (window_frame.f90): Zonen für Punkte des Fensters ohne Fenster. Rand und Ecken, Vorrang des
! Randes vor der Ziehfläche, dp in Punkten bei Skalierung 2, maximiert ohne Rand, Vollbild und ohne Angabe ohne Zone,
! Ziehflächen voll und leer, Doppelklick nach Zeit und Ort, dritter Druck, Abfrage einmal; Doppelklick wie unter
! Wayland (erster Druck als Verlassen des Fensters über einer Ziehfläche, Pause der Ziehflächen im Rückruf, zweiter
! Druck sichtbar), Ablauf der Pause, zwei Züge kurz nacheinander. Zwei Fenster mit eigenen Zonen, Größen,
! Skalierungen und Doppelklickzuständen; der Rückruf findet seinen Platz über den Fensterzeiger als Daten.
program window_frame_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int, c_int64_t, c_null_ptr, c_ptr, c_loc
    use :: sdl3_rect, only: sdl_point
    use :: sdl3_video, only: SDL_HITTEST_NORMAL, SDL_HITTEST_DRAGGABLE, SDL_HITTEST_RESIZE_TOPLEFT, &
        SDL_HITTEST_RESIZE_TOP, SDL_HITTEST_RESIZE_TOPRIGHT, SDL_HITTEST_RESIZE_RIGHT, SDL_HITTEST_RESIZE_BOTTOMRIGHT, &
        SDL_HITTEST_RESIZE_BOTTOM, SDL_HITTEST_RESIZE_BOTTOMLEFT, SDL_HITTEST_RESIZE_LEFT
    use :: window_frame, only: frame_hit, frame_request, frame_set_window, frame_set_scale, &
        frame_clear_drag_areas, frame_add_drag_area, frame_drag_area_count, frame_set_border, frame_border, &
        frame_take_double_click, frame_reset, frame_reset_window, frame_bind, frame_unbind, MAX_DRAG_AREAS, &
        DOUBLE_CLICK_MS, frame_hit_test, frame_note_pointer, frame_pointer_left, frame_pointer_entered, &
        frame_button_down, frame_button_up, frame_tick, frame_drag_paused, frame_set_trace, frame_trace, &
        frame_trace_flush, CHECK_NONE, CHECK_DRAG, CHECK_CLICK, CHECK_DOUBLE, CONFIRM_MS, frame_trace_callback, &
        ENTER_PLAIN, ENTER_CLICK, ENTER_DRAG
    implicit none

    integer :: failures, k, outcome
    logical :: ok, moved
    ! Erfundene Fensterzeiger als Daten des Rückrufs (SDL ist am Modultest nicht beteiligt).
    integer(c_int), target :: marker_one, marker_two, marker_three
    type(c_ptr) :: window_one, window_two, window_three

    failures = 0

    ! Ohne verlangte Leiste ist alles normal, auch am Rand und auf der Ziehfläche.
    call frame_reset()
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)
    ok = frame_add_drag_area(0.0_c_float, 0.0_c_float, 1000.0_c_float, 28.0_c_float)
    call expect("ohne Angabe: Rand", 0.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)
    call expect("ohne Angabe: Leiste", 500.0_c_float, 10.0_c_float, SDL_HITTEST_NORMAL)

    ! Fenster 1280 x 720 Punkte, Skalierung 1, Rand 6, Leiste 0..1000 x 0..28 (rechts die Knöpfe frei).
    call frame_request(.true.)
    call expect("Leiste", 500.0_c_float, 14.0_c_float, SDL_HITTEST_DRAGGABLE)
    call expect("Knopf rechts", 1100.0_c_float, 14.0_c_float, SDL_HITTEST_NORMAL)
    call expect("unter der Leiste", 500.0_c_float, 28.0_c_float, SDL_HITTEST_NORMAL)
    call expect("Mitte", 640.0_c_float, 360.0_c_float, SDL_HITTEST_NORMAL)
    call expect("oben, Rand vor Leiste", 500.0_c_float, 5.0_c_float, SDL_HITTEST_RESIZE_TOP)
    call expect("oben, knapp unter dem Rand", 500.0_c_float, 6.0_c_float, SDL_HITTEST_DRAGGABLE)
    call expect("links", 2.0_c_float, 300.0_c_float, SDL_HITTEST_RESIZE_LEFT)
    call expect("rechts", 1279.0_c_float, 300.0_c_float, SDL_HITTEST_RESIZE_RIGHT)
    call expect("rechts, knapp innen", 1273.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)
    call expect("unten", 640.0_c_float, 719.0_c_float, SDL_HITTEST_RESIZE_BOTTOM)
    call expect("Ecke links oben", 0.0_c_float, 0.0_c_float, SDL_HITTEST_RESIZE_TOPLEFT)
    call expect("Ecke links oben, am linken Rand lang", 2.0_c_float, 11.0_c_float, SDL_HITTEST_RESIZE_TOPLEFT)
    call expect("Ecke links oben, am oberen Rand lang", 11.0_c_float, 2.0_c_float, SDL_HITTEST_RESIZE_TOPLEFT)
    call expect("links, nach der Ecke", 2.0_c_float, 12.0_c_float, SDL_HITTEST_RESIZE_LEFT)
    call expect("Ecke rechts oben", 1279.0_c_float, 0.0_c_float, SDL_HITTEST_RESIZE_TOPRIGHT)
    call expect("Ecke rechts oben, oben lang", 1270.0_c_float, 1.0_c_float, SDL_HITTEST_RESIZE_TOPRIGHT)
    call expect("Ecke rechts unten", 1279.0_c_float, 719.0_c_float, SDL_HITTEST_RESIZE_BOTTOMRIGHT)
    call expect("Ecke links unten", 0.0_c_float, 719.0_c_float, SDL_HITTEST_RESIZE_BOTTOMLEFT)
    call expect("Ecke links unten, unten lang", 10.0_c_float, 717.0_c_float, SDL_HITTEST_RESIZE_BOTTOMLEFT)
    call expect("außerhalb", -1.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)
    call expect("außerhalb rechts", 1280.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)

    ! Skalierung 2 (Punkte je dp): Rand 12 Punkte, Leiste 2000 x 56 Punkte in einem Fenster von 2560 x 1440.
    call frame_set_window(2560.0_c_float, 1440.0_c_float, .false., .false.)
    call frame_set_scale(2.0_c_float)
    call expect("Skalierung 2: Rand", 11.0_c_float, 700.0_c_float, SDL_HITTEST_RESIZE_LEFT)
    call expect("Skalierung 2: innen", 12.0_c_float, 700.0_c_float, SDL_HITTEST_NORMAL)
    call expect("Skalierung 2: Leiste", 1990.0_c_float, 55.0_c_float, SDL_HITTEST_DRAGGABLE)
    call expect("Skalierung 2: neben der Leiste", 2000.0_c_float, 30.0_c_float, SDL_HITTEST_NORMAL)
    call frame_set_scale(0.0_c_float)
    call expect("Skalierung 0 wird übergangen", 1990.0_c_float, 55.0_c_float, SDL_HITTEST_DRAGGABLE)
    call frame_set_scale(1.0_c_float)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)

    ! Maximiert: kein Rand, die Leiste reicht bis an den Rand. Vollbild: nichts.
    call frame_set_window(1280.0_c_float, 720.0_c_float, .true., .false.)
    call expect("maximiert: oben", 500.0_c_float, 0.0_c_float, SDL_HITTEST_DRAGGABLE)
    call expect("maximiert: links", 0.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .true.)
    call expect("Vollbild: Leiste", 500.0_c_float, 14.0_c_float, SDL_HITTEST_NORMAL)
    call expect("Vollbild: Rand", 0.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)
    call frame_set_window(0.0_c_float, 0.0_c_float, .false., .false.)
    call expect("ohne Fenstergröße", 500.0_c_float, 14.0_c_float, SDL_HITTEST_NORMAL)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)

    ! Rand 0 und Klemmen.
    call frame_set_border(0.0_c_float)
    call expect("ohne Rand: links", 0.0_c_float, 300.0_c_float, SDL_HITTEST_NORMAL)
    call expect("ohne Rand: oben auf der Leiste", 500.0_c_float, 0.0_c_float, SDL_HITTEST_DRAGGABLE)
    call frame_set_border(500.0_c_float)
    call check("Rand höchstens 64", abs(frame_border() - 64.0_c_float) < 1e-6)
    call frame_set_border(0.25_c_float)
    call expect("schmaler Rand: ein Punkt", 0.5_c_float, 300.0_c_float, SDL_HITTEST_RESIZE_LEFT)
    call frame_set_border(6.0_c_float)

    ! Ziehflächen: leere Größe abgelehnt, höchstens MAX_DRAG_AREAS, Leeren.
    call check("Breite 0 abgelehnt", .not. frame_add_drag_area(0.0_c_float, 0.0_c_float, 0.0_c_float, 10.0_c_float))
    call check("eine Fläche", frame_drag_area_count() == 1)
    do k = 2, MAX_DRAG_AREAS
        ok = frame_add_drag_area(real(k, c_float), 100.0_c_float, 1.0_c_float, 1.0_c_float)
    end do
    call check("voll", frame_drag_area_count() == MAX_DRAG_AREAS)
    call check("über voll abgelehnt", .not. frame_add_drag_area(0.0_c_float, 0.0_c_float, 5.0_c_float, 5.0_c_float))
    call expect("zweite Fläche", 2.5_c_float + 6.0_c_float, 100.5_c_float, SDL_HITTEST_DRAGGABLE)
    call frame_clear_drag_areas()
    call check("geleert", frame_drag_area_count() == 0)
    call expect("ohne Flächen", 500.0_c_float, 14.0_c_float, SDL_HITTEST_NORMAL)

    ! Ab hier die Folgen für den Doppelklick: Ziehfläche 300..1000 x 0..28.
    call frame_reset()
    call frame_request(.true.)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)
    ok = frame_add_drag_area(300.0_c_float, 0.0_c_float, 700.0_c_float, 28.0_c_float)

    ! Sichtbare Klicks (Druck und Loslassen bei der App): zweiter Druck binnen DOUBLE_CLICK_MS nach dem Loslassen.
    call check("keiner zu Beginn", .not. frame_take_double_click())
    call check("sichtbarer Druck 1", .not. frame_button_down(1000_c_int64_t, 400.0_c_float, 10.0_c_float))
    call check("Loslassen 1 ist ein Klick", frame_button_up(1080_c_int64_t, 401.0_c_float, 10.0_c_float))
    call check("danach ruht die Ziehfläche", frame_drag_paused())
    call check("Druck 2 binnen der Zeit ab dem Loslassen", frame_button_down(1080_c_int64_t + DOUBLE_CLICK_MS, &
                                                                           404.0_c_float, 13.0_c_float))
    call check("gemeldet", frame_take_double_click())
    call check("nur einmal gemeldet", .not. frame_take_double_click())
    call check("Loslassen danach öffnet nichts", .not. frame_button_up(1600_c_int64_t, 404.0_c_float, 13.0_c_float))
    call check("dritter Druck beginnt neu", .not. frame_button_down(1700_c_int64_t, 404.0_c_float, 13.0_c_float))
    call check("Loslassen 3", frame_button_up(1750_c_int64_t, 404.0_c_float, 13.0_c_float))
    call check("zu spät", .not. frame_button_down(1751_c_int64_t + DOUBLE_CLICK_MS, 404.0_c_float, 13.0_c_float))
    call check("gezogen statt geklickt", .not. frame_button_up(2300_c_int64_t, 450.0_c_float, 13.0_c_float))
    call check("Uhr rückwärts", .not. frame_button_down(2200_c_int64_t, 450.0_c_float, 13.0_c_float))
    call check("Druck neben der Ziehfläche zählt nicht", .not. frame_button_down(2250_c_int64_t, 100.0_c_float, &
                                                                             14.0_c_float))
    call check("Loslassen ohne Druck auf der Ziehfläche", .not. frame_button_up(2260_c_int64_t, 450.0_c_float, &
                                                                              13.0_c_float))
    call check("keine Meldung", .not. frame_take_double_click())

    ! Wie unter Wayland: Der Druck zeigt sich als Verlassen über der Ziehfläche, das Loslassen als Betreten.
    call frame_reset()
    call frame_request(.true.)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)
    ok = frame_add_drag_area(300.0_c_float, 0.0_c_float, 700.0_c_float, 28.0_c_float)
    call note(500.0_c_float, 14.0_c_float)
    call callback("vor dem Druck: Rückruf zieht", 500, 14, SDL_HITTEST_DRAGGABLE)
    call check("Verlassen über der Ziehfläche ist ein Druck", frame_pointer_left(10000_c_int64_t, [0, 0], .false.))
    call check("ab dem Verlassen ruht die Ziehfläche", frame_drag_paused())
    call callback("Pause: Rückruf normal", 500, 14, SDL_HITTEST_NORMAL)
    call callback("Pause: Rand bleibt", 0, 300, SDL_HITTEST_RESIZE_LEFT)
    call expect("Pause: Zone selbst bleibt Ziehen", 500.0_c_float, 14.0_c_float, SDL_HITTEST_DRAGGABLE)
    ! Lange gehalten: Bis zum Betreten läuft keine Zeit ab.
    call check("ohne Betreten keine Bestätigung", tick(12000_c_int64_t) == CHECK_NONE)
    call check("ohne Betreten Pause", frame_drag_paused())
    call check("Betreten nach 2 s: vorläufig ein Klick", &
               frame_pointer_entered(12000_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("erste Bewegung am selben Ort: Klick", &
               abs(frame_note_pointer(503.0_c_float, 15.0_c_float, outcome) - 3.0_c_float) < 1e-5 &
               .and. outcome == CHECK_CLICK)
    call check("weitere Bewegung prüft nicht mehr", frame_note_pointer(530.0_c_float, 15.0_c_float) < 0.0_c_float)
    call check("Pause hält noch", tick(12400_c_int64_t) == CHECK_NONE .and. frame_drag_paused())
    call check("zweiter Druck sichtbar: Doppelklick", frame_button_down(12450_c_int64_t, 505.0_c_float, 16.0_c_float))
    call check("Pause aufgehoben", .not. frame_drag_paused())
    call check("Doppelklick gemeldet", frame_take_double_click())
    call callback("nach dem Doppelklick: Rückruf zieht", 500, 14, SDL_HITTEST_DRAGGABLE)
    ! Ein Verlassen neben der Ziehfläche ist kein Druck, ein Betreten ohne Verlassen nichts.
    call note(100.0_c_float, 14.0_c_float)
    call check("Verlassen neben der Ziehfläche ist kein Druck", .not. frame_pointer_left(13000_c_int64_t, [0, 0], &
                                                                                       .false.))
    call check("dann keine Pause", .not. frame_drag_paused())
    call check("Betreten ohne Druck", frame_pointer_entered(13100_c_int64_t, [0, 0], .false.) == ENTER_PLAIN)
    ! Ohne Bewegung nach dem Betreten bestätigt die Zeit den Klick; die Pause läuft DOUBLE_CLICK_MS ab dem Betreten.
    call note(600.0_c_float, 10.0_c_float)
    call check("neuer Druck", frame_pointer_left(20000_c_int64_t, [0, 0], .false.))
    call check("Betreten", frame_pointer_entered(20300_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("vor CONFIRM_MS noch offen", tick(20300_c_int64_t + CONFIRM_MS) == CHECK_NONE)
    call check("danach bestätigt", tick(20301_c_int64_t + CONFIRM_MS) == CHECK_CLICK)
    call check("bis zur Doppelklickzeit Pause", tick(20300_c_int64_t + DOUBLE_CLICK_MS) == CHECK_NONE &
               .and. frame_drag_paused())
    call check("danach keine Pause", tick(20301_c_int64_t + DOUBLE_CLICK_MS) == CHECK_NONE &
               .and. .not. frame_drag_paused())
    call check("zu spät kein Doppelklick", .not. frame_button_down(20900_c_int64_t, 600.0_c_float, 10.0_c_float))
    call check("keine Meldung", .not. frame_take_double_click())

    ! Ein Zug (Fenster an anderer Stelle) löscht den Klickzustand: ein einzelner Klick danach ist kein Doppelklick.
    call frame_reset()
    call frame_request(.true.)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)
    ok = frame_add_drag_area(300.0_c_float, 0.0_c_float, 700.0_c_float, 28.0_c_float)
    call note(700.0_c_float, 10.0_c_float)
    call check("Zug: Verlassen", frame_pointer_left(30000_c_int64_t, [100, 100], .true.))
    call check("Zug: Fenster verschoben", frame_pointer_entered(30300_c_int64_t, [400, 250], .true.) == ENTER_DRAG)
    call check("Zug: keine Pause", .not. frame_drag_paused())
    call check("Zug, dann Druck: kein zweiter Druck", frame_pointer_left(30500_c_int64_t, [400, 250], .true.))
    call check("Zug, dann Druck: Betreten", frame_pointer_entered(30600_c_int64_t, [400, 250], .true.) == ENTER_CLICK)
    call check("Zug, dann Klick: nur ein Klick", frame_note_pointer(701.0_c_float, 10.0_c_float, outcome) >= 0.0 &
               .and. outcome == CHECK_CLICK)
    call check("Zug, dann Klick: kein Doppelklick", .not. frame_take_double_click())
    call check("Zug, Klick, Klick: zweiter Druck", frame_pointer_left(30900_c_int64_t, [400, 250], .true.))
    call check("Zug, Klick, Klick: Betreten", frame_pointer_entered(30950_c_int64_t, [400, 250], .true.) == ENTER_CLICK)
    call check("Zug, Klick, Klick: bestätigt als Doppelklick", tick(31100_c_int64_t) == CHECK_DOUBLE)
    call check("Zug, Klick, Klick: gemeldet", frame_take_double_click())
    call check("nach dem Doppelklick keine Pause", .not. frame_drag_paused())

    ! Ein Zug ohne Fensterlage (Wayland): Der Zeiger steht bei der ersten Bewegung woanders. Eine beobachtete Folge:
    ! Zug (Abstand 165), dann sofort ein Druck, der ebenfalls ein Zug wird (Abstand 367): kein Doppelklick.
    call frame_reset()
    call frame_request(.true.)
    call frame_set_window(1280.0_c_float, 720.0_c_float, .false., .false.)
    ok = frame_add_drag_area(300.0_c_float, 0.0_c_float, 700.0_c_float, 28.0_c_float)
    call note(500.0_c_float, 10.0_c_float)
    call check("Diagnose: Verlassen 10038", frame_pointer_left(10038_c_int64_t, [0, 0], .false.))
    call check("Diagnose: Betreten 10104", frame_pointer_entered(10104_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("Diagnose: Abstand 165 ist ein Zug", frame_note_pointer(665.0_c_float, 10.0_c_float, outcome) > 6.0 &
               .and. outcome == CHECK_DRAG)
    call check("Diagnose: keine Pause nach dem Zug", .not. frame_drag_paused())
    call note(520.0_c_float, 10.0_c_float)
    call check("Diagnose: Druck 10503 ist kein zweiter", frame_pointer_left(10503_c_int64_t, [0, 0], .false.))
    call check("Diagnose: Betreten 11137", frame_pointer_entered(11137_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("Diagnose: Abstand 367 ist ein Zug", frame_note_pointer(887.0_c_float, 10.0_c_float, outcome) > 6.0 &
               .and. outcome == CHECK_DRAG)
    call check("Diagnose: kein Doppelklick", .not. frame_take_double_click())
    ! Zug, dann ein sichtbarer Einzelklick binnen 500 ms (das gemerkte NORMAL des Rückrufs): kein Doppelklick.
    call check("Zug, sichtbarer Klick: Druck", .not. frame_button_down(11300_c_int64_t, 887.0_c_float, 10.0_c_float))
    call check("Zug, sichtbarer Klick: Loslassen", frame_button_up(11380_c_int64_t, 887.0_c_float, 10.0_c_float))
    call check("Zug, sichtbarer Klick: kein Doppelklick", .not. frame_take_double_click())
    ! … und ein zweiter Klick darauf ist einer (über den Compositor, Bestätigung durch die erste Bewegung).
    call note(887.0_c_float, 10.0_c_float)
    call check("Klick, Klick: zweiter Druck", frame_pointer_left(11600_c_int64_t, [0, 0], .false.))
    call check("Klick, Klick: Betreten", frame_pointer_entered(11700_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("Klick, Klick: erste Bewegung bestätigt den Doppelklick", &
               frame_note_pointer(888.0_c_float, 11.0_c_float, outcome) >= 0.0 .and. outcome == CHECK_DOUBLE)
    call check("Klick, Klick: gemeldet", frame_take_double_click())
    ! Ein zweiter Druck, der ein Zug wird, ist kein Doppelklick.
    call note(600.0_c_float, 10.0_c_float)
    call check("Klick: Verlassen", frame_pointer_left(40000_c_int64_t, [0, 0], .false.))
    call check("Klick: Betreten", frame_pointer_entered(40100_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("Klick: bestätigt", tick(40300_c_int64_t) == CHECK_CLICK)
    call check("dann Zug: Verlassen", frame_pointer_left(40400_c_int64_t, [0, 0], .false.))
    call check("dann Zug: Betreten", frame_pointer_entered(41000_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("dann Zug: Abstand groß", frame_note_pointer(800.0_c_float, 10.0_c_float, outcome) > 6.0 &
               .and. outcome == CHECK_DRAG)
    call check("Klick und Zug: kein Doppelklick", .not. frame_take_double_click())
    ! Sehr schnell: Der zweite Druck kommt vor jeder Bewegung und vor CONFIRM_MS (sichtbar, weil die Ziehfläche ruht).
    call note(600.0_c_float, 10.0_c_float)
    call check("schnell: Verlassen", frame_pointer_left(50000_c_int64_t, [0, 0], .false.))
    call check("schnell: Betreten", frame_pointer_entered(50080_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("schnell: zweiter Druck nach 30 ms", frame_button_down(50110_c_int64_t, 601.0_c_float, 10.0_c_float))
    call check("schnell: gemeldet", frame_take_double_click())
    call check("schnell: Verlassen", frame_pointer_left(51000_c_int64_t, [0, 0], .false.))
    call check("schnell: Betreten", frame_pointer_entered(51080_c_int64_t, [0, 0], .false.) == ENTER_CLICK)
    call check("schnell, aber woanders: Zug, kein Doppelklick", .not. frame_button_down(51110_c_int64_t, &
                                                                                       900.0_c_float, 10.0_c_float))
    call check("schnell, woanders: keine Meldung", .not. frame_take_double_click())

    ! Zwei Fenster haben eigene Zonen, Größen und Skalierungen; der Rückruf findet den Platz über den
    ! Fensterzeiger als Daten. Das Hauptfenster (Platz 0) bleibt leer.
    call frame_reset()
    call frame_request(.true.)
    window_one = c_loc(marker_one)
    window_two = c_loc(marker_two)
    window_three = c_loc(marker_three)
    call frame_bind(1, window_one)
    call frame_bind(2, window_two)
    call frame_set_window(800.0_c_float, 600.0_c_float, .false., .false., 1)
    ok = frame_add_drag_area(300.0_c_float, 0.0_c_float, 400.0_c_float, 28.0_c_float, 1)
    call frame_set_window(1024.0_c_float, 768.0_c_float, .false., .false., 2)
    call frame_set_scale(2.0_c_float, 2)
    ok = frame_add_drag_area(100.0_c_float, 0.0_c_float, 200.0_c_float, 50.0_c_float, 2)
    call expect_window("Fenster 1: Leiste", 400.0_c_float, 14.0_c_float, SDL_HITTEST_DRAGGABLE, 1)
    call expect_window("Fenster 1: links daneben", 200.0_c_float, 14.0_c_float, SDL_HITTEST_NORMAL, 1)
    call expect_window("Fenster 1: rechts", 799.0_c_float, 300.0_c_float, SDL_HITTEST_RESIZE_RIGHT, 1)
    call expect_window("Fenster 2: Leiste bei zwei Punkten je dp", 300.0_c_float, 60.0_c_float, &
                       SDL_HITTEST_DRAGGABLE, 2)
    call expect_window("Fenster 2: neben der Leiste", 700.0_c_float, 60.0_c_float, SDL_HITTEST_NORMAL, 2)
    call expect_window("Fenster 2: Rand bei zwei Punkten je dp", 11.0_c_float, 300.0_c_float, &
                       SDL_HITTEST_RESIZE_LEFT, 2)
    call expect_window("Hauptfenster: ohne Größe keine Zone", 400.0_c_float, 14.0_c_float, SDL_HITTEST_NORMAL, 0)
    call check("Fenster 1: eine Ziehfläche", frame_drag_area_count(1) == 1)
    call check("Fenster 2: eine Ziehfläche", frame_drag_area_count(2) == 1)
    call check("Hauptfenster: keine Ziehfläche", frame_drag_area_count(0) == 0)
    call check("Rand je Fenster", abs(frame_border(1) - 6.0_c_float) < 1e-6 &
               .and. abs(frame_border(2) - 6.0_c_float) < 1e-6)
    call frame_set_border(3.0_c_float, 2)
    call check("Rand nur im genannten Fenster", abs(frame_border(1) - 6.0_c_float) < 1e-6 &
               .and. abs(frame_border(2) - 3.0_c_float) < 1e-6)
    call callback("Rückruf: Fensterzeiger 1", 400, 14, SDL_HITTEST_DRAGGABLE, window_one)
    call callback("Rückruf: Fensterzeiger 2", 700, 300, SDL_HITTEST_NORMAL, window_two)
    call callback("Rückruf: ohne Daten das Hauptfenster", 700, 300, SDL_HITTEST_NORMAL, c_null_ptr)
    call callback("Rückruf: unbekannter Zeiger das Hauptfenster", 700, 300, SDL_HITTEST_NORMAL, window_three)

    ! Doppelklick je Fenster: ein Klick in Fenster 1 meldet nur dort.
    call check("Fenster 1: Druck", .not. frame_button_down(1000_c_int64_t, 400.0_c_float, 10.0_c_float, 1))
    call check("Fenster 1: Loslassen ist ein Klick", frame_button_up(1080_c_int64_t, 400.0_c_float, 10.0_c_float, 1))
    call check("Fenster 1: Pause", frame_drag_paused(1))
    call check("Fenster 2: keine Pause", .not. frame_drag_paused(2))
    call check("Fenster 1: zweiter Druck binnen der Zeit", frame_button_down(1080_c_int64_t + DOUBLE_CLICK_MS, &
                                                                            402.0_c_float, 12.0_c_float, 1))
    call check("Fenster 2: kein Doppelklick", .not. frame_take_double_click(2))
    call check("Fenster 1: Doppelklick gemeldet", frame_take_double_click(1))
    call check("Fenster 1: nach dem Doppelklick keine Pause", .not. frame_drag_paused(1))
    ! Fenster 2 zählt für sich (eigene Skalierung: die Ziehfläche liegt bei 200 bis 600 Punkten).
    call check("Fenster 2: Druck", .not. frame_button_down(2000_c_int64_t, 300.0_c_float, 10.0_c_float, 2))
    call check("Fenster 2: Loslassen", frame_button_up(2080_c_int64_t, 300.0_c_float, 10.0_c_float, 2))
    call check("Fenster 2: zweiter Druck", frame_button_down(2100_c_int64_t, 301.0_c_float, 11.0_c_float, 2))
    call check("Fenster 2: Doppelklick gemeldet", frame_take_double_click(2))
    call check("Fenster 1: keine neue Meldung", .not. frame_take_double_click(1))
    ! Der Anfang eines Fensters lässt das andere stehen; ohne Bindung fällt der Zeiger auf das Hauptfenster.
    call frame_reset_window(1)
    call expect_window("nach dem Zurücksetzen: Fenster 1 leer", 400.0_c_float, 14.0_c_float, &
                       SDL_HITTEST_NORMAL, 1)
    call expect_window("nach dem Zurücksetzen: Fenster 2 unverändert", 300.0_c_float, 60.0_c_float, &
                       SDL_HITTEST_DRAGGABLE, 2)
    call frame_unbind(2)
    call callback("nach dem Lösen: Zeiger 2 gilt dem Hauptfenster", 300, 60, SDL_HITTEST_NORMAL, window_two)
    call frame_unbind(1)

    ! Die Diagnose druckt (Format und Ort aus dem letzten Zeigerstand); einmal je Ergebnis des Rückrufs.
    call frame_set_trace(.true.)
    call frame_trace(31000_c_int64_t, "Druck", 700.0_c_float, 10.0_c_float, "Probe der Diagnose")
    call frame_trace_callback(31000_c_int64_t)
    call frame_trace_callback(31001_c_int64_t)
    call frame_trace_flush()
    call frame_set_trace(.false.)

    if (failures == 0) then
        print '(a)', "window_frame_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "window_frame_check: ", failures, " Prüfungen gescheitert"
        error stop 1
    end if

contains

    subroutine expect(what, x, y, wanted)
        character(len=*), intent(in) :: what
        real(c_float), intent(in) :: x, y
        integer(c_int), intent(in) :: wanted

        integer(c_int) :: found

        found = frame_hit(x, y)
        if (found /= wanted) then
            print '(3a, i0, a, i0)', "FEHLER: ", what, ": Zone ", found, " statt ", wanted
            failures = failures + 1
        end if
    end subroutine expect

    subroutine expect_window(what, x, y, wanted, window)
        character(len=*), intent(in) :: what
        real(c_float), intent(in) :: x, y
        integer(c_int), intent(in) :: wanted
        integer, intent(in) :: window

        integer(c_int) :: found

        found = frame_hit(x, y, window)
        if (found /= wanted) then
            print '(3a, i0, a, i0)', "FEHLER: ", what, ": Zone ", found, " statt ", wanted
            failures = failures + 1
        end if
    end subroutine expect_window

    function tick(now) result(found)
        integer(c_int64_t), intent(in) :: now
        integer :: found

        found = frame_tick(now)
    end function tick

    subroutine note(x, y)
        real(c_float), intent(in) :: x, y

        real(c_float) :: ignored

        ignored = frame_note_pointer(x, y)
    end subroutine note

    subroutine callback(what, x, y, wanted, data)
        character(len=*), intent(in) :: what
        integer, intent(in) :: x, y
        integer(c_int), intent(in) :: wanted
        type(c_ptr), intent(in), optional :: data

        type(sdl_point) :: point
        type(c_ptr) :: payload
        integer(c_int) :: found

        point%x = int(x, c_int)
        point%y = int(y, c_int)
        payload = c_null_ptr
        if (present(data)) payload = data
        found = frame_hit_test(c_null_ptr, point, payload)
        if (found /= wanted) then
            print '(3a, i0, a, i0)', "FEHLER: ", what, ": Rückruf ", found, " statt ", wanted
            failures = failures + 1
        end if
    end subroutine callback

    subroutine check(what, condition)
        character(len=*), intent(in) :: what
        logical, intent(in) :: condition

        if (.not. condition) then
            print '(2a)', "FEHLER: ", what
            failures = failures + 1
        end if
    end subroutine check

end program window_frame_check
