! Area: gui
! Richtungsfälle eines Menüs (Tasten und Gamepad), Fokusbereiche, Stapel, modale Bereiche und Tastenmeldungen.
program ui_focus_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements
    use :: ui_focus_data
    use :: ui_focus
    use :: ui_pointer_data
    use :: ui_layout_data, only: LAYOUT_SCROLL
    implicit none
    type(element_store) :: tree
    integer :: root, start, disabled, volume, shadows, row, left, right, scope, child, modal, inner, saved, replacement
    integer :: modal_dialog, dialog_inner
    integer :: modal_menu, menu_panel, menu_field, search_dialog, search_button
    integer :: i, before_count
    logical :: ok, keys(0:511), previous(0:511), pad(0:31), pad_previous(0:31), repeats(0:511)
    real(c_float) :: stick(0:5)

    call tree%init(64)
    root = node(-1, [0., 0., 220., 316.4], 0)
    ! Gegenüber test_gui um 550/221.8 verschoben, mit denselben Abständen und Größen.
    start = node(root, [0., 50., 180., 34.], UI_FOCUSABLE)
    disabled = node(root, [0., 94., 180., 34.], UI_FOCUSABLE)
    tree%pointer%flags(tree%resolve(disabled)) = UI_DISABLED
    call tree%note_focus_change()
    volume = node(root, [0., 138., 180., 24.], UI_FOCUSABLE)
    shadows = node(root, [0., 172., 180., 24.], UI_FOCUSABLE)
    row = node(root, [0., 206., 74., 34.], 0)
    left = node(row, [0., 206., 32., 34.], UI_FOCUSABLE)
    right = node(row, [42., 206., 32., 34.], UI_FOCUSABLE)
    ! Freigeben behält den Bereich und sucht kein neues Ziel; ein neuer Fokus hebt das auf.
    call focus_prepare(tree)
    ok = focus_set(tree, volume)
    call focus_release(tree)
    call focus_prepare(tree)
    call expect(-1, 'Freigeben: kein Fokus, auch nach focus_prepare')
    call require(tree%focus%active == root, 'Freigeben: Bereich bleibt')
    ok = focus_set(tree, volume)
    call require(.not. tree%focus%scope_only, 'neuer Fokus hebt das Freigeben auf')
    ok = focus_set(tree, -1)
    tree%focus%active = -1
    call focus_prepare(tree)
    call focus_toward(tree, UI_DOWN)
    call expect(start, 'Ohne Fokus das erste Element')
    call focus_toward(tree, UI_DOWN)
    call expect(volume, 'Deaktiviertes Element überspringen')
    call focus_toward(tree, UI_DOWN)
    call expect(shadows, 'Zum Schalter')
    call focus_toward(tree, UI_DOWN)
    call expect(right, 'Mittenabstand wählt rechts in der Zeile')
    call focus_toward(tree, UI_RIGHT)
    call expect(right, 'Kein Nachbar: Fokus bleibt')
    call focus_toward(tree, UI_LEFT)
    call expect(left, 'Links zum Nachbarn')
    call focus_toward(tree, UI_UP)
    call expect(shadows, 'Nach oben zum Schalter')
    call focus_tab(tree, 1)
    call expect(left, 'Tab in Vorordnung')
    call focus_tab(tree, -1)
    call focus_tab(tree, -1)
    call expect(volume, 'Umschalt-Tab rückwärts')
    ok = focus_set(tree, right)
    call focus_tab(tree, 1)
    call expect(start, 'Tab läuft um')
    tree%focus%neighbors(UI_DOWN, tree%resolve(start)) = right
    call focus_toward(tree, UI_DOWN)
    call expect(right, 'Ausdrücklicher Nachbar gewinnt')
    tree%focus%neighbors(UI_DOWN, tree%resolve(start)) = disabled
    ok = focus_set(tree, start)
    call focus_toward(tree, UI_DOWN)
    call expect(volume, 'Ungültiger Nachbar fällt auf Geometrie zurück')

    scope = node(root, [200., 0., 100., 100.], UI_FOCUS_SCOPE)
    child = node(scope, [210., 0., 30., 30.], UI_FOCUSABLE)
    call focus_prepare(tree)
    ok = focus_set(tree, right)
    call focus_tab(tree, 1)
    call expect(start, 'Tab verlässt den Bereich nicht')
    call focus_cycle_scope(tree, 1)
    call expect(child, 'Strg-Tab wechselt Bereich')
    call focus_tab(tree, -1)
    call expect(child, 'Einzelner Eintrag läuft auf sich selbst um')
    call focus_cycle_scope(tree, -1)
    call expect(start, 'Bereich merkt vorheriges Ziel')
    ok = focus_push(tree, scope, .false.)
    call require(ok, 'Bereich auf Stapel')
    call expect(child, 'Stapel nimmt Fokus')
    call focus_cycle_scope(tree, 1)
    call expect(child, 'Strg-Tab bleibt im Stapelrand')
    call focus_pop(tree)
    call expect(start, 'Pop stellt Fokus wieder her')

    modal = node(-1, [0., 0., 100., 100.], 0)
    inner = node(modal, [0., 0., 20., 20.], UI_FOCUSABLE)
    tree%pointer%flags(tree%resolve(modal)) = UI_MODAL
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(inner, 'Modal öffnet automatisch')
    ok = focus_set(tree, start)
    call require(.not. ok, 'Modal weist fremden Fokus ab')
    saved = node(modal, [0., 30., 20., 20.], 0)
    tree%pointer%flags(tree%resolve(saved)) = UI_MODAL
    call tree%note_focus_change()
    replacement = node(saved, [0., 30., 20., 20.], UI_FOCUSABLE)
    call focus_prepare(tree)
    call expect(replacement, 'Verschachtelte Modalregion')
    call tree%remove(saved)
    call focus_prepare(tree)
    call expect(inner, 'Entfernen stellt unteren Modalbereich wieder her')
    ! Ein Dialog über einem Menü (andere Wurzel, gleiche Ebene): Schließt das Menü, behält der Dialog den Fokus; sonst
    ! nähme das Schließen gültige Bereiche darüber mit.
    modal_dialog = node(-1, [300., 0., 100., 100.], 0)
    dialog_inner = node(modal_dialog, [310., 0., 20., 20.], UI_FOCUSABLE)
    tree%pointer%flags(tree%resolve(modal_dialog)) = UI_MODAL
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(dialog_inner, 'Dialog über dem Menü bekommt den Fokus')
    call tree%remove(modal)
    call focus_prepare(tree)
    call expect(dialog_inner, 'Menü schließt: gültiger Bereich darüber behält den Fokus')
    tree%layout%hidden(tree%resolve(modal_dialog)) = .true.
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(start, 'Schließt der Dialog, kehrt der ursprüngliche Fokus zurück')
    call tree%remove(modal_dialog)
    ! Ein echtes Suchmenü: modaler Hintergrund, darin ein Panel mit eigenem Fokusbereich. Der Dialog, den das Panel
    ! öffnet, merkt sich das Panel (nicht die modale Region) als Rückkehrbereich; es liegt innerhalb des Suchmenüs.
    modal_menu = node(-1, [0., 0., 100., 100.], 0)
    tree%pointer%flags(tree%resolve(modal_menu)) = UI_MODAL
    menu_panel = node(modal_menu, [0., 0., 80., 60.], UI_FOCUS_SCOPE)
    menu_field = node(menu_panel, [0., 0., 80., 20.], UI_FOCUSABLE)
    call tree%note_focus_change()
    ok = focus_set(tree, shadows)
    call focus_prepare(tree)
    call expect(menu_field, 'Suchmenü nimmt den Fokus')
    search_dialog = node(-1, [300., 0., 100., 100.], 0)
    search_button = node(search_dialog, [310., 0., 20., 20.], UI_FOCUSABLE)
    tree%pointer%flags(tree%resolve(search_dialog)) = UI_MODAL
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(search_button, 'Dialog aus dem Suchmenü bekommt den Fokus')
    call tree%remove(modal_menu)
    call focus_prepare(tree)
    call expect(search_button, 'Suchmenü entfernt: Dialog behält den Fokus')
    tree%layout%hidden(tree%resolve(search_dialog)) = .true.
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(shadows, 'Dialog schließt: Fokus beim Auslöser statt beim entfernten Panel')
    call tree%remove(search_dialog)
    ! Dasselbe, wenn das Suchmenü nur verborgen wird: Das Panel lebt, ist aber nicht erreichbar. Ohne die Vererbung
    ! bliebe der gemerkte Bereich beim verborgenen Panel und der Fokus verschwände.
    modal_menu = node(-1, [0., 0., 100., 100.], 0)
    tree%pointer%flags(tree%resolve(modal_menu)) = UI_MODAL
    menu_panel = node(modal_menu, [0., 0., 80., 60.], UI_FOCUS_SCOPE)
    menu_field = node(menu_panel, [0., 0., 80., 20.], UI_FOCUSABLE)
    call tree%note_focus_change()
    ok = focus_set(tree, shadows)
    call focus_prepare(tree)
    call expect(menu_field, 'Verborgenes Suchmenü: Feld bekommt den Fokus')
    search_dialog = node(-1, [300., 0., 100., 100.], 0)
    search_button = node(search_dialog, [310., 0., 20., 20.], UI_FOCUSABLE)
    tree%pointer%flags(tree%resolve(search_dialog)) = UI_MODAL
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(search_button, 'Dialog über dem verborgenen Suchmenü')
    tree%layout%hidden(tree%resolve(modal_menu)) = .true.
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(search_button, 'Verborgenes Suchmenü lässt den Dialog stehen')
    tree%layout%hidden(tree%resolve(search_dialog)) = .true.
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(shadows, 'Dialog schließt: Fokus beim Auslöser statt fokuslos')
    call tree%remove(search_dialog)
    call tree%remove(modal_menu)
    ok = focus_set(tree, volume)
    call tree%remove(volume)
    replacement = node(root, [0., 138., 180., 24.], UI_FOCUSABLE)
    call focus_prepare(tree)
    call expect(start, 'Entferntes Ziel: erstes Element, keine neue Generation am alten Platz')
    call require(tree%resolve(volume) == 0, 'Alte Generation bleibt ungültig')
    tree%layout%hidden(tree%resolve(start)) = .true.
    call tree%note_focus_change()
    call focus_prepare(tree)
    call expect(shadows, 'Verstecktes Ziel: erstes gültiges Element')
    tree%layout%hidden(tree%resolve(start)) = .false.
    call tree%note_focus_change()

    ! Ein Regler mit UI_TAKES_ARROWS nimmt die Pfeile selbst: Sie kommen als key, statt zu navigieren.
    tree%focus%flags(tree%resolve(replacement)) = UI_FOCUSABLE + UI_TAKES_ARROWS
    call tree%note_focus_change()
    ok = focus_set(tree, replacement)
    keys = .false.
    previous = .false.
    pad = .false.
    pad_previous = .false.
    stick = 0
    keys(79) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call expect(replacement, 'takes-arrows behält Fokus')
    call require(tree%pointer%event_count == 1, 'Genau ein Pfeilereignis')
    call require(tree%pointer%events(1)%kind == UI_KEY_EVENT, 'Pfeil ist key')
    call require(tree%pointer%events(1)%key == 79, 'Richtung unverändert')
    keys = .false.
    stick(0) = 0.8_c_float
    tree%focus%delay = 3
    tree%focus%interval = 2
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%pointer%event_count == 1, 'Stick sofort')
    do i = 1, 2
        call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    end do
    call require(tree%pointer%event_count == 1, 'Stick wartet Verzögerung')
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%pointer%event_count == 2, 'Stick wiederholt nach Verzögerung')
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%pointer%event_count == 2, 'Stick wartet Takt')
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%pointer%event_count == 3, 'Stick wiederholt im Takt')
    stick(0) = -0.8_c_float
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%pointer%event_count == 4, 'Richtungswechsel sofort')
    before_count = tree%pointer%event_count
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .true.)
    call require(tree%pointer%event_count == before_count, 'Freie Kamera nimmt keine Taste')

    stick = 0
    tree%pointer%event_count = 1
    tree%pointer%events(1) = pointer_event()
    tree%pointer%events(1)%kind = UI_PRESS
    tree%pointer%events(1)%target = left
    tree%pointer%events(1)%button = 1
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call expect(left, 'Linker Druck gibt Fokus')
    call require(iand(tree%pointer%state(tree%resolve(row)), UI_FOCUS_WITHIN) /= 0, 'Fokuszustand am Vorfahren')

    ! Wiederholung und Loslassen nur für ein Ziel mit key-events; das Fokusziel ist hier left.
    keys = .false.
    previous = .false.
    repeats = .false.
    stick = 0
    keys(30) = .true.
    previous(30) = .true.
    repeats(30) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false., repeats)
    call require(tree%pointer%event_count == 0, 'Ohne key-events keine Wiederholung')
    keys(30) = .false.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false., repeats)
    call require(tree%pointer%event_count == 0, 'Ohne key-events kein Loslassen')
    tree%focus%flags(tree%resolve(left)) = ior(UI_FOCUSABLE, UI_KEY_EVENTS)
    call tree%note_focus_change()
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false., repeats)
    call require(tree%pointer%event_count == 1, 'Loslassen: ein Ereignis (Wiederholung der losgelassenen Taste zählt nicht)')
    call require(tree%pointer%events(1)%kind == UI_KEY_UP_EVENT, 'Loslassen ist key-up')
    call require(tree%pointer%events(1)%key == 30 .and. tree%pointer%events(1)%mods == 0, 'key-up: Taste, mods')
    call require(tree%pointer%events(1)%target == left, 'key-up am Fokusziel')
    keys(30) = .true.
    keys(225) = .true.
    previous(225) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false., repeats)
    call require(tree%pointer%event_count == 1, 'Wiederholung: ein Ereignis')
    call require(tree%pointer%events(1)%kind == UI_KEY_REPEAT_EVENT, 'Wiederholung ist key-repeat')
    call require(tree%pointer%events(1)%key == 30 .and. tree%pointer%events(1)%mods == 2, 'key-repeat: Taste, mods')
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%pointer%event_count == 0, 'Ohne Angabe repeats keine Wiederholung')
    repeats(60) = .true.
    keys(60) = .true.
    previous(60) = .true.
    repeats(30) = .false.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false., repeats)
    call require(tree%pointer%event_count == 0, 'F-Tasten gehören der Entwicklung')
    repeats(30) = .true.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .true., repeats)
    call require(tree%pointer%event_count == 0, 'Freie Kamera: keine Wiederholung')
    tree%focus%flags(tree%resolve(left)) = UI_FOCUSABLE
    call tree%note_focus_change()
    keys = .false.
    previous = .false.

    ! Code-Hilfe: takes-tab behält den Fokus und meldet Tab als key 43; ohne das Bit wechselt Tab das Ziel, Strg+Tab
    ! wechselt den Bereich auch mit dem Bit.
    tree%focus%flags(tree%resolve(left)) = ior(UI_FOCUSABLE, UI_TAKES_TAB)
    call tree%note_focus_change()
    keys(43) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call expect(left, 'takes-tab behält den Fokus')
    call require(tree%pointer%event_count == 1, 'takes-tab: genau ein Ereignis')
    call require(tree%pointer%events(1)%kind == UI_KEY_EVENT .and. tree%pointer%events(1)%key == 43, &
                 'takes-tab: Tab ist key 43')
    call require(tree%pointer%events(1)%target == left, 'takes-tab: am Fokusziel')
    call require(iand(tree%pointer%consumed, UI_KEY_MASK) /= 0, 'takes-tab: Taste verbraucht')
    keys(43) = .false.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    ! Umschalt+Tab ebenso als key 43 (mit Umschalter), Alt+Tab nicht.
    keys(43) = .true.
    keys(225) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call expect(left, 'takes-tab: Umschalt+Tab behält den Fokus')
    call require(any(tree%pointer%events(1:tree%pointer%event_count)%key == 43 .and. &
                     tree%pointer%events(1:tree%pointer%event_count)%mods == 2), 'takes-tab: Umschalt+Tab ist key 43')
    keys = .false.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    keys(43) = .true.
    keys(226) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%focus%current /= left, 'takes-tab: Alt+Tab wechselt den Fokus')
    keys = .false.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    ok = focus_set(tree, left)
    tree%focus%flags(tree%resolve(left)) = UI_FOCUSABLE
    call tree%note_focus_change()
    keys(43) = .true.
    tree%pointer%event_count = 0
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    call require(tree%focus%current /= left, 'ohne takes-tab wechselt Tab den Fokus')
    call require(tree%pointer%event_count == 0 .or. all(tree%pointer%events(1:tree%pointer%event_count)%kind /= &
                 UI_KEY_EVENT), 'ohne takes-tab kein key 43')
    keys = .false.
    call focus_step(tree, keys, previous, pad, pad_previous, stick, .false.)
    ok = focus_set(tree, left)
    keys = .false.
    previous = .false.

    scope = tree%create(-1, ELEMENT_FREE, OWNER_WINDOW)
    child = tree%create(scope, ELEMENT_FREE, OWNER_WINDOW)
    tree%layout%mode(tree%resolve(scope)) = LAYOUT_SCROLL
    tree%rect(:, tree%resolve(scope)) = [0., 0., 100., 100.]
    tree%layout%content(:, tree%resolve(scope)) = [100., 300.]
    tree%rect(:, tree%resolve(child)) = [0., 240., 20., 20.]
    tree%focus%flags(tree%resolve(child)) = UI_FOCUSABLE
    call tree%note_focus_change()
    call focus_prepare(tree)
    ok = focus_set(tree, child)
    call require(abs(tree%layout%scroll(2, tree%resolve(scope)) - 160) < 1e-5, 'Fokus rollt ins Bild')
    call tree%clear_world()
    call focus_prepare(tree)
    call expect(child, 'Fensterfokus übersteht Weltleeren')
    call tree%remove(scope)
    call focus_prepare(tree)
    call expect(-1, 'Leerer Speicher ohne Fokus')
    print '(a)', 'ui_focus_check: alle Prüfungen bestanden'
contains
    integer function node(parent, rect, flags) result(handle)
        integer, intent(in) :: parent, flags
        real(c_float), intent(in) :: rect(4)
        integer :: s
        handle = tree%create(parent, ELEMENT_FREE, OWNER_WORLD)
        s = tree%resolve(handle)
        tree%rect(:, s) = rect
        tree%focus%flags(s) = flags
        call tree%note_focus_change()
    end function
    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: message
        if (condition) return
        print '(a)', 'FEHLER: '//message
        error stop 1
    end subroutine
    subroutine expect(handle, message)
        integer, intent(in) :: handle
        character(len=*), intent(in) :: message
        call require(tree%focus%current == handle, message)
    end subroutine
end program
