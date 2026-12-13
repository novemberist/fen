! Area: gui
! Ausrechenbare Treffer und Schrittfolgen, ohne Fenster oder Skriptlaufzeit.
program ui_pointer_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: elements
    use :: ui_pointer_data
    use :: ui_pointer
    use :: ui_layout_data, only: LAYOUT_SCROLL
    implicit none
    type(element_store) :: tree
    integer :: root, a, b, outside, modal, top, s, old, fresh
    logical :: buttons(UI_BUTTONS), ok
    integer :: clicks(UI_BUTTONS)
    real(c_float) :: point(2), motion(2), wheel(2)
    call tree%init(32)
    root = make(-1, [0., 0., 100., 100.], 0)
    a = make(root, [10., 10., 50., 50.], UI_HIT + UI_DRAG)
    b = make(root, [20., 20., 50., 50.], UI_HIT + UI_DROP)
    outside = make(a, [150., 10., 20., 20.], UI_HIT)
    call tree%preorder()
    call hit([30., 30.], b, 'späteres Geschwister oben')
    call hit([155., 15.], outside, 'Kind außerhalb freier Eltern')
    tree%pointer%flags(tree%resolve(b)) = 0
    call hit([30., 30.], a, 'durchlässiges Element')
    tree%pointer%flags(tree%resolve(a)) = UI_IGNORE
    call hit([155., 15.], -1, 'ignorierter Teilbaum')
    tree%pointer%flags(tree%resolve(a)) = UI_DISABLED
    call hit([30., 30.], -1, 'deaktivierter Teilbaum')
    tree%pointer%flags(tree%resolve(a)) = UI_HIT + UI_DRAG
    tree%layout%hidden(tree%resolve(root)) = .true.
    call hit([30., 30.], -1, 'ausgeblendete Wurzel')
    tree%layout%hidden(tree%resolve(root)) = .false.
    s = tree%resolve(root)
    tree%layout%mode(s) = LAYOUT_SCROLL
    tree%dirty = .true.
    tree%layout%content(:, s) = [200., 200.]
    tree%layout%scroll(:, s) = [10., 0.]
    call hit([5., 15.], a, 'Bildlauf verschiebt Treffer')
    call hit([145., 15.], -1, 'Ausschnitt sperrt herausragendes Kind')
    modal = make(-1, [300., 300., 50., 50.], UI_MODAL + UI_HIT)
    call hit([30., 30.], -1, 'modal sperrt außerhalb')
    call hit([310., 310.], modal, 'modal selbst')
    top = make(-1, [0., 0., 50., 50.], UI_HIT)
    call hit([30., 30.], top, 'Wurzel über Modalbereich')
    tree%layer(tree%resolve(modal)) = 7
    call hit([30., 30.], -1, 'Ebene schlägt Anlegefolge')
    call tree%remove(modal)
    call tree%remove(top)
    tree%layout%mode(s) = 0
    tree%dirty = .true.
    tree%layout%scroll(:, s) = 0
    point = [15., 15.]
    motion = 0
    wheel = 0
    buttons = .false.
    clicks = 0
    call tick()
    call require(has(UI_ENTER, a), 'Eintritt')
    ! SELECTED gehört dem Skript und überlebt den Zeigerschritt auch unter dem Zeiger; sonst verschwände eine
    ! ausgewählte Zeile unter dem Zeiger aus dem Bild.
    tree%pointer%state(tree%resolve(a)) = ior(tree%pointer%state(tree%resolve(a)), UI_SELECTED)
    call tick()
    call require(tree%pointer%state(tree%resolve(a)) == UI_HOVER + UI_SELECTED, 'Auswahl überlebt den Hover')
    buttons(1) = .true.
    call tick()
    call require(has(UI_PRESS, a), 'Drücken')
    call require(iand(tree%pointer%state(tree%resolve(a)), UI_PRESSED) /= 0, 'gedrückter Zustand')
    motion = [3., 0.]
    call tick()
    call require(has(UI_HOLD, a) .and. .not. has(UI_DRAG_START, a), 'unter vier Pixeln halten')
    motion = [1., 0.]
    call tick()
    call require(has(UI_DRAG_START, a), 'genau vier Pixel beginnen Ziehen')
    call require(tree%pointer%captured(1) == a, 'Fang')
    tree%pointer%flags(tree%resolve(b)) = UI_HIT + UI_DROP
    point = [30., 30.]
    motion = [15., 15.]
    call tick()
    call require(has(UI_DRAG_MOVE, a), 'Bewegung geht zur Quelle')
    call require(iand(tree%pointer%state(tree%resolve(b)), UI_DRAG_OVER) /= 0, 'Ablagezustand')
    buttons = .false.
    motion = 0
    call tick()
    call require(has(UI_DRAG_END, a) .and. has(UI_DROP_EVENT, b), 'Ablegen')
    call require(.not. has(UI_CLICK, a), 'Ziehen erzeugt keinen Klick')
    call require(tree%pointer%captured(1) == -1, 'Fang gelöst')
    buttons(1) = .true.
    call tick()
    buttons(1) = .false.
    call tick()
    call require(has(UI_CLICK, b) .and. .not. has(UI_DOUBLE_CLICK, b), 'erster Klick')
    buttons(1) = .true.
    call tick()
    buttons(1) = .false.
    call tick()
    call require(has(UI_DOUBLE_CLICK, b), 'Doppelklick im Schrittweg')
    ! Native Klickzahl darf einen Klick auf einem anderen Element nicht zum Doppelklick machen.
    point = [15., 15.]
    buttons(1) = .true.
    clicks(1) = 2
    call tick()
    clicks = 0
    buttons = .false.
    call tick()
    call require(.not. has(UI_DOUBLE_CLICK, a), 'Doppelklick braucht dasselbe Ziel')
    buttons(1) = .true.
    call tick()
    old = a
    call tree%remove(a)
    fresh = make(root, [10., 10., 50., 50.], UI_HIT)
    call tick()
    call require(has(UI_CANCEL, old), 'Entfernen bricht Halten ab')
    call require(.not. has(UI_PRESS, fresh), 'Wiedervergabe erbt keinen Druck')
    buttons = .false.
    call tick()
    call require(.not. has(UI_CLICK, fresh), 'Wiedervergabe erbt keinen Klick')
    tree%layout%mode(s) = LAYOUT_SCROLL
    tree%pointer%flags(s) = UI_HIT
    tree%layout%content(:, s) = [200., 300.]
    tree%dirty = .true.
    wheel = [-1., -2.]
    call tick()
    call require(all(tree%layout%scroll(:, s) == [40., 80.]), 'Rad rollt beide Achsen')
    call require(iand(tree%pointer%consumed, UI_WHEEL_MASK) /= 0, 'Radverbrauch')
    wheel = 0
    modal = make(root, [300., 300., 50., 50.], UI_MODAL)
    call hit([15., 15.], -1, 'modales Kind sperrt Geschwister')
    call tick()
    call require(tree%pointer%consumed == 15, 'Modalmaske')
    call tree%remove(modal)
    ! Reihenfolge lässt sich über die vorhandene Wurzelverkettung ändern.
    top = make(-1, [0., 0., 100., 100.], UI_HIT)
    ok = tree%reparent(root, -1, -1)
    call require(ok, 'Wurzel nach vorn')
    call hit([90., 90.], root, 'Fensterstapel folgt Verkettung')
    ! Queue-Grenze und leeres Verhalten: dieser Schritt muss die alte Liste ersetzen.
    call tree%clear_world()
    call tick()
    call require(tree%pointer%consumed == 0, 'leere Oberfläche verbraucht nichts')
    call tick()
    call require(tree%pointer%event_count == 0, 'Warteschlange gilt genau einen Schritt')
    root = make(-1, [0., 0., 100., 100.], UI_HIT)
    a = make(root, [0., 0., 100., 100.], UI_HIT)
    s = tree%resolve(root)
    tree%layout%mode(s) = LAYOUT_SCROLL
    tree%layout%content(:, s) = [300., 300.]
    tree%layout%mode(tree%resolve(a)) = LAYOUT_SCROLL
    tree%layout%content(:, tree%resolve(a)) = [100., 200.]
    tree%dirty = .true.
    point = [10., 10.]
    wheel = [-1., -1.]
    call tick()
    call require(all(tree%layout%scroll(:, tree%resolve(a)) == [0., 40.]), 'innere Achse rollt zuerst')
    call require(all(tree%layout%scroll(:, s) == [40., 0.]), 'blockierte Achse geht an äußeren Bereich')
    wheel = 0
    buttons(1) = .true.
    call tick()
    call require(has(UI_PRESS, a), 'Druck vor Modalöffnung')
    modal = make(-1, [300., 300., 10., 10.], UI_MODAL)
    call tick()
    call require(has(UI_CANCEL, a), 'Modalöffnung bricht Hintergrunddruck ab')
    call tree%remove(modal)
    buttons = .false.
    call tick()
    call require(.not. has(UI_CLICK, a), 'Modalabbruch erzeugt später keinen Klick')
    call tree%clear_world()
    root = make(-1, [0., 0., 100., 100.], 0)
    tree%layout%mode(tree%resolve(root)) = LAYOUT_SCROLL
    tree%layout%content(:, tree%resolve(root)) = [300., 300.]
    wheel = [-1., -1.]
    call tick()
    call require(tree%pointer%consumed == 0, 'ohne neue Angaben bleibt Scroll passiv')
    call require(all(tree%layout%scroll(:, tree%resolve(root)) == 0), 'passives Layout wird nicht gerollt')
    print '(a)', 'ui_pointer_check: alle Prüfungen bestanden'
contains
    integer function make(parent, rect, flags) result(handle)
        integer, intent(in) :: parent, flags
        real(c_float), intent(in) :: rect(4)
        integer :: slot
        handle = tree%create(parent, ELEMENT_FREE, OWNER_WORLD)
        slot = tree%resolve(handle)
        tree%rect(:, slot) = rect
        tree%pointer%flags(slot) = flags
    end function
    subroutine require(condition, message)
        logical, intent(in) :: condition
        character(*), intent(in) :: message
        if (condition) return
        print '(2a)', 'FEHLER: ', message
        error stop 1
    end subroutine
    subroutine hit(at, expected, message)
        real(c_float), intent(in) :: at(2)
        integer, intent(in) :: expected
        character(*), intent(in) :: message
        call pointer_prepare(tree)
        call require(pointer_hit(tree, at) == expected, message)
    end subroutine
    subroutine tick()
        call pointer_step(tree, point, motion, 1.0_c_float, buttons, clicks, wheel, .false.)
    end subroutine
    logical function has(kind, target)
        integer, intent(in) :: kind, target
        integer :: j
        has = .false.
        do j = 1, tree%pointer%event_count
            if (tree%pointer%events(j)%kind /= kind) cycle
            if (tree%pointer%events(j)%target == target) has = .true.
        end do
    end function
end program
