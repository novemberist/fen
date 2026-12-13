! Flacher Elementspeicher ohne Grafik: Verkettung als Wahrheit, Vorordnung als abgeleitete dichte Folge.
! Plätze sind intern ab 1 (0: keiner), nach außen gelten ausschließlich Kennungen aus Platz und Generation.
module elements
    use, intrinsic :: iso_c_binding, only: c_float
    use :: runtime_limits, only: limit_miss
    use :: ui_layout_data, only: layout_arrays, LAYOUT_SCROLL
    use :: ui_pointer_data, only: pointer_arrays
    use :: ui_focus_data, only: focus_arrays
    use :: ui_text_data, only: text_edit_arrays
    use :: ui_style_data, only: style_store, style_arrays
    use :: ui_cells_data, only: cells_store
    implicit none
    private
    public :: element_store, OWNER_WORLD, OWNER_WINDOW, ELEMENT_FREE, ELEMENT_BOX, ELEMENT_TEXT, ELEMENT_DRAWING
    public :: ELEMENT_VIEWPORT, ELEMENT_CELLS
    integer, parameter :: OWNER_WORLD = 0, OWNER_WINDOW = 1
    integer, parameter :: ELEMENT_FREE = 0, ELEMENT_BOX = 1, ELEMENT_TEXT = 2, ELEMENT_DRAWING = 3
    ! Ansicht der Szene im Rechteck. Wie free ohne eigenes Aussehen; sein Rechteck zeigt das Hauptbild, und
    ! Kinder liegen über der Szene. Die Kamera dafür lebt im Engine-Zustand (engine_world), nicht hier.
    integer, parameter :: ELEMENT_VIEWPORT = 4
    ! Zellraster. Sein Rechteck ist die sichtbare Fläche, der Inhalt steht in cells (ui_cells_data.f90); die
    ! Zeichenliste gibt ihm einen eigenen Abschnitt.
    integer, parameter :: ELEMENT_CELLS = 5
    integer, parameter :: ELEMENT_CAPACITY = 65536
    integer, parameter :: SLOT_BITS = 17, SLOT_LIMIT = 2**SLOT_BITS, LAST_GENERATION = 2**(30-SLOT_BITS)-1

    type :: element_store
        type(layout_arrays) :: layout
        type(pointer_arrays) :: pointer
        type(focus_arrays) :: focus
        type(text_edit_arrays) :: text_edit
        type(style_store) :: styles
        type(style_arrays) :: style
        type(cells_store) :: cells
        integer :: capacity = 0, used = 0, count = 0, free_count = 0
        integer :: first_root = 0, last_root = 0, root_count = 0
        ! Änderungszähler für die Vorbereitung von Fokus und Zeiger: revision zählt alles, was Zeiger oder Fokus
        ! betrifft (inklusive Rechteck und Layoutlauf); focus_revision nur, wovon die Fokusvorbereitung abhängt. Sonst
        ! ginge jede Abfrage von focused-element über den ganzen Baum.
        integer :: revision = 0, focus_revision = 0, focus_prepared_revision = -1, pointer_prepared_revision = -1
        ! Zahl der wirklich gelaufenen Vorbereitungen (für den Abzug).
        integer :: focus_prepares = 0, pointer_prepares = 0
        logical :: dirty = .false., paint_order_dirty = .false.
        logical, allocatable :: alive(:)
        integer, allocatable :: generation(:), free_slots(:)
        integer, allocatable :: parent(:), first_child(:), last_child(:), next_sibling(:), prev_sibling(:)
        integer, allocatable :: order(:), position(:), subtree_end(:), depth(:), root(:), roots(:)
        integer, allocatable :: kind(:), owner(:), visual(:), layer(:)
        real(c_float), allocatable :: rect(:, :)
        ! Barrierefreiheit: Faktor der Textgröße aller Textelemente (ui-text-scale, Vorgabe 1). Layout, Zeichenliste und
        ! Schreibmarke lesen die gezeigte Größe über shown_size; layout%size bleibt die Angabe von Rolle oder Skript.
        ! Mit 1 wird nichts multipliziert.
        real(c_float) :: text_scale = 1.0_c_float
    contains
        procedure :: init
        procedure :: note_change
        procedure :: note_focus_change
        procedure :: create
        procedure :: resolve
        procedure :: handle_of
        procedure :: reparent
        procedure :: remove
        procedure :: preorder
        procedure :: clear_world
        procedure :: invalidate
        procedure :: shown_size
        procedure :: set_text_scale
    end type element_store
contains
    ! Einmalige Kapazität; init nach dem ersten Gebrauch lässt Adressen und Kennungen unverändert.
    subroutine init(self, capacity)
        class(element_store), intent(inout) :: self
        integer, intent(in), optional :: capacity
        integer :: n
        if (self%capacity /= 0) return
        n = ELEMENT_CAPACITY
        if (present(capacity)) n = max(1, min(capacity, SLOT_LIMIT))
        self%capacity = n
        call self%layout%init(n)
        call self%pointer%init(n)
        call self%focus%init(n)
        call self%text_edit%init(n)
        call self%styles%init(n)
        call self%style%init(n)
        call self%cells%init(n)
        allocate(self%alive(n), self%generation(n), self%free_slots(n))
        allocate(self%parent(n), self%first_child(n), self%last_child(n), self%next_sibling(n), self%prev_sibling(n))
        allocate(self%order(n), self%position(n), self%subtree_end(n), self%depth(n), self%root(n), self%roots(n))
        allocate(self%kind(n), self%owner(n), self%visual(n), self%layer(n), self%rect(4,n))
        self%alive = .false.
        self%generation = 0
        self%parent = 0
        self%first_child = 0
        self%last_child = 0
        self%next_sibling = 0
        self%prev_sibling = 0
        self%position = 0
        self%subtree_end = 0
        self%depth = 0
        self%root = 0
        self%kind = ELEMENT_FREE
        self%owner = OWNER_WORLD
        self%visual = -1
        self%layer = 0
        self%rect = 0.0_c_float
    end subroutine init

    ! Jede Änderung, die die Zeigervorbereitung betrifft (Struktur, Flags, hidden, Rechteck, Schrift, Fokus,
    ! Layoutlauf), meldet sich hier. Der Zähler läuft als Ganzzahl; ein Überlauf nach 2^31 Änderungen ist
    ! unerreichbar, und selbst dann kostet ein Vergleich nur eine überflüssige Vorbereitung.
    subroutine note_change(self)
        class(element_store), intent(inout) :: self
        self%revision = self%revision + 1
    end subroutine note_change

    ! Änderungen, von denen die Fokusvorbereitung abhängt (Struktur, Fokusflags, hidden, Fokus). Reine Rechteck- und
    ! Layoutänderungen zählen nur für revision: focused-element muss dann nicht neu vorbereiten (beim Ziehen bereitete
    ! es sonst nach jedem der etwa sechs Layoutläufe je Schritt neu vor).
    subroutine note_focus_change(self)
        class(element_store), intent(inout) :: self
        self%revision = self%revision + 1
        self%focus_revision = self%focus_revision + 1
    end subroutine note_focus_change

    pure integer function handle_of(self, slot) result(handle)
        class(element_store), intent(in) :: self
        integer, intent(in) :: slot
        handle = -1
        if (slot < 1 .or. slot > self%used) return
        if (.not. self%alive(slot)) return
        handle = slot - 1 + ishft(self%generation(slot), SLOT_BITS)
    end function handle_of

    pure integer function resolve(self, handle) result(slot)
        class(element_store), intent(in) :: self
        integer, intent(in) :: handle
        slot = 0
        if (handle < 0) return
        slot = iand(handle, SLOT_LIMIT-1) + 1
        if (slot > self%used) then
            slot = 0
        else if (.not. self%alive(slot)) then
            slot = 0
        else if (self%handle_of(slot) /= handle) then
            slot = 0
        end if
    end function resolve

    integer function create(self, parent_handle, kind, owner) result(handle)
        class(element_store), intent(inout) :: self
        integer, intent(in) :: parent_handle, kind, owner
        integer :: p, s
        handle = -1
        if (kind < ELEMENT_FREE .or. kind > ELEMENT_CELLS) return
        if (owner /= OWNER_WORLD .and. owner /= OWNER_WINDOW) return
        p = 0
        if (parent_handle /= -1) then
            p = self%resolve(parent_handle)
            if (p == 0) return
        end if
        call self%init()
        if (self%free_count > 0) then
            s = self%free_slots(self%free_count)
            self%free_count = self%free_count - 1
        else
            if (self%used == self%capacity) then
                call limit_miss('Oberflächenelemente', 1, self%capacity)
                return
            end if
            self%used = self%used + 1
            s = self%used
        end if
        self%alive(s) = .true.
        call self%layout%reset(s)
        call self%pointer%reset(s)
        call self%focus%reset(s)
        call self%text_edit%reset(s)
        call self%cells%reset(s)
        if (self%style%role(s) > 0) call self%style%drop_member(s)
        call self%style%reset(s)
        self%kind(s) = kind
        self%owner(s) = owner
        self%layer(s) = 0
        if (p /= 0) then
            self%owner(s) = self%owner(p)
            self%layer(s) = self%layer(p)
        end if
        self%visual(s) = -1
        self%rect(:,s) = 0.0_c_float
        self%first_child(s) = 0
        self%last_child(s) = 0
        call link(self, s, p, 0)
        self%count = self%count + 1
        self%dirty = .true.
        self%paint_order_dirty = .true.
        call self%note_focus_change()
        handle = self%handle_of(s)
    end function create

    ! Einhängen vor before (0: am Ende), auch Wurzeln sind doppelt verkettet.
    subroutine link(self, s, p, before)
        class(element_store), intent(inout) :: self
        integer, intent(in) :: s, p, before
        integer :: previous
        previous = 0
        if (before /= 0) then
            previous = self%prev_sibling(before)
        else if (p == 0) then
            previous = self%last_root
        else
            previous = self%last_child(p)
        end if
        self%parent(s) = p
        self%prev_sibling(s) = previous
        self%next_sibling(s) = before
        if (previous /= 0) then
            self%next_sibling(previous) = s
        else if (p == 0) then
            self%first_root = s
        else
            self%first_child(p) = s
        end if
        if (before /= 0) then
            self%prev_sibling(before) = s
        else if (p == 0) then
            self%last_root = s
        else
            self%last_child(p) = s
        end if
    end subroutine link

    subroutine unlink(self, s)
        class(element_store), intent(inout) :: self
        integer, intent(in) :: s
        integer :: p, previous, following
        p = self%parent(s)
        previous = self%prev_sibling(s)
        following = self%next_sibling(s)
        if (previous /= 0) then
            self%next_sibling(previous) = following
        else if (p == 0) then
            self%first_root = following
        else
            self%first_child(p) = following
        end if
        if (following /= 0) then
            self%prev_sibling(following) = previous
        else if (p == 0) then
            self%last_root = previous
        else
            self%last_child(p) = previous
        end if
    end subroutine unlink

    ! Besitzer dürfen nicht gemischt werden: Umhängen über die Lebensdauergrenze wird atomar abgewiesen.
    logical function reparent(self, handle, parent_handle, before_handle) result(ok)
        class(element_store), intent(inout) :: self
        integer, intent(in) :: handle, parent_handle, before_handle
        integer :: s, p, b, ancestor
        ok = .false.
        s = self%resolve(handle)
        if (s == 0) return
        p = 0
        b = 0
        if (parent_handle /= -1) then
            p = self%resolve(parent_handle)
            if (p == 0) return
            if (self%owner(p) /= self%owner(s)) return
        end if
        if (before_handle /= -1) then
            b = self%resolve(before_handle)
            if (b == 0) return
            if (self%parent(b) /= p .or. b == s) return
        end if
        ancestor = p
        do while (ancestor /= 0)
            if (ancestor == s) return
            ancestor = self%parent(ancestor)
        end do
        call unlink(self, s)
        call link(self, s, p, b)
        self%dirty = .true.
        self%paint_order_dirty = .true.
        call self%note_focus_change()
        ok = .true.
    end function reparent

    ! Iterative Tiefensuche: jeder Knoten wird einmal betreten und einmal verlassen, auch bei tiefen Ketten.
    subroutine preorder(self)
        class(element_store), intent(inout) :: self
        integer :: s, p, n, i_layout
        if (.not. self%dirty) return
        n = 0
        self%root_count = 0
        s = self%first_root
        do while (s /= 0)
            n = n + 1
            self%order(n) = s
            self%position(s) = n
            p = self%parent(s)
            if (p == 0) then
                self%root_count = self%root_count + 1
                self%roots(self%root_count) = s
                self%root(s) = s
                self%depth(s) = 0
                self%layout%scroll_parent(s) = 0
            else
                self%root(s) = self%root(p)
                self%depth(s) = self%depth(p) + 1
                self%layout%scroll_parent(s) = self%layout%scroll_parent(p)
                ! Ein Ausschnitt ohne Bildlauf schneidet wie ein Rollbereich, verschiebt aber nichts
                ! (layout_transform summiert nur die Versätze der Rollbereiche).
                if (self%layout%mode(p) == LAYOUT_SCROLL .or. self%layout%clip(p)) self%layout%scroll_parent(s) = p
            end if
            if (self%first_child(s) /= 0) then
                s = self%first_child(s)
                cycle
            end if
            do
                self%subtree_end(s) = n
                if (self%next_sibling(s) /= 0) then
                    s = self%next_sibling(s)
                    exit
                end if
                s = self%parent(s)
                if (s == 0) exit
            end do
        end do
        self%dirty = .false.
        ! Strukturänderungen können Maße beider alter und neuer Eltern ändern.
        do i_layout = 1, self%root_count
            call self%invalidate(self%roots(i_layout))
        end do
    end subroutine preorder

    ! s ist der erste Knoten, dessen Inhalt sich geändert hat. Änderungen seiner eigenen Größenangaben
    ! beginnen beim Eltern (der Aufrufer markiert s zusätzlich); feste Vorfahren begrenzen die Ausbreitung.
    subroutine invalidate(self, s)
        class(element_store), intent(inout) :: self
        integer, intent(in) :: s
        integer :: p, boundary
        if (s == 0) return
        boundary = s
        do
            if (all(self%layout%fixed(:,boundary) >= 0)) exit
            p = self%parent(boundary)
            if (p == 0) exit
            boundary = p
        end do
        self%layout%pending(boundary) = .true.
        p = boundary
        do while (p /= 0)
            self%layout%path(p) = .true.
            p = self%parent(p)
        end do
        self%layout%dirty = .true.
        call self%note_change()
    end subroutine invalidate

    ! Entfernt rückwärts in Vorordnung; der nächste Platz ist damit die Wurzel des entfernten Teilbaums.
    ! Seine Zeichenmittel räumt der Aufrufer vorher ab (visual hält deren Kennung, niemals deren Platz).
    subroutine remove(self, handle)
        class(element_store), intent(inout) :: self
        integer, intent(in) :: handle
        integer :: s, i, first, last
        s = self%resolve(handle)
        if (s == 0) return
        call self%preorder()
        first = self%position(s)
        last = self%subtree_end(s)
        call unlink(self, s)
        do i = last, first, -1
            s = self%order(i)
            self%alive(s) = .false.
            self%visual(s) = -1
            call self%text_edit%reset(s)
            call self%cells%reset(s)
            if (self%style%role(s) > 0) call self%style%drop_member(s)
            call self%style%reset(s)
            self%generation(s) = self%generation(s) + 1
            if (self%generation(s) <= LAST_GENERATION) then
                self%free_count = self%free_count + 1
                self%free_slots(self%free_count) = s
            end if
        end do
        self%count = self%count - (last-first+1)
        self%dirty = .true.
        self%paint_order_dirty = .true.
        call self%note_focus_change()
    end subroutine remove

    subroutine clear_world(self)
        class(element_store), intent(inout) :: self
        integer :: s, i
        call self%preorder()
        ! Alle world-Bäume in einem Durchgang; kein erneuter Aufbau der Vorordnung je Wurzel.
        do i = self%count, 1, -1
            s = self%order(i)
            if (self%owner(s) /= OWNER_WORLD) cycle
            if (self%parent(s) == 0) call unlink(self, s)
            self%alive(s) = .false.
            self%visual(s) = -1
            call self%text_edit%reset(s)
            call self%cells%reset(s)
            if (self%style%role(s) > 0) call self%style%drop_member(s)
            call self%style%reset(s)
            self%generation(s) = self%generation(s) + 1
            if (self%generation(s) <= LAST_GENERATION) then
                self%free_count = self%free_count + 1
                self%free_slots(self%free_count) = s
            end if
            self%count = self%count - 1
            self%dirty = .true.
            self%paint_order_dirty = .true.
        end do
        call self%note_focus_change()
    end subroutine clear_world

    ! Größe, in der das Element s gesetzt und gezeichnet wird: seine Angabe, bei Texten mal dem Faktor der
    ! Textgröße. Zellraster und andere Arten bleiben, wie sie sind.
    pure real(c_float) function shown_size(self, s) result(size)
        class(element_store), intent(in) :: self
        integer, intent(in) :: s
        size = self%layout%size(s)
        if (self%text_scale == 1.0_c_float) return
        if (self%kind(s) == ELEMENT_TEXT) size = size * self%text_scale
    end function shown_size

    ! Neuer Faktor der Textgröße. Alle lebenden Textelemente messen neu, ihre Teilbäume legen sich neu um
    ! (feste Maße bleiben fest). Gleicher Faktor tut nichts.
    subroutine set_text_scale(self, scale)
        class(element_store), intent(inout) :: self
        real(c_float), intent(in) :: scale
        integer :: s
        if (scale == self%text_scale) return
        self%text_scale = scale
        do s = 1, self%capacity
            if (.not. self%alive(s)) cycle
            if (self%kind(s) /= ELEMENT_TEXT) cycle
            self%layout%text(s)%dirty = .true.
            self%layout%text(s)%width = -1
            call self%invalidate(s)
        end do
    end subroutine set_text_scale

end module elements
