! Zonen: Bereiche im Raum ohne Bild und ohne Kollision, die wissen, was in ihnen liegt. Ein Quader (um die
! Hochachse drehbar), eine Kugel oder ein Raum aus konvexen Teilen eines Netzes (convex_parts.f90). Zwei Dienste:
! die Frage, in welchen Zonen ein Punkt liegt, und das Beobachten von Punkten über die Zeit mit Meldungen, wenn
! einer eine Zone betritt oder verlässt.
! Reine Rechnung ohne Grafik. Wofür: Auslöser, Ziele, Sperrgebiete, Klang- und Lichtbereiche, Sektoren.
module zones
    use, intrinsic :: iso_c_binding, only: c_float, c_int
    use, intrinsic :: iso_fortran_env, only: real64
    use :: runtime_limits, only: limit_miss
    use :: convex_parts, only: convex_set, convex_contains, shift_convex_set, forget_convex_set
    implicit none
    private

    public :: zone_set

    integer, parameter, public :: MAX_ZONES = 2048
    integer, parameter, public :: ZONE_BOX = 1, ZONE_SPHERE = 2, ZONE_MESH = 3
    ! In so vielen Zonen zugleich kann ein beobachteter Punkt liegen; weitere zählen für ihn nicht.
    integer, parameter, public :: MAX_INSIDE = 8
    integer, parameter, public :: MAX_WATCHED = 4096
    ! So viele Meldungen fasst ein Schritt; weitere gehen verloren (sie kämen im nächsten Schritt nicht wieder).
    integer, parameter, public :: MAX_EVENTS = 4096
    integer, parameter, public :: EVENT_LEFT = 0, EVENT_ENTERED = 1

    type :: zone_set
        ! Zonen haben Nummern ab 0 (wie alles, was Skripte anlegen); shape 0: frei.
        integer :: shape(0:MAX_ZONES - 1) = 0
        real(c_float) :: center(3, 0:MAX_ZONES - 1) = 0.0_c_float
        ! Halbe Kantenlängen; bei der Kugel steht in half(1) der Radius, beim Netz der Abstand des Hüllquaders von
        ! center je Achse (für die Ansicht).
        real(c_float) :: half(3, 0:MAX_ZONES - 1) = 0.0_c_float
        real(c_float) :: cosine(0:MAX_ZONES - 1) = 1.0_c_float, sine(0:MAX_ZONES - 1) = 0.0_c_float
        ! Nur bei ZONE_MESH: Ebenen der Teile, Hüllquader und Umriss in der Welt; center ist der Ort der Entity.
        type(convex_set) :: meshes(0:MAX_ZONES - 1)
        integer :: highest = -1                         ! höchste je vergebene Nummer
        ! Beobachtete: eine Kennung nach Wahl des Aufrufers (etwa die einer Entity) und die Zonen, in denen ihr
        ! Punkt beim letzten update lag (aufsteigend).
        integer :: watched_count = 0
        integer :: watched(MAX_WATCHED) = -1
        integer :: inside(MAX_INSIDE, MAX_WATCHED) = -1
        integer :: inside_count(MAX_WATCHED) = 0
        ! Meldungen des letzten update: Kennung des Beobachteten, Zone, EVENT_ENTERED oder EVENT_LEFT.
        integer :: event_count = 0
        integer(c_int) :: events(3, MAX_EVENTS) = 0
    contains
        procedure :: add_box
        procedure :: add_sphere
        procedure :: add_mesh
        procedure :: remove
        procedure :: move
        procedure :: exists
        procedure :: contains => zone_contains
        procedure :: find
        procedure :: watch
        procedure :: unwatch
        procedure :: watching
        procedure :: update
        procedure :: clear
    end type zone_set

contains

    ! Legt einen Quader um center mit den halben Kantenlängen half an, um yaw (Bogenmaß) um die Hochachse gedreht;
    ! liefert seine Nummer ab 0 oder -1, wenn kein Platz ist.
    function add_box(self, center, half, yaw) result(id)
        class(zone_set), intent(inout) :: self
        real(c_float), intent(in) :: center(3), half(3), yaw
        integer :: id

        id = free_place(self)
        if (id < 0) return
        self%shape(id) = ZONE_BOX
        self%center(:, id) = center
        self%half(:, id) = abs(half)
        self%cosine(id) = cos(yaw)
        self%sine(id) = sin(yaw)
    end function add_box

    function add_sphere(self, center, radius) result(id)
        class(zone_set), intent(inout) :: self
        real(c_float), intent(in) :: center(3), radius
        integer :: id

        id = free_place(self)
        if (id < 0) return
        self%shape(id) = ZONE_SPHERE
        self%center(:, id) = center
        self%half(:, id) = abs(radius)
        self%cosine(id) = 1.0_c_float
        self%sine(id) = 0.0_c_float
    end function add_sphere

    ! Legt einen Raum aus konvexen Teilen an (build_convex_set); mesh wird übernommen und ist danach leer. center ist
    ! der Ort, um den move ihn versetzt. Liefert die Nummer ab 0 oder -1, wenn kein Platz ist.
    function add_mesh(self, mesh, center) result(id)
        class(zone_set), intent(inout) :: self
        type(convex_set), intent(inout) :: mesh
        real(c_float), intent(in) :: center(3)
        integer :: id

        id = free_place(self)
        if (id < 0) return
        self%shape(id) = ZONE_MESH
        self%center(:, id) = center
        self%half(:, id) = real(max(abs(mesh%high - real(center, real64)), abs(mesh%low - real(center, real64))), &
                                c_float)
        self%cosine(id) = 1.0_c_float
        self%sine(id) = 0.0_c_float
        call forget_convex_set(self%meshes(id))
        call move_alloc(mesh%planes, self%meshes(id)%planes)
        call move_alloc(mesh%part_last, self%meshes(id)%part_last)
        call move_alloc(mesh%part_box, self%meshes(id)%part_box)
        call move_alloc(mesh%outline, self%meshes(id)%outline)
        call move_alloc(mesh%flat, self%meshes(id)%flat)
        call move_alloc(mesh%concave, self%meshes(id)%concave)
        self%meshes(id)%low = mesh%low
        self%meshes(id)%high = mesh%high
    end function add_mesh

    function free_place(self) result(id)
        type(zone_set), intent(inout) :: self
        integer :: id

        do id = 0, MAX_ZONES - 1
            if (self%shape(id) == 0) then
                self%highest = max(self%highest, id)
                return
            end if
        end do
        id = -1
    end function free_place

    ! Entfernt die Zone. Wer gerade in ihr liegt, verlässt sie dabei ohne Meldung.
    subroutine remove(self, id)
        class(zone_set), intent(inout) :: self
        integer, intent(in) :: id

        integer :: w, k, kept

        if (.not. self%exists(id)) return
        self%shape(id) = 0
        call forget_convex_set(self%meshes(id))
        do w = 1, self%watched_count
            kept = 0
            do k = 1, self%inside_count(w)
                if (self%inside(k, w) == id) cycle
                kept = kept + 1
                self%inside(kept, w) = self%inside(k, w)
            end do
            self%inside_count(w) = kept
        end do
    end subroutine remove

    ! Versetzt die Zone an einen anderen Ort.
    subroutine move(self, id, center)
        class(zone_set), intent(inout) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: center(3)

        if (.not. self%exists(id)) return
        if (self%shape(id) == ZONE_MESH) call shift_convex_set(self%meshes(id), &
                                                               real(center, real64) - real(self%center(:, id), real64))
        self%center(:, id) = center
    end subroutine move

    pure function exists(self, id) result(yes)
        class(zone_set), intent(in) :: self
        integer, intent(in) :: id
        logical :: yes

        yes = .false.
        if (id >= 0 .and. id < MAX_ZONES) yes = self%shape(id) /= 0
    end function exists

    ! Ob der Punkt in der Zone liegt (der Rand zählt dazu).
    pure function zone_contains(self, id, point) result(yes)
        class(zone_set), intent(in) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: point(3)
        logical :: yes

        real(c_float) :: from(3), along, across

        yes = .false.
        if (.not. self%exists(id)) return
        from = point - self%center(:, id)
        if (self%shape(id) == ZONE_SPHERE) then
            yes = dot_product(from, from) <= self%half(1, id)**2
        else if (self%shape(id) == ZONE_MESH) then
            yes = convex_contains(self%meshes(id), point)
        else
            ! In den Raum des gedrehten Quaders, wo er an den Achsen liegt.
            along = self%cosine(id) * from(1) - self%sine(id) * from(3)
            across = self%sine(id) * from(1) + self%cosine(id) * from(3)
            yes = abs(along) <= self%half(1, id) .and. abs(from(2)) <= self%half(2, id) .and. abs(across) <= self%half(3, id)
        end if
    end function zone_contains

    ! Alle Zonen, in denen der Punkt liegt, aufsteigend nach Nummer: list(1:count). Mehr als list fasst, entfällt.
    pure subroutine find(self, point, list, count, cut)
        class(zone_set), intent(in) :: self
        real(c_float), intent(in) :: point(3)
        integer, intent(out) :: list(:)
        integer, intent(out) :: count

        logical, intent(out), optional :: cut
        integer :: id

        if (present(cut)) cut = .false.
        count = 0
        list = -1
        do id = 0, self%highest
            if (count == size(list)) then
                if (present(cut)) cut = any_more(id)
                return
            end if
            if (self%shape(id) == 0) cycle
            if (.not. self%contains(id, point)) cycle
            count = count + 1
            list(count) = id
        end do
    contains
        pure function any_more(first) result(more)
            integer, intent(in) :: first
            logical :: more
            integer :: k
            more = .false.
            do k = first, self%highest
                if (.not. self%contains(k, point)) cycle
                more = .true.
                return
            end do
        end function any_more
    end subroutine find

    ! Beobachtet ab jetzt den Punkt mit der Kennung who; update meldet, wenn er eine Zone betritt oder verlässt.
    ! Liefert, ob noch Platz war. Wer schon beobachtet wird, bleibt es.
    function watch(self, who) result(ok)
        class(zone_set), intent(inout) :: self
        integer, intent(in) :: who
        logical :: ok

        ok = self%watching(who) > 0
        if (ok) return
        if (self%watched_count == MAX_WATCHED) then
            call limit_miss("Beobachtete Zonenpunkte", 1, MAX_WATCHED)
            return
        end if
        self%watched_count = self%watched_count + 1
        self%watched(self%watched_count) = who
        self%inside_count(self%watched_count) = 0
        ok = .true.
    end function watch

    ! Beobachtet who nicht mehr; die Zonen, in denen er lag, verlässt er dabei ohne Meldung.
    subroutine unwatch(self, who)
        class(zone_set), intent(inout) :: self
        integer, intent(in) :: who

        integer :: w

        w = self%watching(who)
        if (w == 0) return
        self%watched(w:self%watched_count - 1) = self%watched(w + 1:self%watched_count)
        self%inside(:, w:self%watched_count - 1) = self%inside(:, w + 1:self%watched_count)
        self%inside_count(w:self%watched_count - 1) = self%inside_count(w + 1:self%watched_count)
        self%watched_count = self%watched_count - 1
    end subroutine unwatch

    ! Stelle von who unter den Beobachteten (ab 1) oder 0.
    pure function watching(self, who) result(place)
        class(zone_set), intent(in) :: self
        integer, intent(in) :: who
        integer :: place

        do place = 1, self%watched_count
            if (self%watched(place) == who) return
        end do
        place = 0
    end function watching

    ! Ein Schritt: points(:, w) ist der Ort des w-ten Beobachteten (in der Reihenfolge von watched). Danach stehen
    ! in events die Meldungen dieses Schritts, je Beobachtetem erst die verlassenen, dann die betretenen Zonen,
    ! jeweils aufsteigend; dieselben Orte ergeben immer dieselbe Folge.
    subroutine update(self, points)
        class(zone_set), intent(inout) :: self
        real(c_float), intent(in) :: points(:, :)

        integer :: w, k, now(MAX_INSIDE), now_count
        logical :: cut

        self%event_count = 0
        do w = 1, min(self%watched_count, size(points, 2))
            call self%find(points(:, w), now, now_count, cut)
            if (cut) call limit_miss("Zonen je beobachtetem Punkt", 1, MAX_INSIDE)
            do k = 1, self%inside_count(w)
                if (.not. any(now(:now_count) == self%inside(k, w))) call report(self%inside(k, w), EVENT_LEFT)
            end do
            do k = 1, now_count
                if (.not. any(self%inside(:self%inside_count(w), w) == now(k))) call report(now(k), EVENT_ENTERED)
            end do
            self%inside(:, w) = now
            self%inside_count(w) = now_count
        end do

    contains

        subroutine report(zone, kind)
            integer, intent(in) :: zone, kind

            if (self%event_count == MAX_EVENTS) then
                call limit_miss("Zonenereignisse je Schritt", 1, MAX_EVENTS)
                return
            end if
            self%event_count = self%event_count + 1
            self%events(:, self%event_count) = int([self%watched(w), zone, kind], c_int)
        end subroutine report

    end subroutine update

    ! Entfernt alle Zonen und vergisst alle Beobachteten.
    subroutine clear(self)
        class(zone_set), intent(inout) :: self

        integer :: id

        do id = 0, self%highest
            call forget_convex_set(self%meshes(id))
        end do
        self%shape = 0
        self%highest = -1
        self%watched_count = 0
        self%event_count = 0
    end subroutine clear

end module zones
