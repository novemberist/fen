! Wegfindung für Figuren, die sich selbst bewegen: ein Gitter über dem Grundriss, das je Zelle mehrere Böden
! übereinander kennt (Lagen: Stockwerke, Brücken, der Platz unter einem Dach), für jeden sagt, wie hoch er liegt und
! ob eine Figur dort stehen kann, und die Suche nach dem kürzesten Weg darauf (A*). Die Böden liefert der Aufrufer
! (die Engine tastet dafür die unbewegliche Kollision mit Strahlen ab); hier steht nur die Rechenarbeit.
!
! Der Ablauf beim Anlegen: build nimmt die Böden und verbindet benachbarte, deren Höhen zueinander passen; mit cut
! trennt der Aufrufer Verbindungen, zwischen denen etwas steht (eine dünne Wand, ein Geländer: Das sieht man den
! Höhen nicht an); settle hält danach Abstand von allem, wo es nicht weitergeht. keep behält auf Wunsch nur, was von
! einem Ort aus zu Fuß erreichbar ist (Dächer, Tischplatten und das Innere massiver Blöcke fallen so weg).
!
! Türen (add_door) sind benannte Gruppen von Verbindungen, die sich öffnen und schließen lassen, ohne das Gitter neu zu
! bauen. Für settle und keep gelten sie als offen: Vor einer geschlossenen Tür kann eine Figur stehen, und die Räume
! dahinter bleiben. find_path geht auf Wunsch auch durch geschlossene, mit einem Aufschlag auf den Weg. Eine Tür kann
! dazu verschlossen sein (lock_door): Sie ist dann zu, lässt sich nicht öffnen, und auch mit Aufschlag führt kein Weg
! hindurch. Für settle und keep gilt sie weiter als offen, wie jede Tür: Ein Schloss ist ein Zustand des Spiels, kein
! Umbau; was hinter der Tür steht, behält seinen Boden und findet nur keinen Weg hinaus, bis aufgeschlossen ist. Ohne
! verschlossene Türen rechnet jede Suche, als gäbe es keine Schlösser.
!
! Leitern (add_ladder) verbinden zwei Böden, die nicht benachbart sein müssen und beliebig weit übereinander liegen
! dürfen (der Fuß der Leiter und der Boden, auf dem man oben aussteigt). Die Suchen gehen über sie wie über eine
! Verbindung; das Glätten führt nie über eine Leiter hinweg, ihr Fuß und ihr Ende bleiben Wegpunkte. Beide Enden
! bleiben begehbar, auch nahe an einer Kante.
!
! Sichtlinien (sees) und Deckung (find_cover) rechnen mit dem, was das Gitter weiß: Jeder Boden ist die Oberseite
! von etwas Festem (unter dem obersten Boden einer Zelle ist es fest bis zum nächsten, mit einer Decke der Dicke
! SLAB darunter), und eine getrennte Verbindung zwischen Böden gleicher Höhe ist eine Wand, die WALL hoch ist
! (dünne Wände, Geländer, geschlossene Türen). Zellen ohne Boden halten nichts auf. Das ist eine Näherung für die
! Planung; ob eine Figur eine andere wirklich sieht, sagt ein Strahl gegen die Kollision.
module nav_grid
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int8
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: nav_field

    ! So viele Wegpunkte liefert eine Suche höchstens.
    integer, parameter, public :: MAX_PATH_POINTS = 256
    ! So viele Böden übereinander kennt eine Zelle höchstens.
    integer, parameter, public :: MAX_LAYERS = 6
    ! Richtungen der Verbindungen einer Zelle zu ihren geraden Nachbarn.
    integer, parameter, public :: TO_EAST = 1, TO_WEST = 2, TO_SOUTH = 3, TO_NORTH = 4
    real(c_float), parameter :: DIAGONAL = 1.41421356_c_float
    ! Augenhöhe über dem Boden für Sichtlinien, wenn der Aufrufer keine nennt.
    real(c_float), parameter, public :: EYE_HEIGHT = 1.6_c_float
    ! Dicke einer Decke unter einem Boden über einem anderen, und Höhe einer Wand, von der nur die getrennte
    ! Verbindung bekannt ist.
    real(c_float), parameter :: SLAB = 0.2_c_float, WALL = 2.0_c_float
    integer, parameter :: STEP_I(4) = [1, -1, 0, 0], STEP_J(4) = [0, 0, 1, -1], BACK(4) = [2, 1, 4, 3]
    ! Anfang neben dem Netz (find_path): Bleibt eine Suche ohne Weg und liegt ihr Anfang auf weniger als ISLAND_AREA
    ! Quadratmetern Erreichbarem (eine Kiste, ein Sims) oder auf gar keinem begehbaren Boden, beginnt sie neu an den
    ! begehbaren Böden höchstens START_REACH Zellen um den Ort, die höchstens climb über ihm und höchstens START_DROP
    ! unter ihm liegen und von denen eine gerade Linie über Verbindungen an seine Zelle reicht, und an beiden Enden
    ! einer Leiter, an der er steht (waagerecht höchstens LADDER_REACH von ihr entfernt). Der gerade Weg zu einem Boden
    ! um den Ort zählt APPROACH-fach (er führt an keiner Wand vorbei; so gilt der nächste Boden, von dem ein Weg zum
    ! Ziel ausgeht), der entlang der Leiter einfach. Alle Werte erfunden.
    real(c_float), parameter :: ISLAND_AREA = 6.0_c_float, START_DROP = 2.0_c_float, LADDER_REACH = 1.0_c_float
    real(c_float), parameter :: APPROACH = 10.0_c_float
    integer, parameter :: START_REACH = 8

    type :: nav_field
        ! Ecke des Gitters (x und z), Kantenlänge einer Zelle, Zellen je Achse, Lagen je Zelle (die meisten, die
        ! irgendwo vorkommen).
        real(c_float) :: corner(2) = 0.0_c_float
        real(c_float) :: cell = 1.0_c_float
        integer :: nx = 0
        integer :: nz = 0
        integer :: layers = 0
        ! Je Zelle die Zahl ihrer Böden, deren Höhen von oben nach unten (Lage, x, z) und ob eine Figur dort stehen
        ! kann.
        integer, allocatable :: count(:, :)
        real(c_float), allocatable :: height(:, :, :)
        logical, allocatable :: walkable(:, :, :)
        ! Je Boden und Richtung die Lage der Nachbarzelle, zu der es weitergeht, oder 0.
        integer(int8), allocatable :: link(:, :, :, :)
        ! Höchster Höhenunterschied zwischen Nachbarzellen, den eine Figur noch geht.
        real(c_float) :: climb = 0.4_c_float
        ! Arbeitsfelder der Suche, einmal angelegt.
        real(c_float), allocatable :: cost(:), rank(:)
        integer, allocatable :: parent(:), heap(:), place(:)
        logical, allocatable :: closed(:)
        ! Türen: je Verbindung, die zu einer Tür gehört, der Boden, zu dem sie offen führt (sonst 0); je Eintrag einer
        ! Tür ihre Nummer, Richtung, Lage und Zelle; je Tür, ob sie offen ist.
        integer(int8), allocatable :: door_target(:, :, :, :)
        integer, allocatable :: door_links(:, :)
        logical, allocatable :: opened(:)
        integer :: door_count = 0, door_link_count = 0
        ! Je Tür, ob sie verschlossen ist, und wie viele es sind (0: Die Suche fragt gar nicht erst danach).
        logical, allocatable :: locked(:)
        integer :: locked_count = 0
        ! Je Tür der Quader, aus dem sie entstand (Ecke unten, Ecke oben): So geht sie in ein neues Gitter über
        ! (carry), auch eine, die dort oder hier keine Verbindungen hat.
        real(c_float), allocatable :: door_boxes(:, :)
        ! Leitern: je Leiter die Knoten (node_of) ihres Fußes und ihres oberen Endes; 0 für eine entfernte oder eine,
        ! deren Enden nicht in diesem Gitter liegen. Dazu ihre Punkte (Fuß, oberes Ende) und ob es sie noch gibt.
        integer, allocatable :: ladder_ends(:, :)
        real(c_float), allocatable :: ladder_points(:, :)
        logical, allocatable :: ladder_wanted(:)
        integer :: ladder_count = 0
        ! Wie begehbar entstand, damit es sich nach einer neuen Tür neu rechnen lässt: Abstand von settle und der
        ! Punkt von keep.
        integer :: margin = 0
        real(c_float) :: kept(3) = 0.0_c_float
        logical :: keeps = .false.
        ! Sammeln gilt nur zwischen begin_update und end_update; build verwirft einen alten Block.
        integer :: update_depth = 0
        logical :: update_pending = .false.
        ! Stufenweiser Abschluss (finish_begin/finish_step, der Portionsbau braucht ihn in Stücken): 0 ruht,
        ! 1 begehbar zurücksetzen, 2 Abstandsrunden, 3 Leitern, 4 Erreichbares von keep, 6 das Erreichte übertragen,
        ! 5 Türen zurück. edge und
        ! reached sind die Arbeitsfelder der Stufe, finish_row/finish_round/finish_used ihr Fortschritt.
        integer :: finish_phase = 0
        integer :: finish_row = 0
        integer :: finish_round = 0
        integer :: finish_used = 0
        logical, allocatable :: finish_edge(:, :, :)
        logical, allocatable :: finish_reached(:, :, :)
        ! Stufenweiser Aufbau (build_begin/build_rows): 0 ruht, 1 übernimmt je Zeile Böden und leert die Verbindungen,
        ! 2 knüpft die Verbindungen. build_row ist die nächste Zeile.
        integer :: build_phase = 0
        integer :: build_row = 0
        ! Übernehmen in Stücken (carry_begin/carry_doors): die nächste Tür des alten Gitters, 0 ohne offene Übernahme;
        ! carry_row die nächste Zeile ihres Grundrisses (0: noch nicht begonnen), carry_first die Zahl der
        ! Türverbindungen, als sie begann.
        integer :: carry_next = 0
        integer :: carry_row = 0
        integer :: carry_first = 0
    contains
        procedure :: begin_update
        procedure :: end_update
        procedure :: build
        procedure :: build_begin
        procedure :: build_rows
        procedure :: cut
        procedure :: settle
        procedure :: keep
        procedure :: add_door
        procedure :: set_door
        procedure :: door_open
        procedure :: lock_door
        procedure :: door_locked
        procedure :: add_ladder
        procedure :: remove_ladder
        procedure :: carry
        procedure :: carry_setup
        procedure :: carry_begin
        procedure :: carry_doors
        procedure :: carry_sync
        procedure :: finish_begin
        procedure :: finish_step
        procedure :: sees
        procedure :: find_cover
        procedure :: cell_of
        procedure :: layer_at
        procedure :: height_at
        procedure :: neighbour
        procedure :: find_path
        procedure :: closest_point
        procedure, private :: passable
        procedure, private :: clear_line
        procedure, private :: nearest_walkable
        procedure, private :: node_of
        procedure, private :: place_of
        procedure, private :: refresh
        procedure, private :: show_doors
        procedure, private :: door_step
        procedure, private :: door_between
        procedure, private :: door_of
        procedure, private :: free_layer
        procedure, private :: ensure_search
        procedure, private :: ladder_step
        procedure, private :: ladder_between
        procedure, private :: smooth
    end type nav_field

contains

    ! Änderungen an Abstand, keep, Türen und Leitern sammeln; währenddessen keine Wege/Böden abfragen.
    subroutine begin_update(self)
        class(nav_field), intent(inout) :: self

        self%update_depth = self%update_depth + 1
    end subroutine begin_update

    ! Der äußerste Abschluss rechnet einmal, wenn sich etwas änderte; ein weiterer Abschluss tut nichts.
    subroutine end_update(self)
        class(nav_field), intent(inout) :: self

        if (self%update_depth == 0) return
        self%update_depth = self%update_depth - 1
        if (self%update_depth /= 0 .or. .not. self%update_pending) return
        self%update_pending = .false.
        call self%refresh()
    end subroutine end_update

    ! Legt das Gitter aus abgetasteten Böden an: counts(i, j) ist die Zahl der Böden in der Zelle, heights(:, i, j) ihre
    ! Höhen von oben nach unten. climb ist der Höhenunterschied, den eine Figur zwischen Nachbarzellen noch geht. Danach
    ! sind alle Böden begehbar und mit den Nachbarn verbunden, deren Höhe passt; cut und settle schränken das ein.
    ! rises(axis, Lage, i, j) (freiwillig) erlaubt einzelnen Böden einen größeren Höhenunterschied zum Nachbarn entlang
    ! x (axis 1) und z (axis 2) (Flächen einer steilen Treppe, die bis zu ihrer Neigung begehbar sind; quer zur Rampe
    ! bleibt es bei climb); eine Verbindung gilt, wenn der Unterschied höchstens das Größte aus climb und den Werten
    ! beider Böden in ihrer Richtung ist. Ohne rises gilt nur climb. Das ist build_begin mit build_rows ohne Grenze; der
    ! Portionsbau ruft beide selbst auf.
    subroutine build(self, corner, cell, heights, counts, climb, rises)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: corner(2), cell, heights(:, :, :), climb
        integer, intent(in) :: counts(:, :)
        real(c_float), intent(in), optional :: rises(:, :, :, :)

        logical :: done

        call self%build_begin(corner, cell, heights, counts, climb)
        do
            call self%build_rows(heights, counts, climb, huge(1), done, rises)
            if (done) exit
        end do
    end subroutine build

    ! Richtet das Gitter ein (wie build, aber in Stücken): Größen, Felder, Türen und Abschluss zurücksetzen. In
    ! build_rows werden dann count und height zeilenweise übernommen, begehbar gesetzt und die Verbindungen geknüpft.
    subroutine build_begin(self, corner, cell, heights, counts, climb)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: corner(2), cell, heights(:, :, :), climb
        integer, intent(in) :: counts(:, :)

        integer :: total

        self%corner = corner
        self%cell = cell
        self%nx = size(counts, 1)
        self%nz = size(counts, 2)
        self%climb = climb
        self%layers = max(1, min(maxval(counts), size(heights, 1)))
        ! Felder wiederverwenden, wenn sie dieselbe Form haben (sie kommen beim Übernehmen aus dem alten Gitter):
        ! Sonst kostet jede Speicheranlage eines Gitters Sekundenbruchteile in einer Portion.
        if (allocated(self%count)) then
            if (size(self%count, 1) /= self%nx .or. size(self%count, 2) /= self%nz) deallocate (self%count)
        end if
        if (allocated(self%height)) then
            if (size(self%height, 1) /= self%layers .or. size(self%height, 2) /= self%nx .or. &
                size(self%height, 3) /= self%nz) deallocate (self%height)
        end if
        if (.not. allocated(self%count)) allocate (self%count(self%nx, self%nz))
        if (.not. allocated(self%height)) allocate (self%height(self%layers, self%nx, self%nz))
        if (allocated(self%walkable)) then
            if (size(self%walkable, 1) /= self%layers .or. size(self%walkable, 2) /= self%nx .or. &
                size(self%walkable, 3) /= self%nz) deallocate (self%walkable)
        end if
        if (allocated(self%link)) then
            if (size(self%link, 1) /= 4 .or. size(self%link, 2) /= self%layers .or. size(self%link, 3) /= self%nx .or. &
                size(self%link, 4) /= self%nz) deallocate (self%link)
        end if
        if (.not. allocated(self%walkable)) allocate (self%walkable(self%layers, self%nx, self%nz))
        if (.not. allocated(self%link)) allocate (self%link(4, self%layers, self%nx, self%nz))
        ! Die Suchfelder (cost, rank, parent, place, closed) entstehen erst bei der ersten Suche
        ! (ensure_search): Sie sind der größte Speicherblock und werden in einem Aufbau ohne Suchanfrage nie
        ! berührt. heap braucht schon keep im Abschluss.
        total = self%layers * self%nx * self%nz
        if (allocated(self%heap)) then
            if (size(self%heap) /= total) then
                ! Die Suchfelder entstehen erst bei der ersten Suche; ohne sie gibt es nur heap.
                if (allocated(self%cost)) deallocate (self%cost, self%rank, self%parent, self%place, self%closed)
                deallocate (self%heap)
            end if
        end if
        if (.not. allocated(self%heap)) allocate (self%heap(total))
        ! Ein neues Gitter hat keine Türen, keinen Abstand und behält alles.
        if (allocated(self%door_target)) then
            deallocate (self%door_target, self%door_links, self%opened, self%door_boxes, self%locked)
        end if
        self%door_count = 0
        self%locked_count = 0
        self%door_link_count = 0
        self%ladder_count = 0
        self%margin = 0
        self%keeps = .false.
        self%update_depth = 0
        self%update_pending = .false.
        self%finish_phase = 0
        self%carry_next = 0
        self%carry_row = 0
        self%build_phase = 1
        self%build_row = 1
    end subroutine build_begin

    ! Rückt den Aufbau um höchstens rows Zeilen vor: erst count und height übernehmen, begehbar setzen und die
    ! Verbindungen leeren, danach je Zeile die Verbindungen knüpfen. done sagt, ob das Gitter fertig ist.
    subroutine build_rows(self, heights, counts, climb, rows, done, rises)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: heights(:, :, :), climb
        integer, intent(in) :: counts(:, :), rows
        logical, intent(out) :: done
        real(c_float), intent(in), optional :: rises(:, :, :, :)

        integer :: last, left, i, j, l, m, a, b, direction, best, axis
        real(c_float) :: gap, least, allowed

        done = .false.
        if (self%build_phase == 0) return
        left = max(1, rows)
        do while (left > 0 .and. self%build_phase /= 0)
            last = band_end(self%build_row, left, self%nz)
            if (self%build_phase == 1) then
                do j = self%build_row, last
                    do i = 1, self%nx
                        self%count(i, j) = min(counts(i, j), size(heights, 1))
                        self%height(:, i, j) = heights(1:self%layers, i, j)
                        do l = 1, self%layers
                            self%walkable(l, i, j) = l <= self%count(i, j)
                        end do
                        self%link(:, :, i, j) = 0_int8
                    end do
                end do
            else
                do j = self%build_row, last
                    do i = 1, self%nx
                        do l = 1, self%layers
                            if (l > self%count(i, j)) cycle
                            do direction = 1, 4
                                a = i + STEP_I(direction)
                                b = j + STEP_J(direction)
                                if (a < 1 .or. a > self%nx .or. b < 1 .or. b > self%nz) cycle
                                ! Der Boden der Nachbarzelle, dessen Höhe am besten passt.
                                best = 0
                                least = climb
                                if (present(rises)) then
                                    least = huge(1.0_c_float)
                                    axis = merge(1, 2, direction <= TO_WEST)
                                    do m = 1, self%count(a, b)
                                        gap = abs(self%height(m, a, b) - self%height(l, i, j))
                                        allowed = max(climb, rises(axis, l, i, j), rises(axis, m, a, b))
                                        if (gap > allowed .or. gap > least) cycle
                                        least = gap
                                        best = m
                                    end do
                                else
                                    do m = 1, self%count(a, b)
                                        gap = abs(self%height(m, a, b) - self%height(l, i, j))
                                        if (gap > least) cycle
                                        least = gap
                                        best = m
                                    end do
                                end if
                                self%link(direction, l, i, j) = int(best, int8)
                            end do
                        end do
                    end do
                end do
            end if
            left = left - (last - self%build_row + 1)
            self%build_row = last + 1
            if (self%build_row > self%nz) then
                if (self%build_phase == 1) then
                    self%build_phase = 2
                    self%build_row = 1
                else
                    self%build_phase = 0
                    done = .true.
                end if
            end if
        end do
    end subroutine build_rows

    ! Trennt die Verbindung des Bodens (layer, i, j) in dieser Richtung, in beiden Richtungen: Dazwischen steht etwas.
    subroutine cut(self, layer, i, j, direction)
        class(nav_field), intent(inout) :: self
        integer, intent(in) :: layer, i, j, direction

        integer :: other

        other = self%link(direction, layer, i, j)
        if (other == 0) return
        self%link(direction, layer, i, j) = 0_int8
        ! Der Rückweg nur, wenn er auch hierher führt (bei Höhen an der Grenze von climb kann er woanders enden).
        associate (back => self%link(BACK(direction), other, i + STEP_I(direction), j + STEP_J(direction)))
            if (back == layer) back = 0_int8
        end associate
    end subroutine cut

    ! Abstand halten: Wo es von einem Boden aus nicht in alle acht Richtungen weitergeht (Kante, Wand, Hindernis,
    ! Stufe über climb), ist er für die Mitte einer Figur zu nah daran; das wächst margin Zellen weit nach innen
    ! (ihr Radius in Zellen). Der Rand des Gitters zählt nicht als Hindernis, Türen gelten als offen. Gerechnet wird
    ! jedes Mal vom gebauten Gitter aus; ein früheres keep gilt danach wieder.
    subroutine settle(self, margin)
        class(nav_field), intent(inout) :: self
        integer, intent(in) :: margin

        self%margin = max(margin, 0)
        call self%refresh()
    end subroutine settle

    ! Behält nur, was vom Boden unter dem Punkt (x, Höhe, z) aus zu Fuß erreichbar ist (durch Türen hindurch, offen
    ! oder nicht); liegt er nicht auf begehbarem Boden, gilt die nächste begehbare Stelle. Gibt es auch die nicht,
    ! bleibt alles, wie es ist.
    subroutine keep(self, point)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: point(3)

        self%kept = point
        self%keeps = .true.
        call self%refresh()
    end subroutine keep

    ! Rechnet begehbar neu: alle Böden, dann der Abstand von settle, dann das Erreichbare von keep; Türen sind dabei
    ! offen und danach wieder, wie sie waren. Das ist finish_begin mit finish_step ohne Grenze; der Portionsbau ruft
    ! beide selbst auf und rückt den Abschluss über mehrere Schritte vor.
    subroutine refresh(self)
        class(nav_field), intent(inout) :: self

        logical :: done

        call self%finish_begin()
        do
            call self%finish_step(huge(1), done)
            if (done) exit
        end do
    end subroutine refresh

    ! Richtet den Abschluss ein (wie refresh, aber in Stücken): Türen auf, dann in finish_step begehbar zurücksetzen,
    ! Abstandsrunden, Leitern und keep. Ohne Gitter oder mitten im Sammeln tut er nichts. Die Arbeitsfelder werden nur
    ! bei neuer Form angelegt; geleert werden sie zeilenweise in finish_step (Stufe 1), nie hier als ganzes Feld.
    subroutine finish_begin(self)
        class(nav_field), intent(inout) :: self

        if (self%nx == 0) return
        if (self%update_depth > 0) then
            self%update_pending = .true.
            return
        end if
        if (allocated(self%finish_edge)) then
            if (size(self%finish_edge, 1) /= self%layers .or. size(self%finish_edge, 2) /= self%nx .or. &
                size(self%finish_edge, 3) /= self%nz) deallocate (self%finish_edge)
        end if
        if (.not. allocated(self%finish_edge)) allocate (self%finish_edge(self%layers, self%nx, self%nz))
        if (self%keeps) then
            if (allocated(self%finish_reached)) then
                if (size(self%finish_reached, 1) /= self%layers .or. size(self%finish_reached, 2) /= self%nx .or. &
                    size(self%finish_reached, 3) /= self%nz) deallocate (self%finish_reached)
            end if
            if (.not. allocated(self%finish_reached)) allocate (self%finish_reached(self%layers, self%nx, self%nz))
        end if
        self%finish_phase = 1
        self%finish_row = 1
        self%finish_round = 1
        self%finish_used = 0
        call self%show_doors(.true.)
    end subroutine finish_begin

    ! Rückt den Abschluss um höchstens rows Zeilen vor (bei keep zählt eine Zeile als nx besuchte Böden); done sagt, ob
    ! er fertig ist, used (freiwillig), wie viele Zeilen davon verbraucht sind (Leitern und Türen kosten keine). Jede
    ! Stufe arbeitet in Zeilen, auch das Leeren und Übertragen der Arbeitsfelder: Kein Aufruf berührt mehr als rows
    ! Zeilen eines ganzen Feldes. Die Arbeit steht in derselben Reihenfolge wie in refresh, das Ergebnis ist dasselbe.
    subroutine finish_step(self, rows, done, used)
        class(nav_field), intent(inout) :: self
        integer, intent(in) :: rows
        logical, intent(out) :: done
        integer, intent(out), optional :: used

        integer :: last, i, j, l, di, dj, other, node, k, end, left, visited, spent
        logical :: inside, found

        done = .true.
        spent = 0
        if (present(used)) used = 0
        if (self%finish_phase == 0) return
        done = .false.
        select case (self%finish_phase)
        case (1)
            ! Begehbar zurücksetzen (alle Böden, danach schränken die Runden ein) und die Arbeitsfelder der Zeile
            ! leeren.
            last = band_end(self%finish_row, rows, self%nz)
            do j = self%finish_row, last
                do i = 1, self%nx
                    do l = 1, self%layers
                        self%walkable(l, i, j) = l <= self%count(i, j)
                        self%finish_edge(l, i, j) = .false.
                    end do
                end do
                if (self%keeps) self%finish_reached(:, :, j) = .false.
            end do
            spent = max(0, last - self%finish_row + 1)
            self%finish_row = last + 1
            if (self%finish_row > self%nz) then
                self%finish_row = 1
                self%finish_phase = merge(2, 3, self%margin > 0)
            end if
        case (2)
            ! Eine Abstandsrunde: Kanten je Zeile merken. Eine Zeile wird angewandt, sobald keine Zeile dieser Runde sie
            ! mehr liest (nach der folgenden; die letzte gleich mit): wie refresh, das erst alle Kanten merkt und dann
            ! anwendet, aber ohne ein ganzes Feld in einem Aufruf.
            last = band_end(self%finish_row, rows, self%nz)
            do j = self%finish_row, last
                do i = 1, self%nx
                    do l = 1, self%count(i, j)
                        if (.not. self%walkable(l, i, j)) cycle
                        do dj = -1, 1
                            do di = -1, 1
                                if (di == 0 .and. dj == 0) cycle
                                if (i + di < 1 .or. i + di > self%nx .or. j + dj < 1 .or. j + dj > self%nz) cycle
                                other = self%neighbour(l, i, j, di, dj)
                                if (other == 0) then
                                    if (self%finish_round == 1) self%finish_edge(l, i, j) = .true.
                                else if (.not. self%walkable(other, i + di, j + dj)) then
                                    self%finish_edge(l, i, j) = .true.
                                end if
                            end do
                        end do
                    end do
                end do
                if (j > 1) call apply_edge(j - 1)
                if (j == self%nz) call apply_edge(j)
            end do
            spent = max(0, last - self%finish_row + 1)
            self%finish_row = last + 1
            if (self%finish_row > self%nz) then
                self%finish_row = 1
                self%finish_round = self%finish_round + 1
                if (self%finish_round > self%margin) self%finish_phase = 3
            end if
        case (3)
            ! Die Enden einer Leiter bleiben begehbar, auch nahe an einer Kante.
            do k = 1, self%ladder_count
                do end = 1, 2
                    if (self%ladder_ends(end, k) == 0) cycle
                    call self%place_of(self%ladder_ends(end, k), l, i, j)
                    self%walkable(l, i, j) = .true.
                end do
            end do
            self%finish_phase = 5
            if (self%keeps) then
                call self%cell_of(self%kept(1), self%kept(3), i, j, inside)
                call self%nearest_walkable(l, i, j, 8, self%kept(2), found)
                if (found) then
                    ! finish_reached ist seit Stufe 1 leer.
                    self%finish_reached(l, i, j) = .true.
                    ! heap dient hier als Liste der Böden, deren Nachbarn noch anzusehen sind.
                    self%finish_used = 1
                    self%heap(1) = self%node_of(l, i, j)
                    self%finish_phase = 4
                end if
            end if
        case (4)
            ! Erreichbares von keep: je Zeile des Budgets so viele besuchte Böden, wie eine Zeile Zellen hat. Ohne
            ! Grenze nur, wenn das Budget jeden Boden des Gitters deckt (auch in mehrstöckigen Gittern).
            if (rows >= self%layers * self%nz) then
                left = huge(1)
            else
                left = max(1, rows) * self%nx
            end if
            visited = 0
            do while (self%finish_used > 0 .and. left > 0)
                left = left - 1
                visited = visited + 1
                node = self%heap(self%finish_used)
                self%finish_used = self%finish_used - 1
                call self%place_of(node, l, i, j)
                do dj = -1, 1
                    do di = -1, 1
                        if (di == 0 .and. dj == 0) cycle
                        other = self%passable(l, i, j, di, dj)
                        if (other == 0) cycle
                        if (self%finish_reached(other, i + di, j + dj)) cycle
                        self%finish_reached(other, i + di, j + dj) = .true.
                        self%finish_used = self%finish_used + 1
                        self%heap(self%finish_used) = self%node_of(other, i + di, j + dj)
                    end do
                end do
                ! Über Leitern.
                do k = 1, self%ladder_count
                    other = self%ladder_step(node, k)
                    if (other == 0) cycle
                    call self%place_of(other, l, i, j)
                    if (self%finish_reached(l, i, j)) cycle
                    self%finish_reached(l, i, j) = .true.
                    self%finish_used = self%finish_used + 1
                    self%heap(self%finish_used) = other
                end do
            end do
            spent = min(max(1, rows), (visited + self%nx - 1) / self%nx)
            if (self%finish_used == 0) then
                ! Danach übertragen: begehbar wird das Erreichte (Stufe 6, zeilenweise).
                self%finish_row = 1
                self%finish_phase = 6
            end if
        case (6)
            last = band_end(self%finish_row, rows, self%nz)
            do j = self%finish_row, last
                self%walkable(:, :, j) = self%finish_reached(:, :, j)
            end do
            spent = max(0, last - self%finish_row + 1)
            self%finish_row = last + 1
            if (self%finish_row > self%nz) then
                self%finish_row = 1
                self%finish_phase = 5
            end if
        case (5)
            call self%show_doors(.false.)
            self%finish_phase = 0
            done = .true.
        end select
        if (present(used)) used = spent

    contains

        ! Die gemerkten Kanten der Zeile row anwenden und die Zeile für die nächste Runde leeren.
        subroutine apply_edge(row)
            integer, intent(in) :: row

            integer :: a, m

            do a = 1, self%nx
                do m = 1, self%layers
                    if (self%finish_edge(m, a, row)) then
                        self%walkable(m, a, row) = .false.
                        self%finish_edge(m, a, row) = .false.
                    end if
                end do
            end do
        end subroutine apply_edge

    end subroutine finish_step

    ! Letzte Zeile eines Stücks aus höchstens rows Zeilen ab first.
    pure function band_end(first, rows, nz) result(last)
        integer, intent(in) :: first, rows, nz
        integer :: last

        if (rows < 1) then
            last = first - 1
        else if (rows >= nz - first + 1) then
            last = nz
        else
            last = first + rows - 1
        end if
    end function band_end

    ! Macht aus den Verbindungen, die zu einer Tür gehören, offene (all_open) oder die, die ihre Tür sagt.
    subroutine show_doors(self, all_open)
        class(nav_field), intent(inout) :: self
        logical, intent(in) :: all_open

        integer :: k

        do k = 1, self%door_link_count
            associate (entry => self%door_links(:, k))
                if (all_open .or. self%opened(entry(1))) then
                    self%link(entry(2), entry(3), entry(4), entry(5)) = self%door_target(entry(2), entry(3), entry(4), entry(5))
                else
                    self%link(entry(2), entry(3), entry(4), entry(5)) = 0_int8
                end if
            end associate
        end do
    end subroutine show_doors

    ! Legt eine Tür an: alle Verbindungen zwischen geraden Nachbarn, deren gemeinsame Kante im Quader von low bis
    ! high liegt (je x, Höhe, z; die Höhe gilt für die Böden), und deren Böden der Höhe nach zueinander passen,
    ! gleich ob sie getrennt sind oder nicht. Die Tür ist danach zu. Liefert ihre Nummer ab 1, oder 0, wenn im Quader
    ! keine solche Verbindung liegt.
    function add_door(self, low, high) result(door)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: low(3), high(3)
        integer :: door

        door = place_door(self, low, high, .false.)
        if (door > 0) call self%refresh()
    end function add_door

    ! Legt die Tür an, ohne begehbar neu zu rechnen. Mit always bekommt sie ihre Nummer auch ohne Verbindungen (für
    ! carry: Ihre Nummer bleibt, und ein späteres Gitter, in dem ihre Mauer liegt, gibt ihr die Verbindungen).
    function place_door(self, low, high, always) result(door)
        type(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: low(3), high(3)
        logical, intent(in) :: always
        integer :: door

        integer :: span(4), first

        door = 0
        if (self%nx == 0) return
        call door_storage(self)
        first = self%door_link_count
        span = door_span(self, low, high)
        call door_rows(self, low, high, span, span(3), span(4))
        door = register_door(self, low, high, always, first)
    end function place_door

    ! Legt die Felder der Türen beim ersten Mal an.
    subroutine door_storage(self)
        type(nav_field), intent(inout) :: self

        if (allocated(self%door_target)) return
        allocate (self%door_target(4, self%layers, self%nx, self%nz), self%door_links(5, 64), self%opened(8))
        allocate (self%door_boxes(6, 8), self%locked(8))
        self%door_target = 0_int8
    end subroutine door_storage

    ! Die Verbindungen der nächsten Tür (Nummer door_count + 1) in den Zeilen first_row bis last_row ihres Grundrisses
    ! span: alle zwischen geraden Nachbarn, deren gemeinsame Kante im Quader liegt und deren Böden der Höhe nach
    ! zueinander passen. Zeilen in aufsteigender Folge ergeben dieselben Einträge wie eine Suche über das ganze Gitter.
    subroutine door_rows(self, low, high, span, first_row, last_row)
        type(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: low(3), high(3)
        integer, intent(in) :: span(4), first_row, last_row

        integer, allocatable :: more_links(:, :)
        real(c_float) :: edge(2), least, gap
        integer :: i, j, l, m, a, b, direction, best

        do j = max(1, first_row), min(self%nz, last_row)
            do i = span(1), span(2)
                do l = 1, self%count(i, j)
                    if (self%height(l, i, j) < low(2) .or. self%height(l, i, j) > high(2)) cycle
                    do direction = 1, 4
                        a = i + STEP_I(direction)
                        b = j + STEP_J(direction)
                        if (a < 1 .or. a > self%nx .or. b < 1 .or. b > self%nz) cycle
                        if (self%door_target(direction, l, i, j) /= 0) cycle
                        ! Mitte der gemeinsamen Kante.
                        edge = self%corner + self%cell * (real([i + a, j + b], c_float) - 1.0_c_float) * 0.5_c_float
                        if (any(edge < low([1, 3])) .or. any(edge > high([1, 3]))) cycle
                        best = 0
                        least = self%climb
                        do m = 1, self%count(a, b)
                            gap = abs(self%height(m, a, b) - self%height(l, i, j))
                            if (gap > least) cycle
                            least = gap
                            best = m
                        end do
                        if (best == 0) cycle
                        if (self%door_link_count == size(self%door_links, 2)) then
                            allocate (more_links(5, 2 * self%door_link_count))
                            more_links(:, :self%door_link_count) = self%door_links(:, :self%door_link_count)
                            call move_alloc(more_links, self%door_links)
                        end if
                        self%door_link_count = self%door_link_count + 1
                        self%door_links(:, self%door_link_count) = [self%door_count + 1, direction, l, i, j]
                        self%door_target(direction, l, i, j) = int(best, int8)
                    end do
                end do
            end do
        end do
    end subroutine door_rows

    ! Gibt der Tür, deren Verbindungen seit first angelegt sind, ihre Nummer (zu, nicht verschlossen); ohne
    ! Verbindungen nur mit always. Liefert die Nummer oder 0.
    function register_door(self, low, high, always, first) result(door)
        type(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: low(3), high(3)
        logical, intent(in) :: always
        integer, intent(in) :: first
        integer :: door

        logical, allocatable :: more_opened(:), more_locked(:)
        real(c_float), allocatable :: more_boxes(:, :)

        door = 0
        if (self%door_link_count == first .and. .not. always) return
        if (self%door_count == size(self%opened)) then
            allocate (more_opened(2 * self%door_count), more_boxes(6, 2 * self%door_count))
            allocate (more_locked(2 * self%door_count))
            more_opened(:self%door_count) = self%opened
            more_locked(:self%door_count) = self%locked
            more_boxes(:, :self%door_count) = self%door_boxes
            call move_alloc(more_opened, self%opened)
            call move_alloc(more_locked, self%locked)
            call move_alloc(more_boxes, self%door_boxes)
        end if
        self%door_count = self%door_count + 1
        door = self%door_count
        self%opened(door) = .false.
        self%locked(door) = .false.
        self%door_boxes(:, door) = [low, high]
    end function register_door

    ! Die Zellen (erste und letzte in x, dann in z), deren Kantenmitten im Grundriss des Quaders liegen können: Die
    ! Mitte einer Kante der Zelle i liegt in x zwischen corner + cell * (i - 1) und corner + cell * i. Dazu Spiel um
    ! eine Zelle und um die Rundungsweite der Weltkoordinaten (bei großen Koordinaten liegen mehrere Kantenmitten auf
    ! derselben Zahl; die genaue Prüfung in door_rows nimmt dann auch Zellen daneben); vorher begrenzt, damit sehr große
    ! oder nicht endliche Koordinaten keine Ganzzahl überlaufen lassen. Leer (erste > letzte), wenn nichts in Frage
    ! kommt.
    pure function door_span(self, low, high) result(span)
        type(nav_field), intent(in) :: self
        real(c_float), intent(in) :: low(3), high(3)
        integer :: span(4)

        real(c_float) :: from(2), to(2), slack(2), far(2), limit(2)

        limit = real([self%nx, self%nz] + 2, c_float)
        from = (low([1, 3]) - self%corner) / self%cell
        to = (high([1, 3]) - self%corner) / self%cell
        ! Ein Quader mit low > high fasst nichts. NaN schließt in door_rows nichts aus (jeder Vergleich ist falsch):
        ! Diese Seite ist dann offen, wie bei der Suche über das ganze Gitter.
        if (any(from > to)) then
            span = [1, 0, 1, 0]
            return
        end if
        from = merge(from, [-2.0_c_float, -2.0_c_float], from == from)
        to = merge(to, limit, to == to)
        ! Rundungsweite in Zellen: Abstand benachbarter Zahlen an der fernsten Kante des Gitters und am Quader
        ! (doppelt).
        far = abs(self%corner) + self%cell * real([self%nx, self%nz] + 1, c_float)
        ! Unendliche Ecken zählen als größte endliche Zahl (spacing einer unendlichen wäre NaN).
        slack = 2.0_c_float * max(spacing(min(far, huge(1.0_c_float))), &
            spacing(min(max(abs(from), abs(to)) * self%cell + abs(self%corner), huge(1.0_c_float)))) / self%cell
        slack = min(slack, limit)
        from = max(-2.0_c_float, min(limit, from)) - slack
        to = max(-2.0_c_float, min(limit, to)) + slack
        span(1) = max(1, floor(from(1)))
        span(2) = min(self%nx, floor(to(1)) + 2)
        span(3) = max(1, floor(from(2)))
        span(4) = min(self%nz, floor(to(2)) + 2)
    end function door_span

    ! Öffnet oder schließt die Tür mit dieser Nummer. Eine verschlossene bleibt zu.
    subroutine set_door(self, door, open)
        class(nav_field), intent(inout) :: self
        integer, intent(in) :: door
        logical, intent(in) :: open

        if (door < 1 .or. door > self%door_count) return
        self%opened(door) = open .and. .not. self%locked(door)
        call self%show_doors(.false.)
    end subroutine set_door

    ! Verschließt die Tür mit dieser Nummer oder schließt sie auf. Verschlossen ist sie zu (eine offene schließt
    ! dabei), set_door öffnet sie nicht, und find_path führt auch mit door_cost nicht hindurch. Aufgeschlossen ist
    ! sie eine geschlossene Tür wie zuvor. Begehbar ändert sich dadurch nicht (siehe Kopf der Datei).
    subroutine lock_door(self, door, locked)
        class(nav_field), intent(inout) :: self
        integer, intent(in) :: door
        logical, intent(in) :: locked

        if (door < 1 .or. door > self%door_count) return
        if (self%locked(door) .eqv. locked) return
        self%locked(door) = locked
        self%locked_count = count(self%locked(:self%door_count))
        if (locked .and. self%opened(door)) then
            self%opened(door) = .false.
            call self%show_doors(.false.)
        end if
    end subroutine lock_door

    ! Ob die Tür mit dieser Nummer verschlossen ist (eine, die es nicht gibt, ist es nicht).
    pure function door_locked(self, door) result(locked)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: door
        logical :: locked

        locked = .false.
        if (door >= 1 .and. door <= self%door_count) locked = self%locked(door)
    end function door_locked

    ! Ob die Tür mit dieser Nummer offen ist (eine, die es nicht gibt, ist es nicht).
    pure function door_open(self, door) result(open)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: door
        logical :: open

        open = .false.
        if (door >= 1 .and. door <= self%door_count) open = self%opened(door)
    end function door_open

    ! Legt eine Leiter an: vom Boden unter bottom (x, Höhe, z; der höchste, der nicht darüber liegt) zum Boden unter
    ! top. Liefert ihre Nummer ab 1, oder 0, wenn an einem der Punkte kein Boden ist. Danach wird begehbar neu
    ! gerechnet (settle und keep wie zuletzt), damit erreichbar wird, was nur über die Leiter zu erreichen ist.
    function add_ladder(self, bottom, top) result(ladder)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: bottom(3), top(3)
        integer :: ladder

        ladder = place_ladder(self, bottom, top, .false.)
        if (ladder > 0) call self%refresh()
    end function add_ladder

    ! Legt die Leiter an, ohne begehbar neu zu rechnen. Mit always bekommt sie ihre Nummer auch, wenn ein Ende nicht
    ! in diesem Gitter liegt (für carry); sie verbindet dann nichts, bis ein Gitter beide Enden enthält.
    function place_ladder(self, bottom, top, always) result(ladder)
        type(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: bottom(3), top(3)
        logical, intent(in) :: always
        integer :: ladder

        integer, allocatable :: more(:, :)
        real(c_float), allocatable :: more_points(:, :)
        logical, allocatable :: more_wanted(:)
        integer :: ends(2), end, i, j, l
        logical :: inside

        ladder = 0
        if (self%nx == 0) return
        ends = 0
        do end = 1, 2
            if (end == 1) call self%cell_of(bottom(1), bottom(3), i, j, inside)
            if (end == 2) call self%cell_of(top(1), top(3), i, j, inside)
            l = 0
            if (inside) l = self%layer_at(i, j, merge(bottom(2), top(2), end == 1))
            if (l == 0) then
                if (.not. always) return
                ends = 0
                exit
            end if
            ends(end) = self%node_of(l, i, j)
        end do
        if (.not. allocated(self%ladder_ends)) then
            allocate (self%ladder_ends(2, 8), self%ladder_points(6, 8), self%ladder_wanted(8))
        end if
        if (self%ladder_count == size(self%ladder_ends, 2)) then
            allocate (more(2, 2 * self%ladder_count), more_points(6, 2 * self%ladder_count), &
                      more_wanted(2 * self%ladder_count))
            more(:, :self%ladder_count) = self%ladder_ends(:, :self%ladder_count)
            more_points(:, :self%ladder_count) = self%ladder_points(:, :self%ladder_count)
            more_wanted(:self%ladder_count) = self%ladder_wanted(:self%ladder_count)
            call move_alloc(more, self%ladder_ends)
            call move_alloc(more_points, self%ladder_points)
            call move_alloc(more_wanted, self%ladder_wanted)
        end if
        self%ladder_count = self%ladder_count + 1
        ladder = self%ladder_count
        self%ladder_ends(:, ladder) = ends
        self%ladder_points(:, ladder) = [bottom, top]
        self%ladder_wanted(ladder) = .true.
    end function place_ladder

    ! Entfernt die Leiter mit dieser Nummer und rechnet begehbar neu.
    subroutine remove_ladder(self, ladder)
        class(nav_field), intent(inout) :: self
        integer, intent(in) :: ladder

        if (ladder < 1 .or. ladder > self%ladder_count) return
        self%ladder_ends(:, ladder) = 0
        self%ladder_wanted(ladder) = .false.
        call self%refresh()
    end subroutine remove_ladder

    ! Übernimmt Türen und Leitern aus dem Gitter old, mit denselben Nummern, für ein Gitter, das an anderer Stelle
    ! neu abgetastet wurde (die Wegfindung wandert mit): Türen mit ihrem Zustand, auch solche, deren Mauer hier nicht
    ! liegt; Leitern, auch solche, deren Enden hier fehlen (sie verbinden dann nichts). Dazu den Abstand von settle
    ! und den Punkt von keep, wenn er in diesem Gitter liegt; sonst gilt keep nicht mehr. Danach wird begehbar einmal
    ! neu gerechnet. Was dieses Gitter vorher an Türen und Leitern hatte, bleibt davor stehen; gedacht ist carry für
    ! ein frisch gebautes Gitter.
    subroutine carry(self, old)
        class(nav_field), intent(inout) :: self
        type(nav_field), intent(in) :: old

        call self%carry_setup(old)
        call self%refresh()
    end subroutine carry

    ! Der Teil von carry vor dem Abschluss: Türen, Leitern, Abstand und keep aus dem alten Gitter übernehmen. Der
    ! Portionsbau ruft statt dessen carry_begin und carry_doors in Stücken, danach finish_begin/finish_step selbst (und
    ! danach tauscht der Aufrufer die Gitter).
    subroutine carry_setup(self, old)
        class(nav_field), intent(inout) :: self
        type(nav_field), intent(in) :: old

        logical :: done
        integer :: used

        call self%carry_begin(old)
        call self%carry_doors(old, huge(1), done, used)
    end subroutine carry_setup

    ! Leitern, Abstand und keep übernehmen und die Türen vormerken (carry_doors legt sie an). Türen und Leitern
    ! berühren einander nicht; ihre Nummern sind dieselben wie bei carry in einem Zug.
    subroutine carry_begin(self, old)
        class(nav_field), intent(inout) :: self
        type(nav_field), intent(in) :: old

        integer :: k, made, i, j
        logical :: inside

        self%carry_next = 0
        if (self%nx == 0) return
        do k = 1, old%ladder_count
            made = place_ladder(self, old%ladder_points(1:3, k), old%ladder_points(4:6, k), .true.)
            if (made > 0 .and. .not. old%ladder_wanted(k)) then
                self%ladder_ends(:, made) = 0
                self%ladder_wanted(made) = .false.
            end if
        end do
        self%margin = old%margin
        self%keeps = .false.
        if (old%keeps) then
            call self%cell_of(old%kept(1), old%kept(3), i, j, inside)
            if (inside) then
                self%keeps = .true.
                self%kept = old%kept
            end if
        end if
        self%carry_next = 1
        self%carry_row = 0
    end subroutine carry_begin

    ! Legt die nächsten Türen des alten Gitters an, mit ihrem Zustand, bis cells Zellen ihrer Grundrisse durchsucht
    ! sind; eine große Tür geht zeilenweise über mehrere Aufrufe (mindestens eine Zeile je Aufruf). used nennt die
    ! Zellen, done das Ende. Neu im alten Gitter angelegte Türen kommen mit (die Grenze ist dessen Zahl beim Aufruf).
    ! Dieselben Einträge in derselben Folge wie carry in einem Zug.
    subroutine carry_doors(self, old, cells, done, used)
        class(nav_field), intent(inout) :: self
        type(nav_field), intent(in) :: old
        integer, intent(in) :: cells
        logical, intent(out) :: done
        integer, intent(out) :: used

        integer :: made, width, rows, span(4)

        used = 0
        done = .true.
        if (self%nx == 0 .or. self%carry_next == 0) return
        call door_storage(self)
        do while (self%carry_next <= old%door_count)
            associate (low => old%door_boxes(1:3, self%carry_next), high => old%door_boxes(4:6, self%carry_next))
                span = door_span(self, low, high)
                width = max(1, span(2) - span(1) + 1)
                if (self%carry_row == 0) then
                    self%carry_row = span(3)
                    self%carry_first = self%door_link_count
                end if
                if (span(3) <= span(4) .and. self%carry_row <= span(4)) then
                    ! So viele Zeilen, wie das Budget noch fasst; eine angefangene Portion nimmt keine Zeile über ihr
                    ! Budget hinaus, eine neue mindestens eine.
                    rows = (cells - used) / width
                    if (rows < 1) then
                        if (used > 0) exit
                        rows = 1
                    end if
                    rows = min(rows, span(4) - self%carry_row + 1)
                    call door_rows(self, low, high, span, self%carry_row, self%carry_row + rows - 1)
                    self%carry_row = self%carry_row + rows
                    used = used + rows * width
                    if (self%carry_row <= span(4)) exit
                else
                    used = used + 1
                end if
                made = register_door(self, low, high, .true., self%carry_first)
            end associate
            if (made > 0) then
                self%opened(made) = old%opened(self%carry_next)
                self%locked(made) = old%locked(self%carry_next)
            end if
            self%carry_next = self%carry_next + 1
            self%carry_row = 0
            if (used >= cells) exit
        end do
        if (self%door_count > 0) self%locked_count = count(self%locked(:self%door_count))
        done = self%carry_next > old%door_count
    end subroutine carry_doors

    ! Gleicht ein übernommenes Gitter vor dem Austausch mit dem alten ab, das bis dahin galt: Was dort seit
    ! carry_begin geschah (Tür geöffnet, geschlossen, verschlossen; Leiter entfernt oder angelegt; Tür angelegt; Abstand
    ! oder keep neu), gilt auch hier. Türzustände trägt es sofort ein (begehbar hängt nicht daran). changed: Etwas, das
    ! begehbar ändert, kam dazu (Leitern, Abstand, keep) oder neue Türen warten auf carry_doors; dann rechnet der
    ! Aufrufer den Abschluss neu.
    subroutine carry_sync(self, old, changed)
        class(nav_field), intent(inout) :: self
        type(nav_field), intent(in) :: old
        logical, intent(out) :: changed

        integer :: k, made, i, j
        logical :: inside, shown, keeps

        changed = .false.
        if (self%nx == 0) return
        shown = .false.
        do k = 1, min(self%door_count, old%door_count)
            if ((self%opened(k) .neqv. old%opened(k)) .or. (self%locked(k) .neqv. old%locked(k))) then
                self%opened(k) = old%opened(k)
                self%locked(k) = old%locked(k)
                shown = .true.
            end if
        end do
        if (self%door_count > 0) self%locked_count = count(self%locked(:self%door_count))
        if (shown .and. self%finish_phase == 0) call self%show_doors(.false.)
        if (old%door_count > self%door_count) then
            self%carry_next = self%door_count + 1
            self%carry_row = 0
            changed = .true.
        end if
        do k = 1, min(self%ladder_count, old%ladder_count)
            if (self%ladder_wanted(k) .and. .not. old%ladder_wanted(k)) then
                self%ladder_ends(:, k) = 0
                self%ladder_wanted(k) = .false.
                changed = .true.
            end if
        end do
        do k = self%ladder_count + 1, old%ladder_count
            made = place_ladder(self, old%ladder_points(1:3, k), old%ladder_points(4:6, k), .true.)
            if (made > 0 .and. .not. old%ladder_wanted(k)) then
                self%ladder_ends(:, made) = 0
                self%ladder_wanted(made) = .false.
            end if
            changed = .true.
        end do
        if (self%margin /= old%margin) then
            self%margin = old%margin
            changed = .true.
        end if
        keeps = .false.
        if (old%keeps) then
            call self%cell_of(old%kept(1), old%kept(3), i, j, inside)
            keeps = inside
        end if
        if (keeps .neqv. self%keeps) then
            changed = .true.
        else if (keeps) then
            if (any(old%kept /= self%kept)) changed = .true.
        end if
        self%keeps = keeps
        if (keeps) self%kept = old%kept
    end subroutine carry_sync

    ! Der Knoten am anderen Ende der Leiter ladder, wenn node eines ihrer Enden ist und man dort stehen kann; sonst 0.
    pure function ladder_step(self, node, ladder) result(other)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: node, ladder
        integer :: other

        integer :: l, i, j

        other = 0
        if (node == 0) return
        if (self%ladder_ends(1, ladder) == node) other = self%ladder_ends(2, ladder)
        if (self%ladder_ends(2, ladder) == node) other = self%ladder_ends(1, ladder)
        if (other == 0) return
        call self%place_of(other, l, i, j)
        if (.not. self%walkable(l, i, j)) other = 0
    end function ladder_step

    ! Ob zwei Knoten die Enden einer Leiter sind.
    pure function ladder_between(self, a, b) result(joined)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: a, b
        logical :: joined

        integer :: k

        joined = .false.
        do k = 1, self%ladder_count
            if (self%ladder_ends(1, k) == 0) cycle
            joined = joined .or. (self%ladder_ends(1, k) == a .and. self%ladder_ends(2, k) == b) &
                     .or. (self%ladder_ends(1, k) == b .and. self%ladder_ends(2, k) == a)
        end do
    end function ladder_between

    ! Der Boden, auf dem man vom Boden (layer, i, j) aus durch eine geschlossene Tür in der Nachbarzelle
    ! (i + di, j + dj) ankommt, wenn man dort stehen kann; sonst 0. Nur gerade Schritte. Durch eine verschlossene
    ! Tür geht es nicht.
    pure function door_step(self, layer, i, j, di, dj) result(other)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: layer, i, j, di, dj
        integer :: other

        integer :: direction, door

        other = 0
        if (self%door_count == 0 .or. (di /= 0 .and. dj /= 0)) return
        if (i + di < 1 .or. i + di > self%nx .or. j + dj < 1 .or. j + dj > self%nz) return
        direction = merge(merge(TO_EAST, TO_WEST, di > 0), merge(TO_SOUTH, TO_NORTH, dj > 0), di /= 0)
        if (self%link(direction, layer, i, j) /= 0) return
        other = self%door_target(direction, layer, i, j)
        if (other == 0) return
        if (.not. self%walkable(other, i + di, j + dj)) other = 0
        if (other == 0 .or. self%locked_count == 0) return
        door = self%door_of(direction, layer, i, j)
        if (door == 0) return
        if (self%locked(door)) other = 0
    end function door_step

    ! Nummer der Tür, zu der die Verbindung des Bodens (layer, i, j) in dieser Richtung gehört. Nur für
    ! Verbindungen einer Tür aufzurufen (door_target dort nicht 0).
    pure function door_of(self, direction, layer, i, j) result(door)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: direction, layer, i, j
        integer :: door

        integer :: k

        door = 0
        do k = 1, self%door_link_count
            if (all(self%door_links(2:5, k) == [direction, layer, i, j])) then
                door = self%door_links(1, k)
                return
            end if
        end do
    end function door_of

    ! Nummer der Tür zwischen zwei benachbarten Böden (auch schräg: dann über einen der geraden Nachbarn), 0 für keine.
    pure recursive function door_between(self, l0, i0, j0, l1, i1, j1) result(door)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: l0, i0, j0, l1, i1, j1
        integer :: door

        integer :: direction, middle

        door = 0
        if (self%door_count == 0) return
        if (i1 /= i0 .and. j1 /= j0) then
            ! Schräg: erst entlang x, dann entlang z, oder umgekehrt.
            middle = self%link(merge(TO_EAST, TO_WEST, i1 > i0), l0, i0, j0)
            if (middle > 0) door = self%door_between(l0, i0, j0, middle, i1, j0)
            if (door == 0 .and. middle > 0) door = self%door_between(middle, i1, j0, l1, i1, j1)
            middle = self%link(merge(TO_SOUTH, TO_NORTH, j1 > j0), l0, i0, j0)
            if (door == 0 .and. middle > 0) door = self%door_between(l0, i0, j0, middle, i0, j1)
            if (door == 0 .and. middle > 0) door = self%door_between(middle, i0, j1, l1, i1, j1)
            return
        end if
        if (i1 == i0 .and. j1 == j0) return
        if (i1 > i0) direction = TO_EAST
        if (i1 < i0) direction = TO_WEST
        if (j1 > j0) direction = TO_SOUTH
        if (j1 < j0) direction = TO_NORTH
        if (self%door_target(direction, l0, i0, j0) /= l1) return
        door = self%door_of(direction, l0, i0, j0)
    end function door_between

    ! In welchem freien Raum der Zelle (i, j) die Höhe h liegt: über dem obersten Boden (1), zwischen dem Boden l und
    ! der Decke darüber (l), in Festem (0); -1 für eine Zelle ohne Boden, in der nichts aufhält.
    pure function free_layer(self, i, j, h) result(layer)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: i, j
        real(c_float), intent(in) :: h
        integer :: layer

        if (self%count(i, j) == 0) then
            layer = -1
            return
        end if
        if (h >= self%height(1, i, j)) then
            layer = 1
            return
        end if
        do layer = 2, self%count(i, j)
            if (h >= self%height(layer, i, j) .and. h < self%height(layer - 1, i, j) - SLAB) return
        end do
        layer = 0
    end function free_layer

    ! Ob man von einem Punkt (x, Höhe, z; die Höhe wählt den Boden wie bei find_path) den anderen sieht, in
    ! Augenhöhe eye über dem jeweiligen Boden (Vorgabe EYE_HEIGHT). Siehe den Kopf des Moduls dazu, was aufhält.
    pure function sees(self, from, to, eye) result(visible)
        class(nav_field), intent(in) :: self
        real(c_float), intent(in) :: from(3), to(3)
        real(c_float), intent(in), optional :: eye
        logical :: visible

        real(c_float) :: rise, start(3), finish(3), point(3), t
        integer :: steps, s, a, b, pa, pb, g, pg, side_a, side_b
        logical :: inside, was_inside

        visible = .true.
        if (self%nx == 0) return
        rise = EYE_HEIGHT
        if (present(eye)) rise = eye
        start = eye_point(from)
        finish = eye_point(to)
        ! Fein genug, dass jede Zelle und jede Decke (in der Höhe) mehrmals getroffen wird.
        steps = max(1, ceiling(4.0_c_float * norm2(finish([1, 3]) - start([1, 3])) / self%cell), &
                    ceiling(abs(finish(2) - start(2)) / (0.5_c_float * SLAB)))
        call self%cell_of(start(1), start(3), pa, pb, was_inside)
        pg = -1
        if (was_inside) pg = self%free_layer(pa, pb, start(2))
        ! Bis zum Endpunkt einschließlich: Bei einer Strecke kürzer als eine Viertelzelle lief die Schleife sonst
        ! ohne Zwischenpunkt, und der Blick ging durch die Wand zwischen den beiden Zellen.
        do s = 1, steps
            t = real(s, c_float) / real(steps, c_float)
            point = start + t * (finish - start)
            call self%cell_of(point(1), point(3), a, b, inside)
            if (.not. inside) then
                was_inside = .false.
                cycle
            end if
            g = self%free_layer(a, b, point(2))
            if (g == 0) then
                visible = .false.
                return
            end if
            if (was_inside .and. (a /= pa .or. b /= pb)) then
                if (a /= pa .and. b /= pb) then
                    ! Schräg über eine Ecke: frei, wenn einer der beiden Wege über einen geraden Nachbarn frei ist.
                    side_a = self%free_layer(a, pb, point(2))
                    side_b = self%free_layer(pa, b, point(2))
                    if (.not. ((side_a /= 0 .and. .not. walled(pg, pa, pb, side_a, a, pb) &
                                .and. .not. walled(side_a, a, pb, g, a, b)) .or. &
                               (side_b /= 0 .and. .not. walled(pg, pa, pb, side_b, pa, b) &
                                .and. .not. walled(side_b, pa, b, g, a, b)))) then
                        visible = .false.
                        return
                    end if
                else if (walled(pg, pa, pb, g, a, b)) then
                    visible = .false.
                    return
                end if
            else if (was_inside .and. g /= pg .and. g > 0 .and. pg > 0) then
                ! In derselben Zelle in einen anderen freien Raum: durch einen Boden hindurch.
                visible = .false.
                return
            end if
            pa = a
            pb = b
            pg = g
            was_inside = .true.
        end do

    contains

        ! Augenpunkt über dem Boden unter p; ohne Boden über p selbst.
        pure function eye_point(p) result(e)
            real(c_float), intent(in) :: p(3)
            real(c_float) :: e(3)

            integer :: i, j, layer
            logical :: within

            e = p + [0.0_c_float, rise, 0.0_c_float]
            call self%cell_of(p(1), p(3), i, j, within)
            if (.not. within) return
            layer = self%layer_at(i, j, p(2))
            if (layer > 0) e(2) = self%height(layer, i, j) + rise
        end function eye_point

        ! Ob zwischen dem freien Raum l0 der Zelle (i0, j0) und l1 der geraden Nachbarzelle (i1, j1) in der Höhe der
        ! Sichtlinie eine Wand steht: Die Böden passen der Höhe nach zueinander, sind aber getrennt, und die Linie
        ! läuft tiefer als WALL über ihnen.
        pure function walled(l0, i0, j0, l1, i1, j1) result(shut)
            integer, intent(in) :: l0, i0, j0, l1, i1, j1
            logical :: shut

            integer :: direction

            shut = .false.
            if (l0 <= 0 .or. l1 <= 0) return
            if (abs(self%height(l0, i0, j0) - self%height(l1, i1, j1)) > self%climb) return
            if (point(2) >= max(self%height(l0, i0, j0), self%height(l1, i1, j1)) + WALL) return
            if (i1 > i0) direction = TO_EAST
            if (i1 < i0) direction = TO_WEST
            if (j1 > j0) direction = TO_SOUTH
            if (j1 < j0) direction = TO_NORTH
            shut = self%link(direction, l0, i0, j0) /= l1
        end function walled

    end function sees

    ! Die Zelle, in der der Punkt (x, z) liegt; inside sagt, ob er im Gitter liegt.
    pure subroutine cell_of(self, x, z, i, j, inside)
        class(nav_field), intent(in) :: self
        real(c_float), intent(in) :: x, z
        integer, intent(out) :: i, j
        logical, intent(out) :: inside

        i = cell_index((x - self%corner(1)) / self%cell)
        j = cell_index((z - self%corner(2)) / self%cell)
        inside = i >= 1 .and. i <= self%nx .and. j >= 1 .and. j <= self%nz
    end subroutine cell_of

    ! Die Zelle (ab 1) zum reellen Abstand offset vom Gitterrand, begrenzt: Ein Punkt weit außerhalb des Gitters (auch
    ! ±Inf und NaN aus Skripten) ergäbe sonst `floor` einer Zahl außerhalb des Wertebereichs von integer; das ist
    ! undefiniert und lieferte im Profil sanitize „signed integer overflow: -2147483648 - 8“ in nearest_walkable.
    pure function cell_index(offset) result(cell)
        real(c_float), intent(in) :: offset
        integer :: cell

        real(c_float), parameter :: CELL_LIMIT = 1.0e7_c_float
        real(c_float) :: bounded

        ! NaN ergibt mit min/max je nach Prozessor einen der beiden Werte; deshalb der eigene Zweig.
        if (offset /= offset) then
            cell = -int(CELL_LIMIT) + 1
            return
        end if
        ! Innerhalb der Grenze ist floor unverändert; außerhalb ist die Grenze ganzzahlig, floor also sie selbst.
        bounded = max(-CELL_LIMIT, min(CELL_LIMIT, offset))
        cell = floor(bounded) + 1
    end function cell_index

    ! Der Boden der Zelle (i, j), über dem ein Punkt der Höhe y liegt: der höchste, der nicht mehr als climb über
    ! ihm liegt; sonst der unterste. 0, wenn die Zelle keinen Boden hat.
    pure function layer_at(self, i, j, y) result(layer)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: i, j
        real(c_float), intent(in) :: y
        integer :: layer

        do layer = 1, self%count(i, j)
            if (self%height(layer, i, j) <= y + self%climb) return
        end do
        layer = self%count(i, j)
    end function layer_at

    ! Höhe des Bodens unter dem Punkt (x, y, z); walkable sagt, ob eine Figur dort stehen kann.
    pure subroutine height_at(self, x, y, z, height, walkable)
        class(nav_field), intent(in) :: self
        real(c_float), intent(in) :: x, y, z
        real(c_float), intent(out) :: height
        logical, intent(out) :: walkable

        integer :: i, j, layer
        logical :: inside

        height = 0.0_c_float
        walkable = .false.
        if (self%nx == 0) return
        call self%cell_of(x, z, i, j, inside)
        if (.not. inside) return
        layer = self%layer_at(i, j, y)
        if (layer == 0) return
        height = self%height(layer, i, j)
        walkable = self%walkable(layer, i, j)
    end subroutine height_at

    ! Die Lage, auf der man vom Boden (layer, i, j) aus in der Nachbarzelle (i + di, j + dj) ankommt, oder 0, wenn es
    ! dorthin nicht weitergeht. Schräg nur, wenn beide Wege über die geraden Nachbarn gehen und am selben Boden
    ! enden: So schneidet niemand eine Ecke, auch nicht die einer dünnen Wand.
    pure function neighbour(self, layer, i, j, di, dj) result(other)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: layer, i, j, di, dj
        integer :: other

        integer :: along_x, along_z, first, second

        other = 0
        if (i + di < 1 .or. i + di > self%nx .or. j + dj < 1 .or. j + dj > self%nz) return
        along_x = merge(TO_EAST, TO_WEST, di > 0)
        along_z = merge(TO_SOUTH, TO_NORTH, dj > 0)
        if (dj == 0) then
            other = self%link(along_x, layer, i, j)
        else if (di == 0) then
            other = self%link(along_z, layer, i, j)
        else
            first = self%link(along_x, layer, i, j)
            if (first == 0) return
            first = self%link(along_z, first, i + di, j)
            second = self%link(along_z, layer, i, j)
            if (second == 0) return
            second = self%link(along_x, second, i, j + dj)
            if (first == second) other = first
        end if
    end function neighbour

    ! Wie neighbour, aber nur, wenn eine Figur dort auch stehen kann; bei schrägen Schritten müssen auch die beiden
    ! geraden Nachbarn begehbar sein.
    pure function passable(self, layer, i, j, di, dj) result(other)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: layer, i, j, di, dj
        integer :: other

        integer :: side

        other = self%neighbour(layer, i, j, di, dj)
        if (other == 0) return
        if (.not. self%walkable(other, i + di, j + dj)) other = 0
        if (other == 0 .or. di == 0 .or. dj == 0) return
        side = self%neighbour(layer, i, j, di, 0)
        if (.not. self%walkable(side, i + di, j)) other = 0
        side = self%neighbour(layer, i, j, 0, dj)
        if (.not. self%walkable(side, i, j + dj)) other = 0
    end function passable

    ! Legt die Suchfelder an, wenn sie fehlen oder eine andere Gittergröße haben (der Aufbau legt nur heap an).
    subroutine ensure_search(self)
        class(nav_field), intent(inout) :: self
        integer :: total

        if (self%nx == 0) return
        total = self%layers * self%nx * self%nz
        if (allocated(self%cost)) then
            if (size(self%cost) /= total) deallocate (self%cost, self%rank, self%parent, self%place, self%closed)
        end if
        if (.not. allocated(self%cost)) allocate (self%cost(total), self%rank(total), self%parent(total), &
                                                  self%place(total), self%closed(total))
        if (allocated(self%heap)) then
            if (size(self%heap) /= total) deallocate (self%heap)
        end if
        if (.not. allocated(self%heap)) allocate (self%heap(total))
    end subroutine ensure_search

    ! Der begehbare Boden, der dem Punkt in Zelle (i, j) auf der Höhe y am nächsten liegt, im Umkreis von reach
    ! Zellen; found sagt, ob es einen gibt.
    pure subroutine nearest_walkable(self, layer, i, j, reach, y, found)
        class(nav_field), intent(in) :: self
        integer, intent(out) :: layer
        integer, intent(inout) :: i, j
        integer, intent(in) :: reach
        real(c_float), intent(in) :: y
        logical, intent(out) :: found

        integer :: a, b, l, best_i, best_j
        real(c_float) :: best, away, floor_height

        found = .false.
        layer = 0
        floor_height = y
        ! Ein Suchfenster ganz neben dem Gitter (auch bei den Enden von 32 Bit) hat keinen Boden. Die Prüfung steht
        ! vor jeder Ganzzahlrechnung mit i und j: i ± reach und (a - i)**2 liefen sonst über.
        if (reach < 0 .or. reach > huge(reach) / 4) return
        if (i < 1 - reach .or. i > self%nx + reach) return
        if (j < 1 - reach .or. j > self%nz + reach) return
        if (i >= 1 .and. i <= self%nx .and. j >= 1 .and. j <= self%nz) then
            layer = self%layer_at(i, j, y)
            if (layer > 0) then
                if (self%walkable(layer, i, j)) then
                    found = .true.
                    return
                end if
                floor_height = self%height(layer, i, j)
            end if
        end if
        ! Ein Stockwerk höher oder tiefer zählt wie ein weiter Weg: Die Höhe geht in Zellen in den Abstand ein.
        best = huge(1.0_c_float)
        best_i = i
        best_j = j
        do b = max(1, j - reach), min(self%nz, j + reach)
            do a = max(1, i - reach), min(self%nx, i + reach)
                do l = 1, self%count(a, b)
                    if (.not. self%walkable(l, a, b)) cycle
                    away = real((a - i)**2 + (b - j)**2, c_float) &
                           + (2.0_c_float * (self%height(l, a, b) - floor_height) / self%cell)**2
                    if (away >= best) cycle
                    best = away
                    best_i = a
                    best_j = b
                    layer = l
                end do
            end do
        end do
        found = best < huge(1.0_c_float)
        i = best_i
        j = best_j
    end subroutine nearest_walkable

    ! Ob eine Figur auf gerader Linie vom Boden (l0, i0, j0) zum Boden (l1, i1, j1) gehen kann, ohne Unbegehbares
    ! zu streifen.
    pure function clear_line(self, l0, i0, j0, l1, i1, j1) result(clear)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: l0, i0, j0, l1, i1, j1
        logical :: clear

        integer :: steps, s, a, b, before_a, before_b, layer

        clear = .false.
        steps = 2 * max(abs(i1 - i0), abs(j1 - j0))
        before_a = i0
        before_b = j0
        layer = l0
        do s = 1, steps
            a = nint(real(i0) + real(i1 - i0) * real(s) / real(steps))
            b = nint(real(j0) + real(j1 - j0) * real(s) / real(steps))
            if (a == before_a .and. b == before_b) cycle
            layer = self%passable(layer, before_a, before_b, a - before_a, b - before_b)
            if (layer == 0) return
            before_a = a
            before_b = b
        end do
        ! Die Linie muss auf dem gemeinten Boden enden, nicht auf dem Stockwerk darunter.
        clear = layer == l1
    end function clear_line

    ! Nummer eines Bodens für die Arbeitsfelder der Suche und zurück.
    pure function node_of(self, layer, i, j) result(node)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: layer, i, j
        integer :: node

        node = ((j - 1) * self%nx + i - 1) * self%layers + layer
    end function node_of

    pure subroutine place_of(self, node, layer, i, j)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: node
        integer, intent(out) :: layer, i, j

        integer :: column

        layer = mod(node - 1, self%layers) + 1
        column = (node - 1) / self%layers
        i = mod(column, self%nx) + 1
        j = column / self%nx + 1
    end subroutine place_of

    ! Sucht den kürzesten Weg von start nach goal (je x, Höhe, z; die Höhe wählt das Stockwerk). points(:, k) sind die
    ! Wegpunkte (x, Höhe des Bodens, z) ohne den Anfang, der letzte ist das Ziel; count ihre Zahl, 0, wenn es keinen Weg
    ! gibt. Liegen Anfang oder Ziel nicht auf begehbarem Boden, gilt die nächste begehbare Stelle. Mit door_cost geht
    ! der Weg auch durch geschlossene Türen, jede kostet so viel Weg zusätzlich (für Figuren, die Türen öffnen können);
    ! durch verschlossene (lock_door) nie. doors(k) nennt die Tür, durch die es zum Wegpunkt k geht (offen oder zu),
    ! sonst 0. Geht vom Anfang kein Weg aus, weil er auf einem kleinen Stück Erreichbarem liegt (die Oberseite einer
    ! Kiste, neben der eine Figur steht, ein Sims an einer Leiter) oder auf keinem begehbaren Boden in Reichweite, sucht
    ! find_path noch einmal von den begehbaren Böden um ihn und von den Enden einer Leiter, an der er steht (wie
    ! map_get_closest_point in Godot, NavMesh.SamplePosition in Unity, ProjectPointToNavigation in Unreal, nur mit dem
    ! Weg zum Ziel als Maß): Jeder dieser Böden beginnt mit seiner Entfernung vom Ort, und der Weg beginnt mit dem
    ! gewählten als erstem Wegpunkt (dorthin geht die Figur zuerst). Hat die erste Suche einen Weg, bleibt alles wie
    ! zuvor.
    subroutine find_path(self, start, goal, points, count, door_cost, doors, truncated)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: start(3), goal(3)
        real(c_float), intent(out) :: points(:, :)
        integer, intent(out) :: count
        real(c_float), intent(in), optional :: door_cost
        integer, intent(out), optional :: doors(:)
        logical, intent(out), optional :: truncated

        integer :: sl, si, sj, gl, gi, gj, l, i, j, di, dj, node, next, target, used, other, k, m, a, b, last, explored
        integer :: origin_i, origin_j
        integer, allocatable :: chain(:)
        real(c_float) :: step, reached, toll
        logical :: inside, found, exact_goal, through_doors, start_found, seeded

        count = 0
        if (present(truncated)) truncated = .false.
        if (present(doors)) doors = 0
        if (self%nx == 0) return
        call self%ensure_search()
        call self%cell_of(start(1), start(3), si, sj, inside)
        origin_i = si
        origin_j = sj
        call self%nearest_walkable(sl, si, sj, START_REACH, start(2), start_found)
        call self%cell_of(goal(1), goal(3), gi, gj, inside)
        exact_goal = .false.
        if (inside) then
            gl = self%layer_at(gi, gj, goal(2))
            if (gl > 0) exact_goal = self%walkable(gl, gi, gj)
        end if
        call self%nearest_walkable(gl, gi, gj, START_REACH, goal(2), found)
        if (.not. found) return
        through_doors = .false.
        toll = 0.0_c_float
        if (present(door_cost)) then
            through_doors = door_cost >= 0.0_c_float
            toll = max(door_cost, 0.0_c_float) / self%cell
        end if

        ! A* mit einem Haufen nach geschätzter Gesamtlänge; place nennt die Stelle eines Knotens im Haufen.
        target = self%node_of(gl, gi, gj)
        found = .false.
        seeded = .false.
        explored = 0
        if (start_found) then
            self%cost = huge(1.0_c_float)
            self%closed = .false.
            self%place = 0
            self%parent = 0
            node = self%node_of(sl, si, sj)
            self%cost(node) = 0.0_c_float
            used = 0
            call push(self, used, node, estimate(si, sj))
            call search()
        end if
        if (.not. found) then
            ! Ein Anfang ohne Weg auf einem kleinen Stück Erreichbarem oder ohne begehbaren Boden.
            if (start_found .and. real(explored, c_float) * self%cell**2 >= ISLAND_AREA) return
            call seed_around()
            if (used == 0) return
            seeded = .true.
            call search()
        end if
        if (.not. found) return

        call chain_to(self, target, chain)
        if (seeded .and. size(chain) > 1 .and. size(points, 2) > 1) then
            ! Erst zum gewählten Boden um den Ort, von dort weiter wie sonst.
            call self%place_of(chain(1), l, i, j)
            points(:, 1) = [self%corner(1) + (real(i, c_float) - 0.5_c_float) * self%cell, self%height(l, i, j), &
                            self%corner(2) + (real(j, c_float) - 0.5_c_float) * self%cell]
            if (present(doors)) then
                call self%smooth(chain, points(:, 2:), count, doors(2:), last)
            else
                call self%smooth(chain, points(:, 2:), count, last=last)
            end if
            count = count + 1
        else
            call self%smooth(chain, points, count, doors, last)
        end if
        ! Liegt das gewünschte Ziel selbst auf begehbarem Boden, endet der Weg genau dort, nicht in der Zellmitte.
        ! Nur wenn die Ausgabe wirklich am Ziel endet: Reichte der Puffer nicht, ist der letzte Punkt ein
        ! Zwischenpunkt, und ihn durch das Ziel zu ersetzen führte geradewegs durchs Hindernis.
        if (count > 0 .and. exact_goal .and. last == target) points([1, 3], count) = goal([1, 3])
        if (size(chain) == 1 .and. size(points, 2) > 0) then
            count = 1
            if (exact_goal) then
                points(:, 1) = [goal(1), self%height(gl, gi, gj), goal(3)]
            else
                ! Das Ziel liegt außerhalb des Gitters oder auf unbegehbarem Boden: Der Weg endet an der Zelle,
                ! auf die die Suche auswich, nicht an den Koordinaten des Ziels.
                points(:, 1) = [self%corner(1) + (real(gi, c_float) - 0.5_c_float) * self%cell, &
                                self%height(gl, gi, gj), &
                                self%corner(2) + (real(gj, c_float) - 0.5_c_float) * self%cell]
            end if
        end if
        if (present(truncated)) truncated = count == 0 .or. (size(chain) > 1 .and. last /= target)

    contains

        ! Der Haufen ist gefüllt: suchen bis zum Ziel (found) oder bis nichts mehr offen ist; explored zählt die
        ! abgeschlossenen Böden.
        subroutine search()
            do while (used > 0)
                node = pop(self, used)
                if (node == target) then
                    found = .true.
                    exit
                end if
                self%closed(node) = .true.
                explored = explored + 1
                call self%place_of(node, l, i, j)
                do dj = -1, 1
                    do di = -1, 1
                        if (di == 0 .and. dj == 0) cycle
                        step = merge(DIAGONAL, 1.0_c_float, di /= 0 .and. dj /= 0)
                        other = self%passable(l, i, j, di, dj)
                        if (other == 0 .and. through_doors) then
                            other = self%door_step(l, i, j, di, dj)
                            step = step + toll
                        end if
                        if (other == 0) cycle
                        next = self%node_of(other, i + di, j + dj)
                        if (self%closed(next)) cycle
                        reached = self%cost(node) + step
                        if (reached >= self%cost(next)) cycle
                        self%cost(next) = reached
                        self%parent(next) = node
                        call push(self, used, next, reached + estimate(i + di, j + dj))
                    end do
                end do
                ! Über Leitern: so weit wie der Weg entlang der Leiter, in Zellen.
                do k = 1, self%ladder_count
                    next = self%ladder_step(node, k)
                    if (next == 0) cycle
                    if (self%closed(next)) cycle
                    call self%place_of(next, m, a, b)
                    reached = self%cost(node) + rung_length(l, i, j, m, a, b)
                    if (reached >= self%cost(next)) cycle
                    self%cost(next) = reached
                    self%parent(next) = node
                    call push(self, used, next, reached + estimate(a, b))
                end do
            end do
        end subroutine search

        ! Die begehbaren Böden um den Ort (ihre Entfernung in Zellen APPROACH-fach) und die Enden einer Leiter, an der
        ! er steht (einfach), beginnen mit diesen Kosten; was die erste Suche schon abgeschlossen hat, führt nicht zum
        ! Ziel und bleibt weg.
        subroutine seed_around()
            logical, allocatable :: tried(:)
            real(c_float) :: spot(3), along, rise, foot(3)
            integer :: end

            call move_alloc(self%closed, tried)
            if (.not. start_found) tried = .false.
            allocate (self%closed(size(tried)))
            self%cost = huge(1.0_c_float)
            self%closed = .false.
            self%place = 0
            self%parent = 0
            used = 0
            do b = max(1, origin_j - START_REACH), min(self%nz, origin_j + START_REACH)
                do a = max(1, origin_i - START_REACH), min(self%nx, origin_i + START_REACH)
                    do l = 1, self%count(a, b)
                        if (.not. self%walkable(l, a, b)) cycle
                        if (self%height(l, a, b) > start(2) + self%climb) cycle
                        if (self%height(l, a, b) < start(2) - START_DROP) cycle
                        node = self%node_of(l, a, b)
                        if (tried(node)) cycle
                        if (.not. in_line(l, a, b)) cycle
                        spot = [self%corner(1) + (real(a, c_float) - 0.5_c_float) * self%cell, self%height(l, a, b), &
                                self%corner(2) + (real(b, c_float) - 0.5_c_float) * self%cell]
                        call offer(node, a, b, APPROACH * norm2(spot - start) / self%cell)
                    end do
                end do
            end do
            do k = 1, self%ladder_count
                if (any(self%ladder_ends(:, k) == 0)) cycle
                ! Steht der Ort an der Leiter: waagerecht nahe an der Linie vom Fuß zum oberen Ende auf seiner Höhe,
                ! zwischen Fuß und einem Stück über dem Ende.
                rise = self%ladder_points(5, k) - self%ladder_points(2, k)
                if (abs(rise) < 1.0e-3_c_float) cycle
                along = min(max((start(2) - self%ladder_points(2, k)) / rise, 0.0_c_float), 1.0_c_float)
                foot = self%ladder_points(1:3, k) + along * (self%ladder_points(4:6, k) - self%ladder_points(1:3, k))
                if (norm2(start([1, 3]) - foot([1, 3])) > LADDER_REACH) cycle
                if (start(2) < min(self%ladder_points(2, k), self%ladder_points(5, k)) - LADDER_REACH) cycle
                if (start(2) > max(self%ladder_points(2, k), self%ladder_points(5, k)) + 2.0_c_float * LADDER_REACH) cycle
                do end = 1, 2
                    node = self%ladder_ends(end, k)
                    if (tried(node)) cycle
                    call self%place_of(node, l, a, b)
                    if (.not. self%walkable(l, a, b)) cycle
                    spot = [self%corner(1) + (real(a, c_float) - 0.5_c_float) * self%cell, self%height(l, a, b), &
                            self%corner(2) + (real(b, c_float) - 0.5_c_float) * self%cell]
                    call offer(node, a, b, norm2(spot - start) / self%cell)
                end do
            end do
        end subroutine seed_around

        ! Ob man vom Boden (l, a, b) auf gerader Linie bis an die Zelle des Orts kommt: Jeder Schritt dorthin ist eine
        ! Verbindung des Gitters (keine Wand, keine geschlossene Tür, kein Absatz über climb), nur der letzte in die
        ! Zelle des Orts selbst nicht (dort steht die Kiste). Sonst läge der Boden hinter einer Wand.
        pure function in_line(l, a, b) result(open)
            integer, intent(in) :: l, a, b
            logical :: open

            integer :: steps, s, here_a, here_b, next_a, next_b, layer

            open = .true.
            steps = 2 * max(abs(origin_i - a), abs(origin_j - b))
            here_a = a
            here_b = b
            layer = l
            do s = 1, steps
                next_a = nint(real(a) + real(origin_i - a) * real(s) / real(steps))
                next_b = nint(real(b) + real(origin_j - b) * real(s) / real(steps))
                if (next_a == here_a .and. next_b == here_b) cycle
                if (next_a == origin_i .and. next_b == origin_j) return
                layer = self%neighbour(layer, here_a, here_b, next_a - here_a, next_b - here_b)
                if (layer == 0) then
                    open = .false.
                    return
                end if
                here_a = next_a
                here_b = next_b
            end do
        end function in_line

        ! Ein Anfang mit den Kosten away; der günstigste gilt, wenn ein Boden zweimal kommt.
        subroutine offer(seed, a, b, away)
            integer, intent(in) :: seed, a, b
            real(c_float), intent(in) :: away

            if (away >= self%cost(seed)) return
            self%cost(seed) = away
            self%parent(seed) = 0
            call push(self, used, seed, away + estimate(a, b))
        end subroutine offer

        ! Die Grundrissentfernung ist auch mit schräg versetzten Leitern eine Untergrenze. Im reinen Gitter ist
        ! die Schätzung aus geraden und diagonalen Schritten genauer.
        pure function estimate(a, b) result(rest)
            integer, intent(in) :: a, b
            real(c_float) :: rest
            integer :: dx, dz

            dx = abs(a - gi)
            dz = abs(b - gj)
            if (self%ladder_count > 0) then
                rest = sqrt(real(dx * dx + dz * dz, c_float))
            else
                rest = real(max(dx, dz), c_float) + (DIAGONAL - 1.0_c_float) * real(min(dx, dz), c_float)
            end if
        end function estimate

        ! Länge einer Leiter zwischen zwei Böden in Zellen: Grundriss und Höhe.
        pure function rung_length(l0, i0, j0, l1, i1, j1) result(length)
            integer, intent(in) :: l0, i0, j0, l1, i1, j1
            real(c_float) :: length

            length = sqrt(real((i1 - i0)**2 + (j1 - j0)**2, c_float) &
                          + ((self%height(l1, i1, j1) - self%height(l0, i0, j0)) / self%cell)**2)
        end function rung_length

    end subroutine find_path

    ! Der nächste Punkt auf begehbarem Boden zu point (x, Höhe, z), höchstens reach (Meter, gerade Linie) entfernt:
    ! in der Zelle eines Bodens der Punkt, der point am nächsten liegt, auf der Höhe des Bodens (wie
    ! map_get_closest_point in Godot, NavMesh.SamplePosition in Unity, ProjectPointToNavigation in Unreal). found
    ! sagt, ob es einen gibt; bei gleicher Entfernung gilt der erste in der Folge der Zellen (z, dann x, dann Lage).
    pure subroutine closest_point(self, point, reach, spot, found)
        class(nav_field), intent(in) :: self
        real(c_float), intent(in) :: point(3), reach
        real(c_float), intent(out) :: spot(3)
        logical, intent(out) :: found

        ! Höchstens so viele Zellen in jede Richtung (inset: so weit innen bleibt der Punkt in der Zelle seines Bodens).
        integer, parameter :: MAX_REACH = 64
        integer :: i, j, a, b, l, cells
        real(c_float) :: best, away, low(2), high(2), inset, here(3)
        logical :: inside

        found = .false.
        spot = point
        if (self%nx == 0 .or. .not. (reach >= 0.0_c_float)) return
        if (.not. all(abs(point) <= huge(1.0_c_float))) return
        cells = int(min(real(MAX_REACH, c_float), reach / self%cell + 1.0_c_float)) + 1
        cells = min(cells, MAX_REACH)
        call self%cell_of(point(1), point(3), i, j, inside)
        inset = 0.01_c_float * self%cell
        best = reach
        do b = max(1, j - cells), min(self%nz, j + cells)
            do a = max(1, i - cells), min(self%nx, i + cells)
                low = self%corner + [real(a - 1, c_float), real(b - 1, c_float)] * self%cell + inset
                high = low + self%cell - 2.0_c_float * inset
                do l = 1, self%count(a, b)
                    if (.not. self%walkable(l, a, b)) cycle
                    here = [min(max(point(1), low(1)), high(1)), self%height(l, a, b), min(max(point(3), low(2)), high(2))]
                    away = norm2(here - point)
                    if (away > best) cycle
                    if (found .and. away >= best) cycle
                    best = away
                    spot = here
                    found = .true.
                end do
            end do
        end do
    end subroutine closest_point

    ! Sucht vom Punkt from aus (x, Höhe, z) die nächste Stelle, von der aus threat nicht zu sehen ist (sees, in
    ! Augenhöhe eye), höchstens reach Wegstrecke entfernt, und den Weg dorthin wie find_path: points und count, 0,
    ! wenn es in Reichweite keine gibt. Ist from schon gedeckt, ist der Weg ein Punkt: die Mitte seiner Zelle.
    ! Türen gelten, wie sie gerade sind.
    subroutine find_cover(self, from, threat, reach, points, count, eye)
        class(nav_field), intent(inout) :: self
        real(c_float), intent(in) :: from(3), threat(3), reach
        real(c_float), intent(out) :: points(:, :)
        integer, intent(out) :: count
        real(c_float), intent(in), optional :: eye

        integer :: sl, si, sj, l, i, j, di, dj, node, next, used, other, target, k, m, a, b
        integer, allocatable :: chain(:)
        real(c_float) :: step, reached, limit, spot(3)
        logical :: inside, found

        count = 0
        if (self%nx == 0) return
        call self%ensure_search()
        call self%cell_of(from(1), from(3), si, sj, inside)
        call self%nearest_walkable(sl, si, sj, 8, from(2), found)
        if (.not. found) return
        limit = reach / self%cell

        ! Dijkstra: Die Böden kommen nach ihrer Wegstrecke vom Anfang an die Reihe; der erste gedeckte ist der nächste.
        self%cost = huge(1.0_c_float)
        self%closed = .false.
        self%place = 0
        self%parent = 0
        node = self%node_of(sl, si, sj)
        self%cost(node) = 0.0_c_float
        used = 0
        call push(self, used, node, 0.0_c_float)
        target = 0
        do while (used > 0)
            node = pop(self, used)
            if (self%cost(node) > limit) exit
            self%closed(node) = .true.
            call self%place_of(node, l, i, j)
            spot = [self%corner(1) + (real(i, c_float) - 0.5_c_float) * self%cell, self%height(l, i, j), &
                    self%corner(2) + (real(j, c_float) - 0.5_c_float) * self%cell]
            if (.not. self%sees(spot, threat, eye)) then
                target = node
                exit
            end if
            do dj = -1, 1
                do di = -1, 1
                    if (di == 0 .and. dj == 0) cycle
                    other = self%passable(l, i, j, di, dj)
                    if (other == 0) cycle
                    next = self%node_of(other, i + di, j + dj)
                    if (self%closed(next)) cycle
                    step = merge(DIAGONAL, 1.0_c_float, di /= 0 .and. dj /= 0)
                    reached = self%cost(node) + step
                    if (reached >= self%cost(next)) cycle
                    self%cost(next) = reached
                    self%parent(next) = node
                    call push(self, used, next, reached)
                end do
            end do
            ! Über Leitern, so weit wie ihr Grundriss und ihre Höhe in Zellen.
            do k = 1, self%ladder_count
                next = self%ladder_step(node, k)
                if (next == 0) cycle
                if (self%closed(next)) cycle
                call self%place_of(next, m, a, b)
                reached = self%cost(node) + sqrt(real((a - i)**2 + (b - j)**2, c_float) &
                                                 + ((self%height(m, a, b) - self%height(l, i, j)) / self%cell)**2)
                if (reached >= self%cost(next)) cycle
                self%cost(next) = reached
                self%parent(next) = node
                call push(self, used, next, reached)
            end do
        end do
        if (target == 0) return

        call chain_to(self, target, chain)
        if (size(chain) == 1) then
            if (size(points, 2) == 0) return
            count = 1
            points(:, 1) = spot
            return
        end if
        call self%smooth(chain, points, count)
    end subroutine find_cover

    ! Die Kette der Böden vom Anfang einer Suche bis zum Knoten target (über die Eltern zurück, dann umgedreht).
    subroutine chain_to(self, target, chain)
        type(nav_field), intent(in) :: self
        integer, intent(in) :: target
        integer, allocatable, intent(out) :: chain(:)

        integer :: length, node, k

        length = 0
        node = target
        do while (node /= 0)
            length = length + 1
            node = self%parent(node)
        end do
        allocate (chain(length))
        node = target
        do k = length, 1, -1
            chain(k) = node
            node = self%parent(node)
        end do
    end subroutine chain_to

    ! Glätten: Von jedem Wegpunkt aus gilt der fernste Punkt der Kette, den man auf gerader Linie erreicht; durch
    ! eine geschlossene Tür führt nie eine gerade Linie, dort bleibt der Schritt. doors(k) nennt die Tür auf dem Weg
    ! zum Wegpunkt k.
    subroutine smooth(self, chain, points, count, doors, last)
        class(nav_field), intent(in) :: self
        integer, intent(in) :: chain(:)
        real(c_float), intent(out) :: points(:, :)
        integer, intent(out) :: count
        integer, intent(out), optional :: doors(:)
        integer, intent(out), optional :: last

        integer :: anchor, probe, al, ai, aj, pl, pi, pj, l, i, j, m, door, length

        count = 0
        if (present(last)) last = 0
        length = size(chain)
        anchor = 1
        do while (anchor < length .and. count < size(points, 2))
            call self%place_of(chain(anchor), al, ai, aj)
            probe = length
            ! Nicht über eine Leiter hinweg: höchstens bis zu ihrem Fuß, und von dort nur ihr Schritt.
            do m = anchor + 1, length
                if (self%ladder_count == 0) exit
                if (self%ladder_between(chain(m - 1), chain(m))) then
                    probe = max(m - 1, anchor + 1)
                    exit
                end if
            end do
            do while (probe > anchor + 1)
                if (self%ladder_between(chain(anchor), chain(probe))) exit
                call self%place_of(chain(probe), pl, pi, pj)
                if (self%clear_line(al, ai, aj, pl, pi, pj)) exit
                probe = probe - 1
            end do
            door = 0
            do m = anchor + 1, probe
                if (door /= 0) exit
                call self%place_of(chain(m - 1), pl, pi, pj)
                call self%place_of(chain(m), l, i, j)
                door = self%door_between(pl, pi, pj, l, i, j)
            end do
            anchor = probe
            call self%place_of(chain(anchor), l, i, j)
            count = count + 1
            points(:, count) = [self%corner(1) + (real(i, c_float) - 0.5_c_float) * self%cell, self%height(l, i, j), &
                                self%corner(2) + (real(j, c_float) - 0.5_c_float) * self%cell]
            if (present(last)) last = chain(anchor)
            if (present(doors)) then
                if (count <= size(doors)) doors(count) = door
            end if
        end do
        if (anchor < length) call limit_miss("Wegpunkte", 1, size(points, 2))
    end subroutine smooth

    ! Haufen nach rank für die Suchen (used: belegte Plätze).
    subroutine push(self, used, item, value)
        type(nav_field), intent(inout) :: self
        integer, intent(inout) :: used
        integer, intent(in) :: item
        real(c_float), intent(in) :: value

        integer :: at, up, moved

        self%rank(item) = value
        at = self%place(item)
        if (at == 0) then
            used = used + 1
            at = used
        end if
        ! Nach oben steigen lassen, solange der Wert kleiner ist als der des Elternknotens.
        do while (at > 1)
            up = at / 2
            if (self%rank(self%heap(up)) <= value) exit
            moved = self%heap(up)
            self%heap(at) = moved
            self%place(moved) = at
            at = up
        end do
        self%heap(at) = item
        self%place(item) = at
    end subroutine push

    function pop(self, used) result(item)
        type(nav_field), intent(inout) :: self
        integer, intent(inout) :: used
        integer :: item

        integer :: last, at, child, moved

        item = self%heap(1)
        self%place(item) = 0
        last = self%heap(used)
        used = used - 1
        if (used == 0) return
        at = 1
        do
            child = 2 * at
            if (child > used) exit
            if (child < used) then
                if (self%rank(self%heap(child + 1)) < self%rank(self%heap(child))) child = child + 1
            end if
            if (self%rank(self%heap(child)) >= self%rank(last)) exit
            moved = self%heap(child)
            self%heap(at) = moved
            self%place(moved) = at
            at = child
        end do
        self%heap(at) = last
        self%place(last) = at
    end function pop

end module nav_grid
