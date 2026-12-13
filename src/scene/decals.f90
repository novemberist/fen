! Decals: Bilder, die auf die Welt projiziert werden (Flecken, Risse, Markierungen, Plakate). Jedes ist ein Quader
! in der Welt; was von der Szene in ihm liegt, bekommt das Bild entlang seiner y-Achse aufgelegt. Hier stehen die
! Decals und die Auswahl je Bild (im Blick, in Reichweite) als Zahlenreihe für den Renderer; gezeichnet wird in
! einem eigenen Durchgang nach der Szene (shaders/decals.vert, decals.frag). Reine Rechnung ohne Grafik.
module decals
    use, intrinsic :: iso_c_binding, only: c_associated, c_float, c_null_ptr, c_ptr
    use :: math3d, only: compose, inverse_affine
    implicit none
    private

    public :: decal_set, decal_group, decal_text, named, names

    integer, parameter, public :: MAX_DECALS = 2048
    ! So viele kommen höchstens zugleich ins Bild, in so vielen Gruppen (aufeinanderfolgende mit demselben Bild
    ! und derselben Mischart).
    integer, parameter, public :: MAX_SHOWN = 512
    integer, parameter, public :: MAX_GROUPS = 128
    ! Zahlen je Decal im Buffer: drei Zeilen Welt nach Quader, drei Zeilen Quader nach Welt, Farbe, Einstellungen
    ! (Ausblenden in die Ferne, kleinster Anteil der Flächennormale an der Projektionsachse, Mischart, frei).
    integer, parameter, public :: DECAL_FLOATS = 32
    ! Über diesen Anteil der Sichtweite blendet ein Decal vor seinem Ende aus.
    real(c_float), parameter :: FADE_SHARE = 0.2_c_float
    ! Laufende Nummer der Entstehung über alle Sätze; nicht im Satz, weil das Weltleeren den Satz neu anlegt und
    ! eine neu vergebene Nummer (Platz) sonst wieder dieselbe Entstehung trüge.
    integer, save :: last_serial = 0

    ! Ein Name ohne feste Länge (Bildnamen recipe:… sind länger als 256 Zeichen); nicht belegt heißt leer.
    ! of_set kennzeichnet den Bildplatz eines Textursatzes; er hat keinen Namen und ist trotzdem belegt.
    type :: decal_text
        character(len=:), allocatable :: text
        logical :: of_set = .false.
    end type decal_text

    type :: decal
        logical :: used = .false.
        ! Nummer des Bildes beim Aufrufer (der die Texturen hält).
        integer :: image = 0
        integer :: texture_id = 0 ! Hält einen prozeduralen Satz, bis dieses Decal entfernt wird.
        real(c_float) :: matrix(4, 4) = 0.0_c_float
        real(c_float) :: color(4) = 1.0_c_float
        ! multiply: Das Bild dunkelt ab, was darunter liegt (Schmutz, Öl, Ruß), statt es zu übermalen.
        logical :: multiply = .false.
        real(c_float) :: far = 80.0_c_float
        ! Flächen, deren Normale weniger als so weit zur Projektionsachse zeigt, bleiben frei (keine Schlieren an
        ! Seitenwänden).
        real(c_float) :: least_facing = 0.3_c_float
        ! Das Aussehen kommt aus einer .material. program ist die Kennung des Farbprogramms (0 keins), maps die
        ! Programmkarten 1 und 2 (sample), normal_map und surface_map die Karten des gebackenen Satzes, surface Rauheit
        ! und Metall, emission das Eigenleuchten, params die Parameter param 0..3. writes: Bits 1 Farbe, 2 Rauheit und
        ! Metall, 4 Normale vor dem Licht, 8 leuchtet.
        logical :: material = .false.
        integer :: program = 0
        type(c_ptr) :: maps(2) = c_null_ptr
        type(c_ptr) :: normal_map = c_null_ptr, surface_map = c_null_ptr
        real(c_float) :: surface(2) = [1.0_c_float, 0.0_c_float]
        real(c_float) :: emission(3) = 0.0_c_float
        real(c_float) :: params(4, 4) = 0.0_c_float
        integer :: writes = 0
        ! Plätze der Programmkarten im Texturvorrat (0: keine). Freigegeben wird ein Platz, wenn kein lebendes Decal ihn
        ! mehr nennt (api_decals.release_unheld_maps).
        integer :: map_slots(2) = 0
        ! Nummer der Entstehung (0: frei); unterscheidet ein Decal von einem späteren auf demselben Platz.
        integer :: serial = 0
    end type decal

    ! lead: das erste Decal der Gruppe; alle teilen sein Material.
    type :: decal_group
        integer :: image = 0
        logical :: multiply = .false.
        integer :: first = 0
        integer :: count = 0
        integer :: lead = 0
    end type decal_group

    type :: decal_set
        type(decal), allocatable :: items(:)
        integer :: highest = 0
    contains
        procedure :: create
        procedure :: remove
        procedure :: place
        procedure :: fill
    end type decal_set

contains

    ! Ob der Platz belegt ist: ein Name (nicht leer) oder ein Textursatz.
    pure logical function named(name)
        type(decal_text), intent(in) :: name

        named = name%of_set
        if (allocated(name%text)) named = len(name%text) > 0
    end function named

    ! Ob der Name genau text ist (ganze Länge, keine Auffüllung mit Leerzeichen); der Platz eines Textursatzes hat keinen.
    pure logical function names(name, text)
        type(decal_text), intent(in) :: name
        character(len=*), intent(in) :: text

        names = .false.
        if (.not. allocated(name%text)) return
        if (len(name%text) /= len(text)) return
        names = name%text == text
    end function names

    ! Legt ein Decal mit dem Bild image an (noch ohne Ort); liefert seine Nummer oder 0.
    function create(self, image) result(id)
        class(decal_set), intent(inout) :: self
        integer, intent(in) :: image
        integer :: id

        integer :: i

        if (.not. allocated(self%items)) allocate (self%items(MAX_DECALS))
        id = 0
        do i = 1, MAX_DECALS
            if (.not. self%items(i)%used) then
                id = i
                exit
            end if
        end do
        if (id == 0) return
        last_serial = last_serial + 1
        self%items(id) = decal(used=.true., image=image, serial=last_serial)
        self%highest = max(self%highest, id)
    end function create

    subroutine remove(self, id)
        class(decal_set), intent(inout) :: self
        integer, intent(in) :: id

        if (id < 1 .or. id > self%highest) return
        self%items(id) = decal()
        do while (self%highest > 0)
            if (self%items(self%highest)%used) exit
            self%highest = self%highest - 1
        end do
    end subroutine remove

    ! Stellt das Decal auf: Mitte, Drehung (Winkel um x, y, z wie bei Entities) und Kantenlängen des Quaders. Das
    ! Bild liegt in der Ebene seiner x- und z-Achse und wird entlang seiner y-Achse projiziert; size(2) ist, wie
    ! tief es reicht.
    subroutine place(self, id, position, rotation, size)
        class(decal_set), intent(inout) :: self
        integer, intent(in) :: id
        real(c_float), intent(in) :: position(3), rotation(3), size(3)

        if (id < 1 .or. id > self%highest) return
        if (.not. self%items(id)%used) return
        self%items(id)%matrix = compose(position, rotation, max(abs(size), 1.0e-4_c_float))
    end subroutine place

    ! Schreibt die Decals, die in den Sichtebenen planes und in Reichweite von eye liegen, als Zahlenreihe nach
    ! data (DECAL_FLOATS je Decal) und teilt sie in Gruppen, die sich Bild und Mischart teilen. Die Reihenfolge ist
    ! die der Nummern: Was später angelegt wurde, liegt obenauf.
    ! Mit missed: wie viele Decals im Blick nicht mehr unterkamen (mehr als MAX_SHOWN oder mehr als MAX_GROUPS Gruppen).
    subroutine fill(self, planes, eye, data, shown, groups, group_count, missed)
        class(decal_set), intent(in) :: self
        real(c_float), intent(in) :: planes(4, 6), eye(3)
        real(c_float), intent(out) :: data(:)
        integer, intent(out) :: shown, group_count
        type(decal_group), intent(out) :: groups(:)
        integer, intent(out), optional :: missed

        real(c_float) :: center(3), radius, distance, fade, back(4, 4)
        integer :: id, plane, base, row
        logical :: outside, full

        shown = 0
        group_count = 0
        full = .false.
        if (present(missed)) missed = 0
        if (.not. allocated(self%items)) return
        do id = 1, self%highest
            associate (d => self%items(id))
                if (.not. d%used .or. d%matrix(4, 4) == 0.0_c_float) cycle
                center = d%matrix(1:3, 4)
                radius = 0.5_c_float * sqrt(sum(d%matrix(1:3, 1:3)**2))
                distance = norm2(center - eye) - radius
                fade = min(1.0_c_float, (d%far - distance) / (FADE_SHARE * d%far))
                if (fade <= 0.0_c_float) cycle
                outside = .false.
                do plane = 1, 6
                    if (dot_product(planes(1:3, plane), center) + planes(4, plane) < -radius) then
                        outside = .true.
                        exit
                    end if
                end do
                if (outside) cycle
                ! Ist kein Platz mehr, zählt der Rest nur noch (wenn jemand danach fragt).
                if (.not. full) full = shown == min(MAX_SHOWN, size(data) / DECAL_FLOATS)
                if (.not. full .and. group_count > 0) then
                    if (.not. joins(groups(group_count), d)) full = group_count == min(MAX_GROUPS, size(groups))
                end if
                if (full) then
                    if (.not. present(missed)) exit
                    missed = missed + 1
                    cycle
                end if
                if (group_count == 0) then
                    group_count = 1
                    groups(1) = decal_group(d%image, d%multiply, shown, 0, id)
                else if (.not. joins(groups(group_count), d)) then
                    group_count = group_count + 1
                    groups(group_count) = decal_group(d%image, d%multiply, shown, 0, id)
                end if
                groups(group_count)%count = groups(group_count)%count + 1
                base = shown * DECAL_FLOATS
                shown = shown + 1
                back = inverse_affine(d%matrix)
                do row = 1, 3
                    data(base + 4 * row - 3:base + 4 * row) = back(row, :)
                    data(base + 12 + 4 * row - 3:base + 12 + 4 * row) = d%matrix(row, :)
                end do
                data(base + 25:base + 28) = d%color
                data(base + 29:base + 32) = [fade, d%least_facing, merge(1.0_c_float, 0.0_c_float, d%multiply), 0.0_c_float]
            end associate
        end do

    contains

        ! Ob das Decal in die Gruppe passt: gleiches Bild, gleiche Mischart und gleiches Material wie das erste der
        ! Gruppe.
        logical function joins(group, next)
            type(decal_group), intent(in) :: group
            type(decal), intent(in) :: next

            joins = group%image == next%image .and. (group%multiply .eqv. next%multiply)
            if (joins) joins = same_look(self%items(group%lead), next)
        end function joins
    end subroutine fill

    ! Ob zwei Decals dasselbe Material haben; ohne Material immer.
    pure logical function same_look(a, b)
        type(decal), intent(in) :: a, b

        same_look = a%material .eqv. b%material
        if (.not. same_look .or. .not. a%material) return
        same_look = a%program == b%program .and. a%writes == b%writes .and. all(a%surface == b%surface) &
                    .and. all(a%emission == b%emission) .and. all(a%params == b%params) &
                    .and. same_pointer(a%maps(1), b%maps(1)) .and. same_pointer(a%maps(2), b%maps(2)) &
                    .and. same_pointer(a%normal_map, b%normal_map) .and. same_pointer(a%surface_map, b%surface_map)
    end function same_look

    pure logical function same_pointer(a, b)
        type(c_ptr), intent(in) :: a, b

        if (c_associated(a)) then
            same_pointer = c_associated(a, b)
        else
            same_pointer = .not. c_associated(b)
        end if
    end function same_pointer

end module decals
