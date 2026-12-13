! Stilvorrat der Oberfläche: Rollen mit Werten je Zustand, ohne Grafik. Ein Element trägt eine Rolle
! (Nummer im Vorrat dieses Speichers) und darf einzelne Werte selbst überschreiben; gezeichnet wird mit dem Wert,
! den der Zustand des Elements auswählt (ui_style.f90). Ohne Rolle ändert sich nichts.
!
! Rollen werden über Namen angelegt (set-element-style mit dem Namen), damit ein neues Thema dieselben Rollen neu
! füllen kann und die Elemente ihre Rolle behalten. Ein Zustand ohne eigene Angabe erbt den Wert des normalen.
module ui_style_data
    use, intrinsic :: iso_c_binding, only: c_float
    implicit none
    private

    public :: style_values, style_role, style_store, style_arrays, STYLE_STATES, STYLE_NORMAL, STYLE_HOVER, STYLE_PRESSED, STYLE_FOCUSED, &
              STYLE_DISABLED, STYLE_SELECTED
    public :: STYLE_FILL, STYLE_BORDER, STYLE_BORDER_WIDTH, STYLE_RADIUS, STYLE_TEXT, STYLE_PADDING, STYLE_FONT, STYLE_SIZE
    public :: STYLE_SHADOW, STYLE_SHADOW_COLOR, STYLE_EDGE, STYLE_GRADIENT, STYLE_BEVEL, STYLE_CORNERS, &
              STYLE_CORNER_COLOR, STYLE_LINE, STYLE_DECO_FIRST, STYLE_DECO_COUNT
    public :: STYLE_TEXT_WEIGHT, STYLE_TEXT_OUTLINE, STYLE_TEXT_OUTLINE_COLOR, STYLE_TEXT_SHADOW, &
              STYLE_TEXT_SHADOW_COLOR, STYLE_TEXT_GLOW, STYLE_TEXT_GLOW_COLOR, STYLE_SYMBOL_STAGES
    public :: STYLE_PROPERTIES, STYLE_ROLE_LIMIT, STYLE_PALETTE_SIZE, deco_valid

    integer, parameter :: STYLE_STATES = 6
    integer, parameter :: STYLE_NORMAL = 0, STYLE_HOVER = 1, STYLE_PRESSED = 2, STYLE_FOCUSED = 3, STYLE_DISABLED = 4, &
                          STYLE_SELECTED = 5
    ! Eigenschaften, die ein Stil trägt (Nummern in der Skript-API). 8 und 9 sind der Schatten: Menü, Popup
    ! und Hinweis brauchen denselben Schatten wie die Adwaita-Formsprache, ohne dass jedes Widget ihn selbst setzt.
    ! 10 ist die Kante: oben und unten je ein Anteil Richtung Weiß (positiv) oder Schwarz
    ! (negativ), dazu die Breite in dp. Sie zeichnet der Fragment-Shader eines Rechtecks, ohne ein zusätzliches
    ! Exemplar; ein gedrückter Knopf dreht die Vorzeichen um und wirkt dadurch vertieft.
    integer, parameter :: STYLE_FILL = 0, STYLE_BORDER = 1, STYLE_BORDER_WIDTH = 2, STYLE_RADIUS = 3, STYLE_TEXT = 4, &
                          STYLE_PADDING = 5, STYLE_FONT = 6, STYLE_SIZE = 7, STYLE_SHADOW = 8, STYLE_SHADOW_COLOR = 9, &
                          STYLE_EDGE = 10
    ! 11 Verlauf der Füllung (Anteil oben, Anteil unten, Zeilen in dp, frei; der Faktor 1 + Anteil gilt für die
    ! dargestellte Helligkeit), 12 Fase (Anteil links, rechts Richtung Weiß/Schwarz, Breite in dp), 13 Eckwinkel (Länge,
    ! Stärke in dp), 14 Farbe der Eckwinkel, 15 Linie (Breite in dp: das Rechteck wird auf einen Streifen in der Mitte
    ! seiner kurzen Seite gekürzt, ein Teiler). Gespeichert als `deco(:, property - 10)`; ohne diese Eigenschaften wird
    ! nichts davon gezeichnet.
    integer, parameter :: STYLE_GRADIENT = 11, STYLE_BEVEL = 12, STYLE_CORNERS = 13, STYLE_CORNER_COLOR = 14, &
                          STYLE_LINE = 15
    ! Effekte des Texts, nur bei einer SDF-Schrift (font-sdf); Maße in Zeilenhöhen wie die Textgröße.
    ! 16 Gewicht in Geviert, 17 Breite des Umrisses, 18 seine Farbe, 19 Schatten (Versatz x, y, Weichheit), 20 seine
    ! Farbe, 21 Reichweite des Leuchtens, 22 seine Farbe. Bei einer Seite werden sie still übergangen.
    integer, parameter :: STYLE_TEXT_WEIGHT = 16, STYLE_TEXT_OUTLINE = 17, STYLE_TEXT_OUTLINE_COLOR = 18, &
                          STYLE_TEXT_SHADOW = 19, STYLE_TEXT_SHADOW_COLOR = 20, STYLE_TEXT_GLOW = 21, &
                          STYLE_TEXT_GLOW_COLOR = 22
    ! 23 Stufen eines einfarbigen Symbols (Deckkraft der 70-%- und der 40-%-Stufe, dritter
    ! Wert 1: die einfarbige Fassung für die volle Akzentfläche). Ohne Angabe gelten die Stufen des Themas.
    integer, parameter :: STYLE_SYMBOL_STAGES = 23
    integer, parameter :: STYLE_DECO_FIRST = 11, STYLE_DECO_COUNT = 13
    integer, parameter :: STYLE_PROPERTIES = 24
    integer, parameter :: STYLE_ROLE_LIMIT = 256
    ! Kleine Palette des Stils für Text von Zellrastern: 17 lineare Farben (Platz 16 für Warnzeilen). Ein Thema darf
    ! sie setzen; ohne Angabe gelten neutrale Werte, die auf hellem wie dunklem Grund lesbar sind.
    integer, parameter :: STYLE_PALETTE_SIZE = 17

    ! Die Werte eines Stils in einem Zustand; has_* sagt, ob dieser Zustand die Eigenschaft setzt.
    type :: style_values
        real(c_float) :: fill(4) = 1.0_c_float
        real(c_float) :: border(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        real(c_float) :: border_width = 0.0_c_float
        real(c_float) :: radius(4) = 0.0_c_float
        real(c_float) :: text(4) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        real(c_float) :: padding(4) = 0.0_c_float
        integer :: font = 0
        real(c_float) :: size = 0.0_c_float
        ! Schatten wie im Pinsel (ui_shapes): Versatz x, y, Weichheit, Ausdehnung und die Farbe mit Deckkraft
        ! (Deckkraft 0: kein Schatten).
        real(c_float) :: shadow(4) = 0.0_c_float
        real(c_float) :: shadow_color(4) = 0.0_c_float
        ! Kante: oben, unten (Anteil Richtung Weiß positiv, Richtung Schwarz negativ), Breite in dp, frei.
        real(c_float) :: edge(4) = 0.0_c_float
        ! Eigenschaften 11 bis 23 (STYLE_GRADIENT bis STYLE_SYMBOL_STAGES), Platz property - STYLE_DECO_FIRST + 1.
        ! (Grenze 13 = STYLE_DECO_COUNT als Zahl: gfortran 16 liest Modulinhalt mit benannter Grenze nicht zurück.)
        real(c_float) :: deco(4, 13) = 0.0_c_float
        logical :: has_deco(13) = .false.
        logical :: has_fill = .false., has_border = .false., has_border_width = .false., has_radius = .false.
        logical :: has_text = .false., has_padding = .false., has_font = .false., has_size = .false.
        logical :: has_shadow = .false., has_shadow_color = .false., has_edge = .false.
    end type style_values

    type :: style_role
        character(len=:), allocatable :: name
        logical :: defined = .false.
        type(style_values) :: values(0:STYLE_STATES - 1)
    end type style_role

    ! Alle Rollen eines Themas. version zählt Änderungen: Die Zeichenliste nimmt danach alles Gestylte neu auf.
    type :: style_store
        type(style_role), allocatable :: roles(:)
        integer :: count = 0
        integer :: version = 0
        ! Palette für Zellraster (4 × STYLE_PALETTE_SIZE: r, g, b, Deckkraft linear).
        real(c_float), allocatable :: palette(:, :)
    contains
        procedure :: init
        procedure :: find
        procedure :: create
        procedure :: set_value
        procedure :: set_palette
        procedure :: palette_color
    end type style_store

    ! Hinweis zu `edge`: Die Zeilen 1 bis 4 sind die Kante (Eigenschaft 10); danach folgen die Überschreibungen der
    ! Eigenschaften 11 bis 15 zu je vier Zeilen (Eigenschaft STYLE_DECO_FIRST + k - 1 liegt in Zeile 4 * k + 1 bis
    ! 4 * k + 4). Sie stehen hier, weil gfortran 16.2 eine Moduldatei mit mehr als 26 Komponenten dieses Typs nicht
    ! zurückliest ("Rechte Klammer erwartet"); ein 27. Feld ging deshalb nicht.
    ! Je Platz: Rolle, die zuletzt gezeichnete Stilmask, Überschreibungen des Skripts und die vom Skript gesetzten
    ! Layoutangaben (Padding, Schrift, Größe), die ein Stil nicht überschreibt.
    type :: style_arrays
        integer, allocatable :: role(:), seen(:), mask(:), layout_set(:)
        logical, allocatable :: dirty(:)
        integer, allocatable :: members(:)
        integer :: member_count = 0
        integer :: version_seen = 0
        ! Textelemente, deren Layoutschrift ein Themenwechsel (oder ein Rollenwechsel) auf eine andere Seite gelegt hat.
        ! Die Stilrechnung kennt keine Schriftseiten; die Zeichenliste fordert die Zeichen dieser dichten Liste deshalb
        ! nicht selbst an. Die Schicht, die die Seiten hält (text_overlay), tut es nach dem Layout und rechnet es neu,
        ! sobald eine Seite Zeichen dazubekommen hat (Themenwechsel mit neuer Schrift-ID).
        integer, allocatable :: font_changed(:)
        integer :: font_change_count = 0
        real(c_float), allocatable :: fill(:, :), border(:, :), radius(:, :), text(:, :), border_width(:), padding(:, :)
        integer, allocatable :: font(:)
        real(c_float), allocatable :: size(:)
        real(c_float), allocatable :: shadow(:, :), shadow_color(:, :), edge(:, :)
    contains
        procedure :: init => init_arrays
        procedure :: reset
        procedure :: add_member
        procedure :: drop_member
        procedure :: note_font_change
    end type style_arrays

contains

    subroutine init(self, n)
        class(style_store), intent(inout) :: self
        integer, intent(in) :: n

        integer :: i

        allocate (self%roles(STYLE_ROLE_LIMIT), self%palette(4, 0:STYLE_PALETTE_SIZE - 1))
        do i = 1, STYLE_ROLE_LIMIT
            call reset_role(self%roles(i))
        end do
        self%count = 0
        self%version = 0
        call reset_palette(self%palette)
    end subroutine init

    ! Vorgabepalette: 0 heller Text, 1 Schwarz, 2 Grau, 3 Rot, 4 Grün, 5 Gelb, 6 Blau, 7 Magenta, 8 Cyan,
    ! 9 dunkles Grau, 10 bis 15 dieselben Farben heller, 16 Ocker (Warnung). Werte linear (die Zeichenliste mischt
    ! linear).
    subroutine reset_palette(palette)
        real(c_float), intent(out) :: palette(:, 0:)
        palette(:, 0) = [0.85_c_float, 0.85_c_float, 0.85_c_float, 1.0_c_float]
        palette(:, 1) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        palette(:, 2) = [0.45_c_float, 0.45_c_float, 0.45_c_float, 1.0_c_float]
        palette(:, 3) = [0.75_c_float, 0.10_c_float, 0.10_c_float, 1.0_c_float]
        palette(:, 4) = [0.15_c_float, 0.70_c_float, 0.20_c_float, 1.0_c_float]
        palette(:, 5) = [0.85_c_float, 0.75_c_float, 0.10_c_float, 1.0_c_float]
        palette(:, 6) = [0.20_c_float, 0.40_c_float, 0.90_c_float, 1.0_c_float]
        palette(:, 7) = [0.70_c_float, 0.25_c_float, 0.75_c_float, 1.0_c_float]
        palette(:, 8) = [0.10_c_float, 0.65_c_float, 0.70_c_float, 1.0_c_float]
        palette(:, 9) = [0.25_c_float, 0.25_c_float, 0.25_c_float, 1.0_c_float]
        palette(:, 10) = [1.0_c_float, 0.35_c_float, 0.35_c_float, 1.0_c_float]
        palette(:, 11) = [0.40_c_float, 0.95_c_float, 0.45_c_float, 1.0_c_float]
        palette(:, 12) = [1.0_c_float, 0.95_c_float, 0.40_c_float, 1.0_c_float]
        palette(:, 13) = [0.45_c_float, 0.65_c_float, 1.0_c_float, 1.0_c_float]
        palette(:, 14) = [0.95_c_float, 0.55_c_float, 0.95_c_float, 1.0_c_float]
        palette(:, 15) = [0.45_c_float, 0.90_c_float, 0.95_c_float, 1.0_c_float]
        palette(:, 16) = [0.80_c_float, 0.55_c_float, 0.05_c_float, 1.0_c_float]
    end subroutine reset_palette

    ! Farbe einer Palettennummer setzen; ungültige Nummern und nicht endliche Werte bleiben ohne Wirkung. Deckkraft
    ! wird, wie bei Farben der Zeichenliste, gerade gemischt.
    subroutine set_palette(self, index, r, g, b, a)
        class(style_store), intent(inout) :: self
        integer, intent(in) :: index
        real(c_float), intent(in) :: r, g, b, a

        if (.not. allocated(self%palette)) return
        if (index < 0 .or. index >= STYLE_PALETTE_SIZE) return
        if (.not. all(abs([r, g, b, a]) <= huge(r))) return
        self%palette(:, index) = [r, g, b, a]
    end subroutine set_palette

    ! Farbe einer Palettennummer; ungültige Nummern liefern Schwarz.
    pure function palette_color(self, index) result(color)
        class(style_store), intent(in) :: self
        integer, intent(in) :: index
        real(c_float) :: color(4)

        color = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        if (.not. allocated(self%palette)) return
        if (index < 0 .or. index >= STYLE_PALETTE_SIZE) return
        color = self%palette(:, index)
    end function palette_color

    subroutine reset_role(role)
        type(style_role), intent(inout) :: role
        integer :: s

        if (allocated(role%name)) deallocate (role%name)
        role%defined = .false.
        do s = 0, STYLE_STATES - 1
            role%values(s) = style_values()
        end do
    end subroutine reset_role

    ! Rolle dieses Namens (1 bis count); 0, wenn es sie nicht gibt. Ein leerer Name bedeutet keine Rolle.
    pure function find(self, name) result(role)
        class(style_store), intent(in) :: self
        character(len=*), intent(in) :: name
        integer :: role

        integer :: i

        role = 0
        if (len(name) == 0) return
        do i = 1, self%count
            if (.not. allocated(self%roles(i)%name)) cycle
            if (self%roles(i)%name == name) then
                role = i
                return
            end if
        end do
    end function find

    ! Legt die Rolle dieses Namens an oder liefert ihre Nummer; 0, wenn kein Platz mehr ist.
    function create(self, name) result(role)
        class(style_store), intent(inout) :: self
        character(len=*), intent(in) :: name
        integer :: role

        role = self%find(name)
        if (role > 0) return
        if (len(name) == 0) return
        if (self%count >= STYLE_ROLE_LIMIT) return
        self%count = self%count + 1
        role = self%count
        call reset_role(self%roles(role))
        self%roles(role)%name = name
        self%roles(role)%defined = .true.
        self%version = self%version + 1
    end function create

    ! Setzt einen Wert eines Zustands. property ist STYLE_*; a bis d tragen die vier Zahlen (Farben, Radien, Ränder,
    ! Innenabstand) oder bei Randbreite/Schrift/Größe nur a. Ungültige Werte bleiben ohne Wirkung.
    subroutine set_value(self, role, state, property, a, b, c, d)
        class(style_store), intent(inout) :: self
        integer, intent(in) :: role, state, property
        real(c_float), intent(in) :: a, b, c, d

        if (role < 1 .or. role > self%count) return
        if (state < 0 .or. state >= STYLE_STATES) return
        if (property < 0 .or. property >= STYLE_PROPERTIES) return
        if (.not. all(abs([a, b, c, d]) <= huge(a))) return
        associate (values => self%roles(role)%values(state))
            select case (property)
            case (STYLE_FILL)
                values%fill = [a, b, c, d]
                values%has_fill = .true.
            case (STYLE_BORDER)
                values%border = [a, b, c, d]
                values%has_border = .true.
            case (STYLE_BORDER_WIDTH)
                if (a < 0.0_c_float) return
                values%border_width = a
                values%has_border_width = .true.
            case (STYLE_RADIUS)
                values%radius = [a, b, c, d]
                values%has_radius = .true.
            case (STYLE_TEXT)
                values%text = [a, b, c, d]
                values%has_text = .true.
            case (STYLE_PADDING)
                values%padding = [a, b, c, d]
                values%has_padding = .true.
            case (STYLE_FONT)
                if (a < 0.0_c_float) return
                values%font = nint(a)
                values%has_font = .true.
            case (STYLE_SIZE)
                if (a <= 0.0_c_float) return
                values%size = a
                values%has_size = .true.
            case (STYLE_SHADOW)
                values%shadow = [a, b, c, d]
                values%has_shadow = .true.
            case (STYLE_SHADOW_COLOR)
                values%shadow_color = [a, b, c, d]
                values%has_shadow_color = .true.
            case (STYLE_EDGE)
                if (c < 0.0_c_float) return
                values%edge = [a, b, c, d]
                values%has_edge = .true.
            case (STYLE_GRADIENT:STYLE_SYMBOL_STAGES)
                if (.not. deco_valid(property, a, b, c, d)) return
                values%deco(:, property - STYLE_DECO_FIRST + 1) = [a, b, c, d]
                values%has_deco(property - STYLE_DECO_FIRST + 1) = .true.
            end select
        end associate
        self%version = self%version + 1
    end subroutine set_value

    ! Prüft die Zahlen einer Eigenschaft 11 bis 23: Breiten, Zeilen, Längen und Stärken sind nie negativ; die Anteile
    ! von Verlauf und Fase liegen zwischen -1 und 1 (sonst ergäbe der Faktor eine negative Helligkeit). Gewicht und
    ! Farben der Text-Effekte sind frei, die Weichheit des Schattens steht in c.
    pure logical function deco_valid(property, a, b, c, d) result(ok)
        integer, intent(in) :: property
        real(c_float), intent(in) :: a, b, c, d

        ok = .true.
        select case (property)
        case (STYLE_GRADIENT)
            ok = abs(a) <= 1.0_c_float .and. abs(b) <= 1.0_c_float .and. c >= 0.0_c_float
        case (STYLE_BEVEL)
            ok = abs(a) <= 1.0_c_float .and. abs(b) <= 1.0_c_float .and. c >= 0.0_c_float
        case (STYLE_CORNERS)
            ok = a >= 0.0_c_float .and. b >= 0.0_c_float
        case (STYLE_LINE)
            ok = a >= 0.0_c_float
        case (STYLE_TEXT_OUTLINE, STYLE_TEXT_GLOW)
            ok = a >= 0.0_c_float
        case (STYLE_TEXT_SHADOW)
            ok = c >= 0.0_c_float
        case (STYLE_SYMBOL_STAGES)
            ok = a >= 0.0_c_float .and. a <= 1.0_c_float .and. b >= 0.0_c_float .and. b <= 1.0_c_float
        end select
        if (d /= d) ok = .false.
    end function deco_valid

    subroutine init_arrays(self, n)
        class(style_arrays), intent(inout) :: self
        integer, intent(in) :: n

        integer :: i

        allocate (self%role(n), self%seen(n), self%mask(n), self%layout_set(n), self%dirty(n), self%members(n))
        allocate (self%font_changed(n))
        self%font_change_count = 0
        allocate (self%fill(4, n), self%border(4, n), self%radius(4, n), self%text(4, n), self%border_width(n), &
                  self%padding(4, n), self%font(n), self%size(n), self%shadow(4, n), self%shadow_color(4, n), &
                  self%edge(4 + 4 * STYLE_DECO_COUNT, n))
        do i = 1, n
            call self%reset(i)
        end do
    end subroutine init_arrays

    subroutine reset(self, s)
        class(style_arrays), intent(inout) :: self
        integer, intent(in) :: s

        self%role(s) = 0
        self%seen(s) = -1
        self%mask(s) = 0
        self%layout_set(s) = 0
        self%dirty(s) = .false.
        self%fill(:, s) = 1.0_c_float
        self%border(:, s) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        self%radius(:, s) = 0.0_c_float
        self%text(:, s) = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        self%border_width(s) = 0.0_c_float
        self%padding(:, s) = 0.0_c_float
        self%font(s) = 0
        self%size(s) = 0.0_c_float
        self%shadow(:, s) = 0.0_c_float
        self%shadow_color(:, s) = 0.0_c_float
        self%edge(:, s) = 0.0_c_float
    end subroutine reset

    subroutine add_member(self, s)
        class(style_arrays), intent(inout) :: self
        integer, intent(in) :: s

        if (self%role(s) == 0) return
        self%member_count = self%member_count + 1
        self%members(self%member_count) = s
    end subroutine add_member

    ! Nimmt s aus der dichten Liste (beim Löschen des Elements); die Reihenfolge der übrigen bleibt.
    subroutine drop_member(self, s)
        class(style_arrays), intent(inout) :: self
        integer, intent(in) :: s

        integer :: i, at

        at = 0
        do i = 1, self%member_count
            if (self%members(i) == s) then
                at = i
                exit
            end if
        end do
        if (at == 0) return
        self%members(at:self%member_count - 1) = self%members(at + 1:self%member_count)
        self%member_count = self%member_count - 1
    end subroutine drop_member

    ! Merkt ein Textelement vor, dessen Schrift auf eine andere Seite gewechselt hat; doppelt kommt es nicht vor.
    subroutine note_font_change(self, s)
        class(style_arrays), intent(inout) :: self
        integer, intent(in) :: s

        integer :: i

        if (.not. allocated(self%font_changed)) return
        if (s < 1 .or. s > size(self%font_changed)) return
        do i = 1, self%font_change_count
            if (self%font_changed(i) == s) return
        end do
        if (self%font_change_count >= size(self%font_changed)) return
        self%font_change_count = self%font_change_count + 1
        self%font_changed(self%font_change_count) = s
    end subroutine note_font_change

end module ui_style_data
