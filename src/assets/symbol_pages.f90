! Symbolatlas der Oberfläche: Symbole als SVG über den Leser svg_reader, gerastert mit svg_raster in eine Seite je
! Pixelgröße. Mehrfarbige Symbole belegen ihre linearen Farben mit Alpha. Einfarbige (currentColor) belegen ihre
! Deckung je Stufe: Rot die volle Stufe, Grün die 70-%-Stufe, Blau die 40-%-Stufe (jeweils als volle Deckung
! gerastert), Alpha die einfarbige Fassung für die volle Akzentfläche (alle Stufen voll, eine schwächere Stufe weicht
! einer stärkeren mit 3 Einheiten Luft). Der Shader mischt die Stufen mit den Werten des Themas und tönt das Ergebnis
! mit der Farbe des Stils; ein Symbol braucht so keine Datei je Thema.
! Gerastert wird beim ersten Gebrauch oder beim Laden, nie je Bild.
!
! Reine Rechnung ohne GPU: `symbol_page_add` füllt eine Seite und meldet den geänderten Bereich; die Textur legt und
! beschreibt die Textschicht (src/render/text_overlay.f90), wie bei den Schriften je Pixelgröße (font_size.f90).
! Die Seiten wachsen nicht; passt ein Symbol nicht mehr, wird es gemeldet und bleibt weg.
!
! Schlüssel ist der aufgelöste Dateipfad und die Pixelgröße: Dasselbe Symbol in derselben Größe belegt einen Platz,
! in einer anderen Größe einen Platz auf der Seite dieser Größe.
module symbol_pages
    use, intrinsic :: iso_c_binding, only: c_double, c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: svg_types, only: svg_document, SVG_SHAPE, SVG_PAINT_RGB, SVG_PAINT_NONE, SVG_REAL
    use :: svg_reader, only: svg_load
    use :: svg_raster, only: svg_render, svg_render_coverage
    implicit none
    private

    public :: symbol_entry, symbol_page, symbol_atlas
    public :: SYMBOL_PAGE_WIDTH, SYMBOL_PAGE_HEIGHT, SYMBOL_PADDING, MAX_SYMBOL_SIZES

    ! Feste Seitenfläche wie bei den Schriften je Pixelgröße. Die Symbole legen sich in Regalen ab; zwischen zwei
    ! Symbolen bleibt Luft, damit beim Abtasten kein Nachbar hereinscheint.
    integer, parameter :: SYMBOL_PAGE_WIDTH = 1024, SYMBOL_PAGE_HEIGHT = 1024
    integer, parameter :: SYMBOL_PADDING = 2
    ! So viele Pixelgrößen hält eine Sitzung zugleich (wie MAX_FONTS der Schriften); weitere werden gemeldet.
    integer, parameter :: MAX_SYMBOL_SIZES = 16
    ! So viele verschiedene Symbole kann eine Seite aufnehmen; mehr passt auch bei kleinen Größen nicht hinein.
    integer, parameter :: MAX_SYMBOL_ENTRIES = 8192
    ! Grenzen der Größe wie bei font_size (8 bis 256 Bildpunkte).
    integer, parameter :: MIN_SYMBOL_SIZE = 8, MAX_SYMBOL_SIZE = 256
    ! Stufen eines einfarbigen Symbols nach der Deckkraft seiner Formen (fill-opacity 1, 0,7, 0,4); eine Form mit
    ! id="small-mid" ist die 40-%-Stufe, die bis SMALL_SYMBOL_SIZE Bildpunkte die 70-%-Stufe nimmt (dort fiele sie unter
    ! etwa 2 Bildpunkte). Andere Deckkräfte bleiben in der vollen Stufe, mit ihrer Deckkraft gerastert.
    integer, parameter :: STAGE_FULL = 1, STAGE_MID = 2, STAGE_LOW = 3, STAGE_SMALL_MID = 4
    integer, parameter :: SMALL_SYMBOL_SIZE = 20
    ! Schatten: Formen mit id="shade-mid" (0,7), "shade-low" (0,4) oder "shade-small-mid" (0,4, klein wie small-mid)
    ! sind vom Licht abgewandte Flächen. Die Kanäle bleiben dieselben; der Eintrag merkt sich, welcher schwächere Kanal
    ! Schatten trägt (Bit SHADE_GREEN, SHADE_BLUE), damit der Shader ihn im hellen Thema abdunkelt statt aufhellt.
    integer, parameter, public :: SHADE_GREEN = 1, SHADE_BLUE = 2
    ! Luft zwischen den Stufen in der einfarbigen Fassung, in Einheiten der viewBox von 48 (1 Bildpunkt bei 16).
    real(c_double), parameter :: SOLID_GAP = 3.0_c_double

    ! Ein eingetragenes Symbol: Ausschnitt in der Seite (UV 0 bis 1), Maße in Bildpunkten, ob es feste Farben hat und
    ! welche Kanäle Schatten tragen (shade_mask aus SHADE_GREEN und SHADE_BLUE; 0: keiner). Die Maske hängt an der
    ! Rastergröße, weil shade-small-mid bei SMALL_SYMBOL_SIZE den Kanal wechselt.
    type :: symbol_entry
        character(len=:), allocatable :: name
        real(c_float) :: uv(4) = 0.0_c_float
        integer :: width = 0, height = 0
        logical :: colored = .false.
        integer :: shade_mask = 0
    end type symbol_entry

    ! Eine Seite für eine Pixelgröße: Registerfläche mit Regalen, Einträge und der zuletzt geänderte Bereich.
    type :: symbol_page
        integer :: raster_size = 0
        integer :: width = SYMBOL_PAGE_WIDTH, height = SYMBOL_PAGE_HEIGHT
        integer(c_int8_t), allocatable :: pixels(:, :, :)   ! (Kanal, Spalte, Zeile), oberste Zeile zuerst
        type(symbol_entry), allocatable :: entries(:)
        integer :: count = 0
        integer :: shelf_x = SYMBOL_PADDING, shelf_y = SYMBOL_PADDING, shelf_high = 0
        integer :: dirty_x0 = SYMBOL_PAGE_WIDTH, dirty_y0 = SYMBOL_PAGE_HEIGHT, dirty_x1 = 0, dirty_y1 = 0
        logical :: full = .false.
        integer :: added = 0
    contains
        procedure :: init => page_init
        procedure :: add => page_add
        procedure :: find => page_find
        procedure :: take_dirty => page_take_dirty
    end type symbol_page

    ! Vorrat der Seiten. Die Textur je Seite gehört der Textschicht; hier steht nur die Rechnung.
    type :: symbol_atlas
        type(symbol_page), allocatable :: pages(:)
        integer :: count = 0
    contains
        procedure :: page_for
        procedure :: find
    end type symbol_atlas

contains

    ! Legt eine leere Seite für raster_size Bildpunkte an. width und height sind nur für die Prüfung der Grenzen
    ! kleiner; im Betrieb ist die Seite fest 1024 mal 1024.
    subroutine page_init(self, raster_size, page_width, page_height)
        class(symbol_page), intent(inout) :: self
        integer, intent(in) :: raster_size
        integer, intent(in), optional :: page_width, page_height

        integer :: w, h

        w = SYMBOL_PAGE_WIDTH
        h = SYMBOL_PAGE_HEIGHT
        if (present(page_width)) w = max(1, page_width)
        if (present(page_height)) h = max(1, page_height)
        self%raster_size = min(max(raster_size, MIN_SYMBOL_SIZE), MAX_SYMBOL_SIZE)
        self%width = w
        self%height = h
        if (allocated(self%pixels)) deallocate (self%pixels)
        if (allocated(self%entries)) deallocate (self%entries)
        allocate (self%pixels(4, w, h))
        ! Unbenutzte Pixel und der Schutzrand sind in allen vier Kanälen null. Ein weißer Rand (255,255,255,0) flösse
        ! sonst bei FILTER_SMOOTH als Deckung in ein vergrößert gezeichnetes Symbol.
        self%pixels = 0_c_int8_t
        allocate (self%entries(min(64, MAX_SYMBOL_ENTRIES)))
        self%count = 0
        self%shelf_x = SYMBOL_PADDING
        self%shelf_y = SYMBOL_PADDING
        self%shelf_high = 0
        self%dirty_x0 = w
        self%dirty_y0 = h
        self%dirty_x1 = 0
        self%dirty_y1 = 0
        self%full = .false.
        self%added = 0
    end subroutine page_init

    ! Sucht ein Symbol nach seinem aufgelösten Pfad; found sagt, ob es schon auf dieser Seite liegt.
    function page_find(self, path) result(entry)
        class(symbol_page), intent(in) :: self
        character(len=*), intent(in) :: path
        type(symbol_entry) :: entry

        integer :: i

        entry%width = 0
        do i = 1, self%count
            if (self%entries(i)%name == path) then
                entry = self%entries(i)
                return
            end if
        end do
    end function page_find

    ! Liest das Symbol path und hängt es bei raster_size Bildpunkten in die Seite. added sagt, ob es neu hinzukam;
    ! bei einem Fehler (nicht lesbar, Seite voll) ist error gesetzt und der Eintrag leer. `staged` erlaubt die
    ! Kanalzerlegung (nur für den überschneidungsfreien Engine-Satz); ohne sie bleibt die einfache Gesamtdeckung in
    ! Rot und Alpha.
    subroutine page_add(self, path, raster_size, entry, added, error, staged)
        class(symbol_page), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: raster_size
        type(symbol_entry), intent(out) :: entry
        logical, intent(out) :: added
        character(len=:), allocatable, intent(out) :: error
        logical, intent(in), optional :: staged

        type(svg_document) :: document
        real(c_float), allocatable :: rgba(:, :, :), stages(:, :, :)
        integer(c_int8_t) :: alpha, red, green, blue
        integer :: w, h, x, y, column, row, wanted_size, shade_mask
        real(c_double) :: factor
        logical :: monochrome, separate

        error = ""
        added = .false.
        separate = .false.
        if (present(staged)) separate = staged
        entry = symbol_entry()
        entry = self%find(path)
        if (entry%width > 0) return
        if (self%full) then
            error = "Symbolseite voll"
            return
        end if
        if (self%count >= MAX_SYMBOL_ENTRIES) then
            error = "Grenze für Symbole je Seite erreicht"
            return
        end if
        call svg_load(path, document, error)
        if (.not. document%ready) return
        ! Maße: die längere Seite der natürlichen Größe wird raster_size Bildpunkte.
        wanted_size = min(max(raster_size, MIN_SYMBOL_SIZE), MAX_SYMBOL_SIZE)
        factor = real(wanted_size, c_double) / max(maxval(document%natural_size), 1.0_c_float)
        w = max(1, nint(document%natural_size(1) * factor))
        h = max(1, nint(document%natural_size(2) * factor))
        if (w + 2 * SYMBOL_PADDING > self%width .or. h + 2 * SYMBOL_PADDING > self%height) then
            error = "Symbol größer als die Symbolseite"
            return
        end if
        monochrome = only_current_color(document)
        shade_mask = 0
        if (monochrome) then
            call render_stages(document, w, h, wanted_size <= SMALL_SYMBOL_SIZE, &
                               SOLID_GAP * real(w, c_double) / max(real(document%view(3), c_double), 1.0_c_double), &
                               separate, stages, shade_mask, error)
            if (shade_mask < 0) then
                print '(3a)', "symbol: ", path, ": Schatten und Nebenteil in einem Kanal, Schatten wie Nebenteil"
                shade_mask = 0
            end if
        else
            call svg_render(document, w, h, int(z'FFFFFF'), rgba, error)
        end if
        if (len(error) > 0) return
        ! Regal: nebeneinander, bei zu wenig Platz in der Zeile eine neue Zeile.
        if (self%shelf_x + w + SYMBOL_PADDING > self%width) then
            self%shelf_x = SYMBOL_PADDING
            self%shelf_y = self%shelf_y + self%shelf_high + SYMBOL_PADDING
            self%shelf_high = 0
        end if
        if (self%shelf_y + h + SYMBOL_PADDING > self%height) then
            self%full = .true.
            error = "Symbolseite voll"
            return
        end if
        x = self%shelf_x
        y = self%shelf_y
        self%shelf_x = x + w + SYMBOL_PADDING
        self%shelf_high = max(self%shelf_high, h)
        do row = 1, h
            do column = 1, w
                if (monochrome) then
                    red = byte_of(stages(column, row, STAGE_FULL))
                    green = byte_of(stages(column, row, STAGE_MID))
                    blue = byte_of(stages(column, row, STAGE_LOW))
                    alpha = byte_of(stages(column, row, 4))
                else
                    ! svg_render liefert vormultipliziertes Alpha; die Textur trägt gerade Deckkraft.
                    alpha = byte_of(rgba(4, column, row))
                    red = byte_of(straight(rgba(1, column, row), rgba(4, column, row)))
                    green = byte_of(straight(rgba(2, column, row), rgba(4, column, row)))
                    blue = byte_of(straight(rgba(3, column, row), rgba(4, column, row)))
                end if
                self%pixels(1, x + column, y + row) = red
                self%pixels(2, x + column, y + row) = green
                self%pixels(3, x + column, y + row) = blue
                self%pixels(4, x + column, y + row) = alpha
            end do
        end do
        self%count = self%count + 1
        if (self%count > size(self%entries)) call grow_entries(self)
        associate (slot => self%entries(self%count))
            slot%name = path
            slot%uv = [real(x, c_float) / real(self%width, c_float), real(y, c_float) / real(self%height, c_float), &
                       real(x + w, c_float) / real(self%width, c_float), &
                       real(y + h, c_float) / real(self%height, c_float)]
            slot%width = w
            slot%height = h
            slot%colored = .not. monochrome
            slot%shade_mask = shade_mask
        end associate
        entry = self%entries(self%count)
        self%added = self%added + 1
        self%dirty_x0 = min(self%dirty_x0, x)
        self%dirty_y0 = min(self%dirty_y0, y)
        self%dirty_x1 = max(self%dirty_x1, x + w)
        self%dirty_y1 = max(self%dirty_y1, y + h)
        added = .true.
    end subroutine page_add

    ! Verdoppelt die Eintragsliste bis zur Grenze. Der Aufrufer prüft count vorher.
    subroutine grow_entries(self)
        class(symbol_page), intent(inout) :: self
        type(symbol_entry), allocatable :: larger(:)

        integer :: wanted

        wanted = min(2 * size(self%entries), MAX_SYMBOL_ENTRIES)
        if (wanted <= size(self%entries)) return
        allocate (larger(wanted))
        larger(:self%count - 1) = self%entries(:self%count - 1)
        call move_alloc(larger, self%entries)
    end subroutine grow_entries

    ! Meldet den seit dem letzten Aufruf geschriebenen Bereich (0-basiert, halboffen); y1 <= y0 heißt: nichts.
    subroutine page_take_dirty(self, x0, y0, x1, y1)
        class(symbol_page), intent(inout) :: self
        integer, intent(out) :: x0, y0, x1, y1

        x0 = self%dirty_x0
        y0 = self%dirty_y0
        x1 = self%dirty_x1
        y1 = self%dirty_y1
        self%dirty_x0 = self%width
        self%dirty_y0 = self%height
        self%dirty_x1 = 0
        self%dirty_y1 = 0
    end subroutine page_take_dirty

    ! Seite für raster_size; 0, wenn schon MAX_SYMBOL_SIZES Größen angelegt sind. Neu angelegte Seiten meldet
    ! created, damit die Textschicht ihre Textur anlegt.
    function page_for(self, raster_size, created) result(index)
        class(symbol_atlas), intent(inout) :: self
        integer, intent(in) :: raster_size
        logical, intent(out) :: created

        integer :: index, size_wanted, i

        created = .false.
        index = 0
        size_wanted = min(max(raster_size, MIN_SYMBOL_SIZE), MAX_SYMBOL_SIZE)
        do i = 1, self%count
            if (self%pages(i)%raster_size == size_wanted) then
                index = i
                return
            end if
        end do
        if (self%count >= MAX_SYMBOL_SIZES) return
        if (.not. allocated(self%pages)) allocate (self%pages(MAX_SYMBOL_SIZES))
        self%count = self%count + 1
        index = self%count
        call self%pages(index)%init(size_wanted)
        created = .true.
    end function page_for

    ! Sucht ein Symbol in der Seite dieser Größe; found sagt, ob es sie gibt.
    function find(self, raster_size, path) result(entry)
        class(symbol_atlas), intent(in) :: self
        integer, intent(in) :: raster_size
        character(len=*), intent(in) :: path
        type(symbol_entry) :: entry

        integer :: i, size_wanted

        entry%width = 0
        size_wanted = min(max(raster_size, MIN_SYMBOL_SIZE), MAX_SYMBOL_SIZE)
        do i = 1, self%count
            if (self%pages(i)%raster_size == size_wanted) then
                entry = self%pages(i)%find(path)
                return
            end if
        end do
    end function find

    ! Deckung je Stufe eines einfarbigen Dokuments in stages(:, :, 1:3) (voll, 70 %, 40 %; jede Stufe mit voller
    ! Deckkraft gerastert) und die einfarbige Fassung in stages(:, :, 4). small legt die Stufe small-mid in die 70-%-Stufe.
    ! gap ist die Luft der einfarbigen Fassung in Bildpunkten. Hat das Dokument nur die volle Stufe, wird es einmal
    ! gerastert (Kanal 1 und 4 gleich der Deckung). `staged` falsch heißt: allgemeines einfarbiges SVG, das
    ! nicht überschneidungsfrei sein muss; dann bleibt es bei der einfachen Gesamtdeckung (Source-over) in Rot und
    ! Alpha, Grün und Blau bleiben leer. Die Zerlegung nach Stufen setzt voraus, dass sich keine zwei Formen
    ! überdecken; sie ist deshalb dem Engine-Satz vorbehalten.
    ! shade_mask sagt, welcher schwächere Kanal Schatten trägt (SHADE_GREEN, SHADE_BLUE); -1, wenn ein Kanal Schatten
    ! und Nebenteil zugleich trüge (der Aufrufer meldet es und nimmt 0). Ohne Zerlegung immer 0.
    subroutine render_stages(document, w, h, small, gap, staged, stages, shade_mask, error)
        type(svg_document), intent(in) :: document
        integer, intent(in) :: w, h
        logical, intent(in) :: small
        real(c_double), intent(in) :: gap
        logical, intent(in) :: staged
        real(c_float), allocatable, intent(out) :: stages(:, :, :)
        integer, intent(out) :: shade_mask
        character(len=:), allocatable, intent(out) :: error

        type(svg_document) :: part
        real(c_float), allocatable :: coverage(:, :), wider(:, :)
        integer, allocatable :: stage(:)
        logical, allocatable :: shade(:)
        integer :: i, k

        error = ""
        shade_mask = 0
        allocate (stages(w, h, 4))
        stages = 0.0_c_float
        if (.not. staged) then
            call svg_render_coverage(document, w, h, coverage, error)
            if (len(error) > 0) return
            stages(:, :, STAGE_FULL) = coverage
            stages(:, :, 4) = coverage
            return
        end if
        allocate (stage(max(document%count, 1)), shade(max(document%count, 1)))
        stage = STAGE_FULL
        shade = .false.
        do i = 1, document%count
            if (document%items(i)%kind /= SVG_SHAPE) cycle
            stage(i) = stage_of(document, i)
            if (stage(i) == STAGE_SMALL_MID) stage(i) = merge(STAGE_MID, STAGE_LOW, small)
            shade(i) = stage(i) /= STAGE_FULL .and. is_shade(document, i)
        end do
        ! Je Kanal Schatten oder Nebenteil, nie beides (die Kanäle bleiben davon unberührt).
        do k = STAGE_MID, STAGE_LOW
            if (.not. any(stage(:document%count) == k .and. shade(:document%count))) cycle
            if (any(stage(:document%count) == k .and. .not. shade(:document%count))) then
                shade_mask = -1
                exit
            end if
            shade_mask = ior(shade_mask, merge(SHADE_GREEN, SHADE_BLUE, k == STAGE_MID))
        end do
        if (all(stage(:document%count) == STAGE_FULL)) then
            call svg_render_coverage(document, w, h, coverage, error)
            if (len(error) > 0) return
            stages(:, :, STAGE_FULL) = coverage
            stages(:, :, 4) = coverage
            return
        end if
        do k = STAGE_FULL, STAGE_LOW
            if (.not. any(stage(:document%count) == k)) cycle
            part = document
            do i = 1, part%count
                if (part%items(i)%kind /= SVG_SHAPE) cycle
                if (stage(i) /= k) then
                    part%items(i)%style%fill%kind = SVG_PAINT_NONE
                    part%items(i)%style%stroke%kind = SVG_PAINT_NONE
                else if (k /= STAGE_FULL) then
                    part%items(i)%style%fill_opacity = 1.0_SVG_REAL
                    part%items(i)%style%opacity = 1.0_SVG_REAL
                end if
            end do
            call svg_render_coverage(part, w, h, coverage, error)
            if (len(error) > 0) return
            stages(:, :, k) = coverage
        end do
        ! Einfarbige Fassung: die volle Stufe, dazu die schwächeren, soweit sie gap Bildpunkte von allen stärkeren
        ! entfernt liegen (Grauwert-Dilatation mit einer Scheibe vom Radius gap).
        call dilate(stages(:, :, STAGE_FULL), gap, wider)
        stages(:, :, 4) = stages(:, :, STAGE_FULL) + max(stages(:, :, STAGE_MID) - wider, 0.0_c_float)
        call dilate(min(stages(:, :, 4), 1.0_c_float), gap, wider)
        stages(:, :, 4) = min(stages(:, :, 4) + max(stages(:, :, STAGE_LOW) - wider, 0.0_c_float), 1.0_c_float)
    end subroutine render_stages

    ! Stufe einer Form: nach id und Deckkraft der Füllung, nur ohne Strich (sonst die volle Stufe).
    pure function stage_of(document, i) result(stage)
        type(svg_document), intent(in) :: document
        integer, intent(in) :: i
        integer :: stage

        real(SVG_REAL) :: alpha

        stage = STAGE_FULL
        associate (style => document%items(i)%style)
            if (style%stroke%kind /= SVG_PAINT_NONE) return
            alpha = style%fill_opacity * style%opacity * style%fill%alpha
            if (abs(alpha - 0.4_SVG_REAL) < 0.005_SVG_REAL) then
                stage = STAGE_LOW
                if (trim(document%items(i)%id) == 'small-mid' .or. trim(document%items(i)%id) == 'shade-small-mid') &
                    stage = STAGE_SMALL_MID
            else if (abs(alpha - 0.7_SVG_REAL) < 0.005_SVG_REAL) then
                stage = STAGE_MID
            end if
        end associate
    end function stage_of

    ! Ob eine Form Schatten ist: Kennung shade-mid an der 70-%-Stufe, shade-low oder shade-small-mid an der 40-%-Stufe.
    ! Eine Kennung an der falschen Stufe macht sie zum Nebenteil (die Stufe liest stage_of).
    pure function is_shade(document, i) result(shade)
        type(svg_document), intent(in) :: document
        integer, intent(in) :: i
        logical :: shade

        real(SVG_REAL) :: alpha

        shade = .false.
        associate (style => document%items(i)%style)
            if (style%stroke%kind /= SVG_PAINT_NONE) return
            alpha = style%fill_opacity * style%opacity * style%fill%alpha
            if (abs(alpha - 0.7_SVG_REAL) < 0.005_SVG_REAL) then
                shade = document%items(i)%id == 'shade-mid'
            else if (abs(alpha - 0.4_SVG_REAL) < 0.005_SVG_REAL) then
                shade = document%items(i)%id == 'shade-low' .or. document%items(i)%id == 'shade-small-mid'
            end if
        end associate
    end function is_shade

    ! Grauwert-Dilatation: je Bildpunkt das Größte von source in der Scheibe vom Radius radius Bildpunkte.
    subroutine dilate(source, radius, wider)
        real(c_float), intent(in) :: source(:, :)
        real(c_double), intent(in) :: radius
        real(c_float), allocatable, intent(out) :: wider(:, :)

        integer :: x, y, dx, dy, reach, w, h
        real(c_float) :: best

        w = size(source, 1)
        h = size(source, 2)
        allocate (wider(w, h))
        reach = ceiling(radius)
        do y = 1, h
            do x = 1, w
                best = 0.0_c_float
                do dy = max(1 - y, -reach), min(h - y, reach)
                    do dx = max(1 - x, -reach), min(w - x, reach)
                        if (real(dx * dx + dy * dy, c_double) > radius * radius + 0.25_c_double) cycle
                        best = max(best, source(x + dx, y + dy))
                    end do
                end do
                wider(x, y) = best
            end do
        end do
    end subroutine dilate

    ! Ob alle Füllungen und Striche des Dokuments currentColor (oder gar nichts) sind. Feste Farben machen das Symbol
    ! mehrfarbig; es wird dann als RGBA abgelegt statt als reine Deckung.
    pure function only_current_color(document) result(monochrome)
        type(svg_document), intent(in) :: document
        logical :: monochrome

        integer :: i

        monochrome = .true.
        if (.not. allocated(document%items)) return
        do i = 1, document%count
            if (document%items(i)%kind /= SVG_SHAPE) cycle
            if (document%items(i)%style%fill%kind == SVG_PAINT_RGB) then
                monochrome = .false.
                return
            end if
            if (document%items(i)%style%stroke%kind == SVG_PAINT_RGB) then
                monochrome = .false.
                return
            end if
        end do
    end function only_current_color

    ! Deckkraft eines vormultiplizierten Kanals; ohne Deckkraft bleibt 0.
    pure function straight(channel, alpha) result(value)
        real(c_float), intent(in) :: channel, alpha
        real(c_float) :: value

        value = 0.0_c_float
        if (alpha > 1.0e-4_c_float) value = channel / alpha
    end function straight

    ! Deckung 0 bis 1 als vorzeichenbehaftetes Byte; 128 entspricht der halben Deckkraft.
    pure function byte_of(value) result(byte)
        real(c_float), intent(in) :: value
        integer(c_int8_t) :: byte

        integer :: level

        level = nint(255.0_c_float * min(max(value, 0.0_c_float), 1.0_c_float))
        byte = int(merge(level - 256, level, level > 127), c_int8_t)
    end function byte_of

end module symbol_pages
