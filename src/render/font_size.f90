! Eine Schrift in einer Pixelgröße, deren Zeichen erst auf Abruf entstehen: Statt alle Zeichen eines Bereichs vorab in
! einen Atlas zu rastern (font_atlas.f90), hält diese Seite eine feste Atlasfläche, in die jedes Zeichen beim ersten
! Gebrauch kommt. So ist kleine Schrift (13 Bildpunkte im Editor) wirklich in ihrer Größe gerastert und nicht aus einer
! größeren Schrift verkleinert, und ein großer Zeichensatz kostet erst, was er zeigt.
!
! Reine Rechnung ohne GPU: `page_ensure` füllt die Seite und meldet den geänderten Bereich; die Textur legt und
! beschreibt der Aufrufer (text_overlay.f90). Die Maße je Zeichen sind dieselben wie in font_atlas%bake_face, damit
! eine so entstandene Schrift bei gleicher Pixelhöhe dieselben Bildpunkte ergibt wie eine vorab gebackene.
module font_size
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: type_faces, only: type_face, glyph_box, pair_key, utf8_to_codes, LINE_FEED, QUESTION_MARK, &
                             REPLACEMENT_CHARACTER
    use :: truetype, only: font_file
    use :: truetype_hint, only: styled_render
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: font_page, page_load, page_ensure, page_take_dirty, darken_amount, linear_coverage
    ! Auch die Abstandsfeld-Seite (sdf_pages.f90) führt ihre Zeichen und Paare so.
    public :: insert_glyph, lookup, sort_pairs, fallback_code

    ! Freie Zeilen um jedes Zeichen, wie im vorab gebackenen Atlas: beim Weichzeichnen scheint sonst der Nachbar herein.
    integer, parameter :: PADDING = 2
    ! Feste Atlasfläche (Bildpunkte je Kante): Sie wächst nicht, die Zeichen füllen sie nach Bedarf. Ein Zeichen, das
    ! nicht mehr hineinpasst, wird gemeldet und gelassen (das Fragezeichen steht dann dafür).
    integer, parameter, public :: PAGE_WIDTH = 1024, PAGE_HEIGHT = 1024
    integer, parameter :: SPACE = 32, NO_BREAK_SPACE = 160
    ! Stem-Darkening: Der Umriss wird um diesen Betrag je Seite nach außen versetzt. Der Betrag folgt
    ! dem Verlust an scheinbarer Schwärze, der mit 1/Pixelhöhe wächst: bei 10 px 0,25 px, bei 13 px 0,15 px, ab
    ! 24 px null. Unter 10 px bleibt er bei 0,30 px gedeckelt, damit feine Zähler nicht zulaufen.
    real(c_float), parameter :: DARKEN_MAX = 0.30_c_float, DARKEN_ZERO = 24.0_c_float
    real(c_float), parameter :: DARKEN_RATE = 2.5_c_float * DARKEN_ZERO / 14.0_c_float
    ! Lineare Deckung: Der Zeichenweg mischt bereits im linearen Licht (sRGB-Ziel, lineare Farben, gerade Deckkraft).
    ! Angebrochene Bildpunkte tragen dort aber weniger Gewicht, als ihre Fläche im sRGB-codierten Bild verspricht;
    ! die Angabe hebt sie mit der Gamma-Kurve an (0,5 -> 0,61). Volle und leere Bildpunkte bleiben, wie sie sind.
    real(c_float), parameter :: COVERAGE_GAMMA = 1.4_c_float

    ! Eine geladene TrueType-Schrift mit ihrer Seite in einer Pixelgröße.
    type :: font_page
        type(font_file) :: source
        type(type_face) :: face
        integer :: pixel_height = 0
        ! Stem-Darkening und lineare Deckung, beide nur auf ausdrückliche Wahl (Thema oder `font-size`). Der Betrag
        ! steht in Bildpunkten, 0 heißt aus.
        logical :: darken = .false., linear = .false.
        real(c_float) :: embolden = 0.0_c_float
        ! Dosis der hellen Tinte: 1 ist ein Drittel des Versatzes, 0,25 ein Viertel davon.
        ! Die Seite trägt beide Fassungen; der Zeichenweg mischt sie mit dieser Dosis (type_faces%darken_scale).
        real(c_float) :: darken_scale = 1.0_c_float
        integer(c_int8_t), allocatable :: pixels(:, :, :)   ! (Kanal, Spalte, Zeile), oberste Zeile zuerst
        ! Die Unterschneidung entsteht beim Füllen unsortiert in eigenen Puffern (mit Verdopplung des Vorrats);
        ! page_ensure sortiert sie am Ende einmal und reicht sie an die Schrift weiter. Ein sortiertes Einfügen je Paar
        ! wäre bei einer vollen Seite zu teuer (zehntausende Paare).
        integer(int64), allocatable :: pair_keys(:)
        real(c_float), allocatable :: pair_shifts(:)
        integer :: pair_count = 0, pair_room = 0
        logical :: pairs_pending = .false.
        integer :: shelf_x = PADDING, shelf_y = PADDING, shelf_high = 0
        ! Seit dem letzten Abholen neu geschriebenes Rechteck (0-basiert, halboffen); y1 <= y0 heißt: nichts.
        integer :: dirty_x0 = PAGE_WIDTH, dirty_y0 = PAGE_HEIGHT, dirty_x1 = 0, dirty_y1 = 0
        logical :: dirty = .false.
        logical :: full = .false.
        integer :: glyphs_added = 0
    end type font_page

contains

    ! Lädt die Schrift und legt die leere Seite an; face ist danach leer (nur die Maße der Schrift stehen).
    ! axis_tags und axis_values wählen die Instanz einer variablen Schrift (etwa "wght" 700); ohne sie die
    ! Vorgabeinstanz. Eine Achse, die es nicht gibt, oder eine Schrift ohne Achsen ist ein Fehler.
    subroutine page_load(self, path, pixel_height, error, darken, linear, dose, axis_tags, axis_values)
        class(font_page), intent(inout) :: self
        character(len=*), intent(in) :: path
        integer, intent(in) :: pixel_height
        character(len=:), allocatable, intent(out) :: error
        logical, intent(in), optional :: darken, linear
        real(c_float), intent(in), optional :: dose
        character(len=4), intent(in), optional :: axis_tags(:)
        real(real64), intent(in), optional :: axis_values(:)

        logical :: clamped

        self%pixel_height = min(max(pixel_height, 4), 512)
        self%darken = .false.
        if (present(darken)) self%darken = darken
        self%linear = .false.
        if (present(linear)) self%linear = linear
        self%darken_scale = 1.0_c_float
        if (present(dose)) self%darken_scale = min(max(dose, 0.0_c_float), 1.0_c_float)
        self%embolden = 0.0_c_float
        if (self%darken) self%embolden = darken_amount(self%pixel_height)
        self%pair_count = 0
        self%pair_room = 0
        self%pairs_pending = .false.
        if (allocated(self%pair_keys)) deallocate (self%pair_keys)
        if (allocated(self%pair_shifts)) deallocate (self%pair_shifts)
        ! Eine Seite kann neu geladen werden (Prüfungen, Größenwechsel): alte Zeichen und Paare zuerst freigeben.
        if (allocated(self%face%codes)) deallocate (self%face%codes)
        if (allocated(self%face%glyphs)) deallocate (self%face%glyphs)
        if (allocated(self%face%kern_pairs)) deallocate (self%face%kern_pairs)
        if (allocated(self%face%kern_shifts)) deallocate (self%face%kern_shifts)
        call self%source%load(path, error)
        if (.not. self%source%ready) return
        if (present(axis_tags) .and. present(axis_values)) then
            if (size(axis_tags) > 0) then
                call self%source%set_variation(axis_tags, axis_values, error, clamped)
                if (len(error) > 0) return
                if (clamped) print '(2a)', "font-size: Wert einer Achse auf ihre Grenzen geklemmt: ", path
            end if
        end if
        self%face%line = real(self%source%ascent - self%source%descent + max(self%source%line_gap, 0), c_float) / &
                         real(self%source%ascent - self%source%descent, c_float)
        allocate (self%pixels(4, PAGE_WIDTH, PAGE_HEIGHT))
        self%pixels(1:3, :, :) = -1_c_int8_t
        ! Mit Darkening trägt Rot die ungedunkelte Deckung des Zeichens (Alpha die gedunkelte, siehe add_code). Die
        ! freien Stellen der Seite müssen dort 0 sein: Der Zeichenweg mischt beide Kanäle, ein 1 in der Luft um ein
        ! Zeichen ergäbe einen hellen Rand.
        if (self%darken) self%pixels(1, :, :) = 0_c_int8_t
        self%pixels(4, :, :) = 0_c_int8_t
        allocate (self%face%codes(0), self%face%glyphs(0))
        self%face%fallback = 0
        self%face%darkened = self%darken
        self%face%darken_scale = self%darken_scale
        self%glyphs_added = 0
    end subroutine page_load

    ! Holt für jeden Zeichencode von text das Bild in die Seite, sofern es noch fehlt; changed sagt, ob Zeichen
    ! hinzukamen (dann ist der Bereich in dirty_low/dirty_high zu übertragen). Steuerzeichen und Zeilenwechsel
    ! brauchen kein Bild.
    subroutine page_ensure(self, text, changed)
        class(font_page), intent(inout) :: self
        character(len=*), intent(in) :: text
        logical, intent(out) :: changed

        integer, allocatable :: codes(:)
        integer :: i, at, code, wanted

        changed = .false.
        if (.not. self%source%ready) return
        codes = utf8_to_codes(text)
        do i = 1, size(codes)
            code = codes(i)
            if (code == LINE_FEED) cycle
            if (code < SPACE .or. (code >= 127 .and. code < 160)) cycle
            if (lookup(self%face, code) > 0) cycle
            wanted = code
            if (wanted /= SPACE .and. wanted /= NO_BREAK_SPACE) then
                if (self%source%glyph_of(wanted) == 0) wanted = fallback_code(self%source)
            end if
            if (wanted == 0) cycle
            if (lookup(self%face, wanted) > 0) cycle
            call add_code(self, wanted)
        end do
        if (self%pairs_pending) call publish_pairs(self)
        changed = self%dirty_y1 > self%dirty_y0
        if (changed) self%dirty = .true.
    end subroutine page_ensure

    ! Meldet das seit dem letzten Aufruf geschriebene Rechteck (0-basiert, halboffen); ohne Änderung y1 <= y0.
    subroutine page_take_dirty(self, x0, y0, x1, y1)
        class(font_page), intent(inout) :: self
        integer, intent(out) :: x0, y0, x1, y1

        x0 = self%dirty_x0
        y0 = self%dirty_y0
        x1 = self%dirty_x1
        y1 = self%dirty_y1
        self%dirty_x0 = PAGE_WIDTH
        self%dirty_y0 = PAGE_HEIGHT
        self%dirty_x1 = 0
        self%dirty_y1 = 0
        self%dirty = .false.
    end subroutine page_take_dirty

    ! Rastert ein Zeichen und hängt es ein; der Aufrufer hat geprüft, dass es fehlt.
    subroutine add_code(self, code)
        class(font_page), intent(inout) :: self
        integer, intent(in) :: code

        real(c_float), allocatable :: picture(:, :)
        real(c_float), allocatable :: plain_picture(:, :), plain_card(:, :)
        real(c_float) :: scale, line, baseline, advance
        integer :: glyph, left, top, at, added, w, h
        integer :: plain_left, plain_top, plain_dc, plain_dr, plain_column, plain_row, card_column, card_row

        glyph = self%source%glyph_of(code)
        line = real(self%pixel_height, c_float)
        scale = line / real(self%source%ascent - self%source%descent, c_float)
        baseline = real(self%source%ascent, c_float) * scale
        advance = real(self%source%advance_of(glyph), c_float) * scale
        added = self%glyphs_added + 1
        self%glyphs_added = added

        if (code == SPACE .or. code == NO_BREAK_SPACE) then
            call insert_glyph(self%face, code, glyph_box(advance=advance / line))
            return
        end if
        if (glyph <= 0) then
            call insert_glyph(self%face, code, glyph_box())
            return
        end if
        if (self%darken) then
            ! Stem-Darkening: Umriss aus der Datei um embolden je Seite nach außen versetzt und danach gerastert.
            call styled_render(self%source, glyph, scale, .false., self%embolden, picture, left, top)
            ! Dieselbe Fassung ohne Versatz für den Zeichenweg: Er mischt beide Deckungen je nach Helligkeit der
            ! Textfarbe (type_faces%darken_strength), damit helle Tinte weniger Zusatz bekommt als dunkle. Die Lage
            ! im Kästchen der gedunkelten Fassung gleicht der Versatz beim Eintragen aus.
            call self%source%render(glyph, scale, plain_picture, plain_left, plain_top)
        else
            call self%source%render(glyph, scale, picture, left, top)
        end if
        ! Lineare Deckung: angebrochene Bildpunkte bekommen das Gewicht, das ihnen im linearen Licht zukommt.
        ! Volle und leere Bildpunkte bleiben unverändert; ohne die Angabe wird nichts angefasst. Mit Darkening gilt
        ! sie für beide Fassungen, damit der Zeichenweg zwischen gleich behandelten Deckungen mischt.
        if (self%darken) then
            if (self%linear) call apply_linear_coverage(plain_picture)
        end if
        if (self%linear) call apply_linear_coverage(picture)
        ! Die ungedunkelte Fassung in das Kästchen der gedunkelten legen: Der Versatz wächst nach links und oben,
        ! also liegt ihre linke obere Ecke um plain_dc/plain_dr Bildpunkte darin. Was darüber hinausgeht, fällt weg
        ! (bei ganzzahligen Rasterrändern höchstens ein Randbildpunkt). Ohne Darkening bleibt plain_card leer und
        ! damit als Argument nicht vorhanden.
        if (self%darken) then
            w = size(picture, 1)
            h = size(picture, 2)
            if (w > 0 .and. h > 0) then
                allocate (plain_card(w, h))
                plain_card = 0.0_c_float
                plain_dc = plain_left - left
                plain_dr = top - plain_top
                do plain_row = 1, size(plain_picture, 2)
                    card_row = plain_row + plain_dr
                    if (card_row < 1 .or. card_row > h) cycle
                    do plain_column = 1, size(plain_picture, 1)
                        card_column = plain_column + plain_dc
                        if (card_column < 1 .or. card_column > w) cycle
                        plain_card(card_column, card_row) = plain_picture(plain_column, plain_row)
                    end do
                end do
            end if
        end if
        ! Ein nicht zugewiesenes Feld darf nicht als Argument auftreten: gfortran reicht es sonst als leeres Feld
        ! weiter, statt das optionale Argument als nicht vorhanden zu behandeln.
        if (allocated(plain_card)) then
            call store_glyph(self, code, picture, left, top, advance, baseline, plain_card)
        else
            call store_glyph(self, code, picture, left, top, advance, baseline)
        end if
        at = lookup(self%face, code)
        if (at > 0) call add_kernels(self, at, glyph, code)
    end subroutine add_code

    ! Legt ein gerastertes Bild in die Seite (Regal, Deckung, Maße) und trägt das Zeichen ein. Die Maße werden durch
    ! die Pixelhöhe der Seite geteilt; `baseline` ist der Abstand der Grundlinie von der Oberkante der Zeile.
    subroutine store_glyph(self, code, picture, left, top, advance, baseline, plain)
        class(font_page), intent(inout) :: self
        integer, intent(in) :: code, left, top
        real(c_float), intent(in) :: picture(:, :), advance, baseline
        ! Ungedunkelte Fassung (Stem-Darkening), bereits in das Kästchen der gedunkelten gelegt; ohne Darkening
        ! nicht vorhanden.
        real(c_float), allocatable, intent(in), optional :: plain(:, :)

        real(c_float) :: line
        integer :: w, h, at, x, y, row, column, shift, gutter

        line = real(self%pixel_height, c_float)
        ! Der Rand zwischen zwei Zellen wächst mit dem Stem-Darkening. Der Versatz weitet den Umriss nach außen; der
        ! übliche Rand von zwei Bildpunkten reichte zwar, ein belegter Randstreifen ist aber billiger als die Gefahr,
        ! dass eine spätere Verdickung in die Nachbarzelle reicht.
        gutter = PADDING + merge(1, 0, self%darken)
        w = size(picture, 1)
        h = size(picture, 2)
        if (w <= 0 .or. h <= 0) then
            call insert_glyph(self%face, code, glyph_box(advance=advance / line))
            return
        end if
        if (w + 2 * gutter > PAGE_WIDTH .or. h + 2 * gutter > PAGE_HEIGHT) then
            call limit_miss("Zeichen größer als die Schriftseite", 1, PAGE_WIDTH)
            call insert_glyph(self%face, code, glyph_box())
            return
        end if
        ! Regal: nebeneinander, bei zu wenig Platz in der Zeile eine neue Zeile.
        if (self%shelf_x + w + gutter > PAGE_WIDTH) then
            self%shelf_x = gutter
            self%shelf_y = self%shelf_y + self%shelf_high + gutter
            self%shelf_high = 0
        end if
        if (self%shelf_y + h + gutter > PAGE_HEIGHT .or. self%full) then
            if (.not. self%full) call limit_miss("Zeichen der Schriftseite", 1, PAGE_WIDTH * PAGE_HEIGHT)
            self%full = .true.
            call insert_glyph(self%face, code, glyph_box())
            return
        end if
        x = self%shelf_x
        y = self%shelf_y
        self%shelf_x = x + w + gutter
        self%shelf_high = max(self%shelf_high, h)
        do row = 1, h
            do column = 1, w
                shift = nint(255.0_c_float * picture(column, row))
                self%pixels(4, x + column, y + row) = int(merge(shift - 256, shift, shift > 127), c_int8_t)
                if (present(plain)) then
                    shift = nint(255.0_c_float * plain(column, row))
                    self%pixels(1, x + column, y + row) = int(merge(shift - 256, shift, shift > 127), c_int8_t)
                end if
            end do
        end do
        call insert_glyph(self%face, code, glyph_box(uv=[real(x, c_float) / real(PAGE_WIDTH, c_float), &
                                                          real(y, c_float) / real(PAGE_HEIGHT, c_float), &
                                                          real(x + w, c_float) / real(PAGE_WIDTH, c_float), &
                                                          real(y + h, c_float) / real(PAGE_HEIGHT, c_float)], &
                                                   offset=[real(left, c_float), baseline - real(top, c_float)] / line, &
                                                   extent=real([w, h], c_float) / line, &
                                                   advance=advance / line))
        at = lookup(self%face, code)
        if (code == QUESTION_MARK .and. self%face%fallback == 0) self%face%fallback = at
        if (code == REPLACEMENT_CHARACTER .and. at > 0) self%face%fallback = at
        self%dirty_x0 = min(self%dirty_x0, x)
        self%dirty_y0 = min(self%dirty_y0, y)
        self%dirty_x1 = max(self%dirty_x1, x + w)
        self%dirty_y1 = max(self%dirty_y1, y + h)
    end subroutine store_glyph

    ! Ergänzt die Unterschneidung des neuen Zeichens gegenüber allen bisherigen (in beide Richtungen).
    subroutine add_kernels(self, at, glyph, code)
        class(font_page), intent(inout) :: self
        integer, intent(in) :: at, glyph, code

        integer :: i, other_glyph, other_code, shift
        real(c_float) :: scale, line, amount

        if (at == 0) return
        line = real(self%pixel_height, c_float)
        scale = line / real(self%source%ascent - self%source%descent, c_float)
        do i = 1, size(self%face%codes)
            other_code = self%face%codes(i)
            if (i == at) cycle
            other_glyph = self%source%glyph_of(other_code)
            if (other_glyph == 0) cycle
            shift = self%source%kerning(glyph, other_glyph)
            if (shift /= 0) then
                amount = real(shift, c_float) * scale
                if (amount /= 0.0_c_float) call add_pair(self, code, other_code, amount / line)
            end if
            shift = self%source%kerning(other_glyph, glyph)
            if (shift /= 0) then
                amount = real(shift, c_float) * scale
                if (amount /= 0.0_c_float) call add_pair(self, other_code, code, amount / line)
            end if
        end do
    end subroutine add_kernels

    ! Versatz des Umrisses je Seite in Bildpunkten (Stem-Darkening). Die Kurve fällt mit 1/Pixelhöhe: Der Verlust an
    ! scheinbarer Schwärze wächst, je weniger Bildpunkte ein Stamm deckt; ein fester Bruchteil eines Bildpunkts
    ! stellt ihn wieder her. Bei 10 px sind das 0,25 px (Stamm und Zähler ändern sich um je einen halben Bildpunkt),
    ! bei 13 px 0,15 px; ab 24 px ist der Stamm mindestens zwei Bildpunkte breit und der Zusatz fiele unter 2 %, dort
    ! bleibt er aus. Unter 10 px deckelt DARKEN_MAX den Versatz, damit feine Zähler offen bleiben.
    pure function darken_amount(pixel_height) result(amount)
        integer, intent(in) :: pixel_height
        real(c_float) :: amount

        amount = 0.0_c_float
        if (pixel_height >= int(DARKEN_ZERO)) return
        amount = DARKEN_RATE * (1.0_c_float / real(max(pixel_height, 1), c_float) - 1.0_c_float / DARKEN_ZERO)
        amount = min(DARKEN_MAX, max(0.0_c_float, amount))
    end function darken_amount

    ! Deckung eines angebrochenen Bildpunkts mit der Gamma-Korrektur des linearen Mischens. 0 und 1 bleiben, die
    ! Mitte rückt nach oben (0,5 -> 0,61 bei Gamma 1,4).
    pure function linear_coverage(coverage) result(adjusted)
        real(c_float), intent(in) :: coverage
        real(c_float) :: adjusted

        adjusted = coverage
        if (coverage <= 0.0_c_float .or. coverage >= 1.0_c_float) return
        adjusted = coverage**(1.0_c_float / COVERAGE_GAMMA)
    end function linear_coverage

    ! Wendet linear_coverage auf das gerasterte Bild eines Zeichens an. Läuft beim Füllen der Seite, nie je Bild.
    subroutine apply_linear_coverage(picture)
        real(c_float), intent(inout) :: picture(:, :)
        integer :: column, row

        do row = 1, size(picture, 2)
            do column = 1, size(picture, 1)
                picture(column, row) = linear_coverage(picture(column, row))
            end do
        end do
    end subroutine apply_linear_coverage

    ! Fügt ein Zeichen an der sortierten Stelle ein (die Felder werden um eine Stelle größer). Bei gleichem Zeichen
    ! ersetzt es den bisherigen Eintrag (etwa ein fehlendes Zeichen durch sein Bild).
    subroutine insert_glyph(face, code, glyph)
        type(type_face), intent(inout) :: face
        integer, intent(in) :: code
        type(glyph_box), intent(in) :: glyph

        integer, allocatable :: codes(:)
        type(glyph_box), allocatable :: glyphs(:)
        integer :: at, i, n

        n = size(face%codes)
        at = 0
        do i = 1, n
            if (face%codes(i) == code) then
                face%glyphs(i) = glyph
                return
            end if
            if (face%codes(i) > code) then
                at = i
                exit
            end if
        end do
        if (at == 0) at = n + 1
        allocate (codes(n + 1), glyphs(n + 1))
        if (at > 1) then
            codes(:at - 1) = face%codes(:at - 1)
            glyphs(:at - 1) = face%glyphs(:at - 1)
        end if
        codes(at) = code
        glyphs(at) = glyph
        if (at <= n) then
            codes(at + 1:) = face%codes(at:)
            glyphs(at + 1:) = face%glyphs(at:)
        end if
        call move_alloc(codes, face%codes)
        call move_alloc(glyphs, face%glyphs)
        if (face%fallback >= at) face%fallback = face%fallback + 1
    end subroutine insert_glyph

    ! Hängt ein Paar an den Puffer der Seite an (unsortiert); publish_pairs sortiert ihn am Ende von page_ensure.
    ! Ein Paar entsteht je Richtung genau einmal, weil ein Zeichen nur einmal in die Seite kommt.
    subroutine add_pair(self, left, right, shift)
        class(font_page), intent(inout) :: self
        integer, intent(in) :: left, right
        real(c_float), intent(in) :: shift

        integer(int64), allocatable :: keys(:)
        real(c_float), allocatable :: shifts(:)

        if (self%pair_count >= self%pair_room) then
            self%pair_room = max(64, 2 * self%pair_room)
            allocate (keys(self%pair_room), shifts(self%pair_room))
            if (self%pair_count > 0) then
                keys(:self%pair_count) = self%pair_keys(:self%pair_count)
                shifts(:self%pair_count) = self%pair_shifts(:self%pair_count)
            end if
            call move_alloc(keys, self%pair_keys)
            call move_alloc(shifts, self%pair_shifts)
        end if
        self%pair_count = self%pair_count + 1
        self%pair_keys(self%pair_count) = pair_key(left, right)
        self%pair_shifts(self%pair_count) = shift
        self%pairs_pending = .true.
    end subroutine add_pair

    ! Sortiert die Puffer nach Schlüssel und reicht sie als sortierte Listen an die Schrift weiter (kerning_of sucht
    ! darin halbierend).
    subroutine publish_pairs(self)
        class(font_page), intent(inout) :: self

        integer(int64), allocatable :: keys(:)
        real(c_float), allocatable :: shifts(:)

        if (self%pair_count == 0) then
            self%pairs_pending = .false.
            return
        end if
        call sort_pairs(self%pair_keys, self%pair_shifts, self%pair_count)
        allocate (keys(self%pair_count), shifts(self%pair_count))
        keys = self%pair_keys(:self%pair_count)
        shifts = self%pair_shifts(:self%pair_count)
        call move_alloc(keys, self%face%kern_pairs)
        call move_alloc(shifts, self%face%kern_shifts)
        ! Der Puffer behält alle Paare: Ein später hinzukommendes Zeichen ergänzt ihn, der nächste Durchgang
        ! sortiert ihn mit den alten Paaren erneut.
        self%pairs_pending = .false.
    end subroutine publish_pairs

    ! Heapsort der Paare nach Schlüssel (aufsteigend); gleiche Schlüssel gibt es nicht.
    subroutine sort_pairs(keys, shifts, count)
        integer(int64), intent(inout) :: keys(:)
        real(c_float), intent(inout) :: shifts(:)
        integer, intent(in) :: count

        integer :: start, last

        do start = count / 2, 1, -1
            call sift_down(keys, shifts, start, count)
        end do
        do last = count, 2, -1
            call swap_pair(keys, shifts, 1, last)
            call sift_down(keys, shifts, 1, last - 1)
        end do
    end subroutine sort_pairs

    subroutine sift_down(keys, shifts, root, count)
        integer(int64), intent(inout) :: keys(:)
        real(c_float), intent(inout) :: shifts(:)
        integer, intent(in) :: root, count

        integer :: here, child

        here = root
        do
            child = 2 * here
            if (child > count) exit
            if (child < count) then
                if (keys(child + 1) > keys(child)) child = child + 1
            end if
            if (keys(here) >= keys(child)) exit
            call swap_pair(keys, shifts, here, child)
            here = child
        end do
    end subroutine sift_down

    subroutine swap_pair(keys, shifts, a, b)
        integer(int64), intent(inout) :: keys(:)
        real(c_float), intent(inout) :: shifts(:)
        integer, intent(in) :: a, b

        integer(int64) :: key
        real(c_float) :: shift

        key = keys(a)
        keys(a) = keys(b)
        keys(b) = key
        shift = shifts(a)
        shifts(a) = shifts(b)
        shifts(b) = shift
    end subroutine swap_pair

    ! Stelle des Zeichens in der sortierten Liste; 0, wenn es fehlt.
    pure integer function lookup(face, code) result(at)
        type(type_face), intent(in) :: face
        integer, intent(in) :: code
        integer :: low, high, middle

        at = 0
        if (.not. allocated(face%codes)) return
        low = 1
        high = size(face%codes)
        do while (low <= high)
            middle = (low + high) / 2
            if (face%codes(middle) < code) then
                low = middle + 1
            else if (face%codes(middle) > code) then
                high = middle - 1
            else
                at = middle
                return
            end if
        end do
    end function lookup

    ! Welches Zeichen für ein fehlendes steht: das Ersatzzeichen, sonst das Fragezeichen, sonst keines.
    pure integer function fallback_code(source) result(code)
        type(font_file), intent(in) :: source

        code = 0
        if (source%glyph_of(REPLACEMENT_CHARACTER) > 0) then
            code = REPLACEMENT_CHARACTER
        else if (source%glyph_of(QUESTION_MARK) > 0) then
            code = QUESTION_MARK
        end if
    end function fallback_code

end module font_size
