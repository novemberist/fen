! Area: gui
! Schriften je Pixelgröße mit Zeichen auf Abruf (font_size.f90). Die Seite füllt sich beim Gebrauch, ihre Maße stimmen
! mit font_atlas%bake_face überein (gleiche Pixelhöhe), Unterschneidung kommt mit den Zeichen, das Ersatzzeichen steht
! für Fehlendes, und die eingecheckten Adwaita-Schriften lassen sich lesen (variable Schrift: Vorgabeinstanz, Achsen
! werden nicht gelesen).
program font_size_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use :: font_size, only: font_page, page_load, page_ensure, page_take_dirty, darken_amount, linear_coverage, &
                            PAGE_WIDTH, PAGE_HEIGHT
    use :: font_atlas, only: bake_face
    use :: truetype, only: font_file
    use :: type_faces, only: type_face, kerning_of, shown_index, darken_strength
    implicit none

    integer :: checks = 0, failures = 0
    real(c_float), parameter :: TOLERANCE = 1e-5_c_float

    call liberation()
    call adwaita()
    call darkening()
    call ui_glyphs()
    call missing_file()

    if (failures == 0) then
        write (*, '(a)') "font_size_check: alle Prüfungen bestanden"
        write (*, '(a,i0)') "  Prüfungen: ", checks
    else
        write (*, '(a,i0,a,i0)') "font_size_check: ", failures, " von ", checks, " Prüfungen gescheitert"
        error stop 1
    end if

contains

    subroutine expect(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition
        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            write (*, '(2a)') "FEHLER: ", label
        end if
    end subroutine

    subroutine close(label, actual, wanted)
        character(len=*), intent(in) :: label
        real(c_float), intent(in) :: actual, wanted
        checks = checks + 1
        if (abs(actual - wanted) > TOLERANCE) then
            failures = failures + 1
            write (*, '(3a,f0.6,a,f0.6)') "FEHLER: ", label, ": ", actual, " statt ", wanted
        end if
    end subroutine

    subroutine liberation()
        type(font_page) :: page
        type(font_file) :: source
        type(type_face) :: baked
        integer(c_int8_t), allocatable :: image(:, :, :)
        integer :: ranges(2, 2), x0, y0, x1, y1, at, i
        logical :: changed
        character(len=:), allocatable :: error
        character(len=200) :: latin

        call source%load("assets/fonts/LiberationSans-Regular.ttf", error)
        call expect("Liberation Sans lesbar", source%ready .and. len(error) == 0)
        call page_load(page, "assets/fonts/LiberationSans-Regular.ttf", 13, error)
        call expect("Seite angelegt", allocated(page%pixels))
        call expect("Seite hat die feste Größe", size(page%pixels, 2) == PAGE_WIDTH .and. size(page%pixels, 3) == PAGE_HEIGHT)
        call expect("Schrift ohne Zeichen", size(page%face%codes) == 0)

        ! Dieselben Maße wie eine vorab gebackene Schrift bei 13 Bildpunkten.
        ranges(1, 1) = 65
        ranges(2, 1) = 65
        ranges(1, 2) = 86
        ranges(2, 2) = 86
        call bake_face(source, 13, image, baked, ranges)
        call page_ensure(page, "A", changed)
        call expect("A kam hinzu", changed)
        at = 1
        do i = 1, size(page%face%codes)
            if (page%face%codes(i) == 65) at = i
        end do
        call expect("A steht in der Seite", page%face%codes(at) == 65)
        call close("Vorschub wie gebacken", page%face%glyphs(at)%advance, baked%glyphs(1)%advance)
        call close("Breite wie gebacken", page%face%glyphs(at)%extent(1), baked%glyphs(1)%extent(1))
        call close("Versatz links wie gebacken", page%face%glyphs(at)%offset(1), baked%glyphs(1)%offset(1))
        call close("Versatz oben wie gebacken", page%face%glyphs(at)%offset(2), baked%glyphs(1)%offset(2))
        call expect("A hat ein Bild", page%face%glyphs(at)%extent(1) > 0.0_c_float)
        call expect("Zeilenabstand gesetzt", page%face%line > 0.9_c_float)
        call page_take_dirty(page, x0, y0, x1, y1)
        call expect("geänderter Bereich gemeldet", x1 > x0 .and. y1 > y0)
        call page_take_dirty(page, x0, y0, x1, y1)
        call expect("nach dem Abholen leer", x1 <= x0)

        call page_ensure(page, "A", changed)
        call expect("A schon vorhanden", .not. changed)
        call page_ensure(page, "AV", changed)
        call expect("V kam hinzu", changed)
        call expect("Unterschneidung AV wie gebacken", &
                    abs(kerning_of(page%face, 65, 86) - kerning_of(baked, 65, 86)) <= TOLERANCE)

        ! Fehlendes Zeichen: das Ersatzzeichen steht dafür.
        call page_ensure(page, achar(244)//achar(143)//achar(191)//achar(191), changed)
        call expect("Ersatzzeichen eingetragen", page%face%fallback > 0)
        call expect("fehlendes Zeichen zeigt das Ersatzzeichen", shown_index(page%face, 1114111) > 0)

        ! Ein ganzer Bereich: die Seite füllt ihre Regale, die Zeichenliste bleibt sortiert.
        latin = ""
        do i = 33, 126
            latin(i - 32:i - 32) = achar(i)
        end do
        call page_ensure(page, latin, changed)
        call expect("Zeichen des Bereichs kamen hinzu", changed)
        call expect("Seite nicht voll", .not. page%full)
        call expect("Zeichenliste aufsteigend", sorted(page%face))
        call expect("Leerzeichen hat einen Vorschub", page%face%glyphs(index_of(page%face, 32))%advance > 0.0_c_float)
    end subroutine

    subroutine adwaita()
        type(font_page) :: page
        character(len=:), allocatable :: error
        logical :: changed
        integer :: at

        call page_load(page, "assets/fonts/AdwaitaSans-Regular.ttf", 13, error)
        call expect("Adwaita Sans Regular ist eine TrueType-Schrift", allocated(page%pixels))
        if (.not. allocated(page%pixels)) return
        call expect("Adwaita Sans liest ihre Maße", page%source%ascent > 0 .and. page%source%descent < 0)
        call page_ensure(page, "Hallo Welt", changed)
        call expect("Adwaita Sans rastert Zeichen", changed)
        at = index_of(page%face, 72)
        call expect("H hat ein Bild", page%face%glyphs(at)%extent(1) > 0.0_c_float)
        call expect("Leerzeichen steht in der Seite", index_of(page%face, 32) > 0)
        call expect("H-Vorschub positiv", page%face%glyphs(at)%advance > 0.0_c_float)
        ! Variable Schrift: Die Vorgabeinstanz wird gelesen, ohne Fehler.
        call expect("variable Schrift ohne Fehlermeldung", len(error) == 0)
    end subroutine

    ! Jedes Zeichen der Oberfläche einzeln gerendert hat keine Tinte außerhalb seiner Zelle. Sans und Mono, die Größen
    ! der Oberfläche, mit und ohne Darkening; geprüft wird der Rand um die UV-Zelle (Alpha und Rot) und dass die
    ! UV-Koordinaten auf ganzen Texeln liegen.
    subroutine ui_glyphs()
        character(len=*), parameter :: FACES(2) = [character(len=40) :: &
            "assets/fonts/AdwaitaSans-Regular.ttf", "assets/fonts/AdwaitaMono-Regular.ttf"]
        integer, parameter :: SIZES(2) = [12, 14]
        character(len=*), parameter :: TEXT = &
            "!""#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\]^_`abcdefghijklmnopqrstuvwxyz{|}~" // &
            "äöüÄÖÜß€–—„“”‚‘’§±"
        logical, parameter :: MODES(2) = [.false., .true.]
        type(font_page) :: page
        character(len=:), allocatable :: error
        character(len=120) :: label
        logical :: changed, ok
        integer :: face, size_index, mode, checked, at, code

        checked = 0
        do face = 1, size(FACES)
            do size_index = 1, size(SIZES)
                do mode = 1, size(MODES)
                    if (allocated(page%pixels)) deallocate (page%pixels)
                    call page_load(page, trim(FACES(face)), SIZES(size_index), error, MODES(mode))
                    if (.not. allocated(page%pixels)) then
                        write (label, '(a,i0,a)') "Oberflächenzeichen: Seite fehlt (", SIZES(size_index), " px)"
                        call expect(trim(label), .false.)
                        cycle
                    end if
                    call page_ensure(page, TEXT, changed)
                    ok = .true.
                    do at = 1, size(page%face%codes)
                        if (page%face%glyphs(at)%uv(3) <= page%face%glyphs(at)%uv(1)) cycle
                        if (.not. clean_cell(page, at)) then
                            code = page%face%codes(at)
                            write (label, '(a,i0,a,i0,a,i0,a,i0)') "Oberflächenzeichen ohne Tinte außerhalb der Zelle (", &
                                SIZES(size_index), " px, Zeichen ", code, ", Modus ", mode, ")"
                            call expect(trim(label), .false.)
                            ok = .false.
                        end if
                        checked = checked + 1
                    end do
                    if (ok) call expect("Oberflächenzeichen ohne Tinte außerhalb der Zelle", .true.)
                end do
            end do
        end do
        call expect("Oberflächenzeichen geprüft", checked >= 400)
    end subroutine

    function clean_cell(page, at) result(ok)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at
        logical :: ok
        integer :: x0, y0, x1, y1, column, row, value

        call glyph_rect(page, at, x0, y0, x1, y1)
        ok = .true.
        ! Texelgenaue Koordinaten: UV-Grenzen liegen auf ganzen Bildpunkten.
        if (abs(page%face%glyphs(at)%uv(1) * PAGE_WIDTH - nint(page%face%glyphs(at)%uv(1) * PAGE_WIDTH)) > 1.0e-3) ok = .false.
        if (abs(page%face%glyphs(at)%uv(2) * PAGE_HEIGHT - nint(page%face%glyphs(at)%uv(2) * PAGE_HEIGHT)) > 1.0e-3) ok = .false.
        if (abs(page%face%glyphs(at)%uv(3) * PAGE_WIDTH - nint(page%face%glyphs(at)%uv(3) * PAGE_WIDTH)) > 1.0e-3) ok = .false.
        if (abs(page%face%glyphs(at)%uv(4) * PAGE_HEIGHT - nint(page%face%glyphs(at)%uv(4) * PAGE_HEIGHT)) > 1.0e-3) ok = .false.
        ! Der Ein-Bildpunkt-Rand um die Zelle trägt weder Deckung noch Rot (das Rot mischt der Zeichenweg bei
        ! Darkening dazu; ein heller Rand dort ergäbe den ausblutenden Strich).
        do row = max(1, y0 - 1), min(PAGE_HEIGHT, y1 + 1)
            do column = max(1, x0 - 1), min(PAGE_WIDTH, x1 + 1)
                if (column >= x0 .and. column <= x1 .and. row >= y0 .and. row <= y1) cycle
                value = int(page%pixels(4, column, row))
                if (value < 0) value = value + 256
                if (value > 0) ok = .false.
                ! Ohne Darkening tragen die Seiten im Rotkanal überall Weiß (die ungedunkelte Fassung gibt es nicht).
                if (page%darken) then
                    value = int(page%pixels(1, column, row))
                    if (value < 0) value = value + 256
                    if (value > 0) ok = .false.
                end if
            end do
        end do
    end function

    ! Stem-Darkening und lineare Deckung: die Versatzkurve, die Gamma-Korrektur der Deckung und ihre
    ! Wirkung am gerasterten Zeichen. Das Darkening versetzt den Umriss nur waagerecht nach außen; die Tinte wächst,
    ! Zähler bleiben offen, der Vorschub ändert sich nicht.
    subroutine darkening()
        type(font_page) :: plain, dark, mixed, dosed
        character(len=*), parameter :: PATH = "assets/fonts/AdwaitaSans-Regular.ttf"
        character(len=:), allocatable :: error
        logical :: changed
        integer :: at_plain, at_dark, at_mixed, code
        real(c_float) :: ink_plain, ink_dark, ink_mixed, plain_channel, dark_channel

        call close("Versatz bei 10 px", darken_amount(10), 0.25_c_float)
        call close("Versatz bei 13 px", darken_amount(13), 0.1511_c_float)
        call close("Versatz bei 8 px gedeckelt", darken_amount(8), 0.30_c_float)
        call expect("Versatz ab 24 px null", darken_amount(24) == 0.0_c_float .and. darken_amount(30) == 0.0_c_float)
        call expect("Versatz fällt mit der Größe", darken_amount(10) > darken_amount(13) .and. &
                    darken_amount(13) > darken_amount(20) .and. darken_amount(20) > 0.0_c_float)
        call close("Deckung 0 bleibt 0", linear_coverage(0.0_c_float), 0.0_c_float)
        call close("Deckung 1 bleibt 1", linear_coverage(1.0_c_float), 1.0_c_float)
        call close("Deckung 0,5 wird angehoben", linear_coverage(0.5_c_float), 0.5_c_float**(1.0_c_float / 1.4_c_float))
        call expect("Deckung steigt", linear_coverage(0.2_c_float) > 0.2_c_float .and. &
                    linear_coverage(0.2_c_float) < linear_coverage(0.6_c_float))

        ! Stärke des Darkenings nach der Textfarbe: dunkel voll, hell ein Drittel.
        call close("Stärke dunkle Tinte voll", darken_strength([0.0_c_float, 0.0_c_float, 0.0_c_float]), 1.0_c_float)
        call close("Stärke helle Tinte ein Drittel", darken_strength([1.0_c_float, 1.0_c_float, 1.0_c_float]), &
                   1.0_c_float / 3.0_c_float)
        call expect("Stärke fällt mit der Helligkeit", &
                    darken_strength([0.05_c_float, 0.05_c_float, 0.05_c_float]) > &
                    darken_strength([0.15_c_float, 0.15_c_float, 0.15_c_float]) .and. &
                    darken_strength([0.15_c_float, 0.15_c_float, 0.15_c_float]) > &
                    darken_strength([0.60_c_float, 0.60_c_float, 0.60_c_float]))
        ! Dosis der hellen Tinte: 0,25 ist ein Viertel des vollen Drittels, 0 schaltet sie ab;
        ! dunkle Tinte bleibt in jeder Dosis voll.
        call close("Dosis 0,25: helle Tinte ein Zwölftel", &
                   darken_strength([1.0_c_float, 1.0_c_float, 1.0_c_float], 0.25_c_float), 1.0_c_float / 12.0_c_float)
        call close("Dosis 0,5: helle Tinte ein Sechstel", &
                   darken_strength([1.0_c_float, 1.0_c_float, 1.0_c_float], 0.5_c_float), 1.0_c_float / 6.0_c_float)
        call close("Dosis 0 schaltet helle Tinte ab", &
                   darken_strength([1.0_c_float, 1.0_c_float, 1.0_c_float], 0.0_c_float), 0.0_c_float)
        call close("Dosis lässt dunkle Tinte voll", &
                   darken_strength([0.0_c_float, 0.0_c_float, 0.0_c_float], 0.0_c_float), 1.0_c_float)
        call close("Dosis über 1 wird gedeckelt", &
                   darken_strength([1.0_c_float, 1.0_c_float, 1.0_c_float], 2.0_c_float), 1.0_c_float / 3.0_c_float)

        call page_load(plain, PATH, 11, error)
        call page_load(dark, PATH, 11, error, .true.)
        call page_load(mixed, PATH, 11, error, .true., .true.)
        call page_load(dosed, PATH, 11, error, .true., .false., 0.25_c_float)
        if (.not. allocated(dark%pixels) .or. .not. allocated(mixed%pixels)) then
            call expect("Darkening-Seiten angelegt", .false.)
            return
        end if
        call expect("Darkening versetzt", dark%embolden > 0.0_c_float)
        call expect("ohne Angabe kein Versatz", plain%embolden == 0.0_c_float)

        code = 111
            call page_ensure(plain, "o", changed)
            call page_ensure(dark, "o", changed)
            call page_ensure(mixed, "o", changed)
            at_plain = index_of(plain%face, code)
            at_dark = index_of(dark%face, code)
            at_mixed = index_of(mixed%face, code)
            ink_plain = page_ink(plain, at_plain)
            ink_dark = page_ink(dark, at_dark)
            ink_mixed = page_ink(mixed, at_mixed)
            call expect("Darkening: Tinte wächst", ink_dark > 1.15_c_float * ink_plain)
            call expect("lineare Deckung: Tinte wächst", ink_mixed > ink_dark)
            call expect("Darkening: Vorschub unverändert", &
                        abs(dark%face%glyphs(at_dark)%advance - plain%face%glyphs(at_plain)%advance) <= TOLERANCE)
            call expect("Darkening: Zähler des o bleibt offen", &
                        page_holes(dark, at_dark) >= 1 .and. page_holes(plain, at_plain) >= 1)
            ! Zwei Deckungen je Zeichen: Rot trägt die ungedunkelte Fassung, Alpha die
            ! gedunkelte; der Zeichenweg mischt sie nach der Textfarbe. Die gedunkelte ist überall mindestens so
            ! groß (der versetzte Umriss umschließt den alten), und sie trägt mehr Tinte.
            plain_channel = page_channel_ink(dark, at_dark, 1)
            dark_channel = page_channel_ink(dark, at_dark, 4)
            call expect("Darkening: ungedunkelte Fassung liegt in der Seite", plain_channel > 0.0_c_float)
            call expect("Darkening: gedunkelte Fassung trägt mehr Tinte", dark_channel > plain_channel)
            call expect("Darkening: Deckung wächst je Bildpunkt", channel_contains(dark, at_dark))
            call expect("Darkening: freie Stellen ohne Rot", page_red_background(dark))
            call expect("Darkening: Seite meldet die Angabe", dark%face%darkened .and. &
                        .not. plain%face%darkened)
            ! Die Dosis ändert nur den Mischanteil im Zeichenweg, nicht die gerasterte Seite: Versatz und Kanäle sind
            ! dieselben wie mit voller Dosis; die Seite trägt die Dosis für den Shader.
            call close("Dosis steht auf der Seite", dosed%face%darken_scale, 0.25_c_float)
            call close("Dosis lässt den Versatz unverändert", dosed%embolden, dark%embolden)
            call expect("Dosis: Seite trägt beide Fassungen", dosed%face%darkened)
            call expect("ohne Darkening: Rot bleibt frei", channel_free(plain, at_plain))
    end subroutine darkening

    ! Summe der Deckung eines Zeichens im Atlas (0 bis 255 je Bildpunkt).
    function page_ink(page, at) result(total)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at
        real(c_float) :: total

        integer :: x0, y0, x1, y1, column, row, value

        total = 0.0_c_float
        if (at <= 0) return
        call glyph_rect(page, at, x0, y0, x1, y1)
        do row = y0, y1
            do column = x0, x1
                value = int(page%pixels(4, column, row))
                if (value < 0) value = value + 256
                total = total + real(value, c_float)
            end do
        end do
    end function page_ink

    ! Zahl der leeren Bildpunkte im Inneren des Zeichens; ein offener Zähler liefert mindestens einen.
    function page_holes(page, at) result(count)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at
        integer :: count

        integer :: x0, y0, x1, y1, column, row, value

        count = 0
        if (at <= 0) return
        call glyph_rect(page, at, x0, y0, x1, y1)
        do row = y0 + 1, y1 - 1
            do column = x0 + 1, x1 - 1
                value = int(page%pixels(4, column, row))
                if (value < 0) value = value + 256
                if (value < 20) count = count + 1
            end do
        end do
    end function page_holes

    ! Summe der Deckung eines Zeichens in einem Kanal (1 Rot: ungedunkelt, 4 Alpha: gedunkelt; 0 bis 255).
    function page_channel_ink(page, at, channel) result(total)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at, channel
        real(c_float) :: total

        integer :: x0, y0, x1, y1, column, row, value

        total = 0.0_c_float
        if (at <= 0) return
        call glyph_rect(page, at, x0, y0, x1, y1)
        do row = y0, y1
            do column = x0, x1
                value = int(page%pixels(channel, column, row))
                if (value < 0) value = value + 256
                total = total + real(value, c_float)
            end do
        end do
    end function page_channel_ink

    ! Die ungedunkelte Deckung ist an keinem Bildpunkt größer als die gedunkelte (der versetzte Umriss umschließt
    ! den alten); ein Bildpunkt Unterschied ist Rundung der beiden Rasterungen.
    function channel_contains(page, at) result(ok)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at
        logical :: ok

        integer :: x0, y0, x1, y1, column, row, plain_value, dark_value

        ok = .false.
        if (at <= 0) return
        call glyph_rect(page, at, x0, y0, x1, y1)
        ok = .true.
        do row = y0, y1
            do column = x0, x1
                plain_value = int(page%pixels(1, column, row))
                if (plain_value < 0) plain_value = plain_value + 256
                dark_value = int(page%pixels(4, column, row))
                if (dark_value < 0) dark_value = dark_value + 256
                if (plain_value > dark_value + 1) ok = .false.
            end do
        end do
    end function channel_contains

    ! Wo die Seite leer ist (Alpha 0), muss auch das Rot 0 sein: Der Zeichenweg mischt beide Kanäle, ein Rot in der
    ! Luft um ein Zeichen ergäbe beim Filtern einen hellen Rand.
    function page_red_background(page) result(ok)
        type(font_page), intent(in) :: page
        logical :: ok

        integer :: column, row

        ok = .true.
        do row = 1, size(page%pixels, 3)
            do column = 1, size(page%pixels, 2)
                if (page%pixels(4, column, row) == 0_c_int8_t) then
                    if (page%pixels(1, column, row) /= 0_c_int8_t) ok = .false.
                end if
            end do
        end do
    end function page_red_background

    ! Ohne Darkening bleibt der rote Kanal der Seite unberührt (-1, als Byte 255).
    function channel_free(page, at) result(ok)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at
        logical :: ok

        integer :: x0, y0, x1, y1, column, row

        ok = .false.
        if (at <= 0) return
        call glyph_rect(page, at, x0, y0, x1, y1)
        ok = .true.
        do row = y0, y1
            do column = x0, x1
                if (page%pixels(1, column, row) /= -1_c_int8_t) ok = .false.
            end do
        end do
    end function channel_free

    ! Rechteck eines Zeichens in der Seite aus seinen UV-Anteilen (halboffen).
    subroutine glyph_rect(page, at, x0, y0, x1, y1)
        type(font_page), intent(in) :: page
        integer, intent(in) :: at
        integer, intent(out) :: x0, y0, x1, y1

        x0 = nint(page%face%glyphs(at)%uv(1) * real(PAGE_WIDTH, c_float)) + 1
        y0 = nint(page%face%glyphs(at)%uv(2) * real(PAGE_HEIGHT, c_float)) + 1
        x1 = nint(page%face%glyphs(at)%uv(3) * real(PAGE_WIDTH, c_float))
        y1 = nint(page%face%glyphs(at)%uv(4) * real(PAGE_HEIGHT, c_float))
    end subroutine glyph_rect

    subroutine missing_file()
        type(font_page) :: page
        character(len=:), allocatable :: error
        logical :: changed

        call page_load(page, "assets/fonts/does-not-exist.ttf", 13, error)
        call expect("fehlende Datei meldet einen Fehler", len(error) > 0)
        call page_ensure(page, "A", changed)
        call expect("fehlende Datei rastert nichts", .not. changed)
    end subroutine

    function index_of(face, code) result(at)
        type(type_face), intent(in) :: face
        integer, intent(in) :: code
        integer :: at, i
        at = 0
        do i = 1, size(face%codes)
            if (face%codes(i) == code) at = i
        end do
    end function

    function sorted(face) result(ok)
        type(type_face), intent(in) :: face
        logical :: ok
        integer :: i
        ok = .true.
        do i = 2, size(face%codes)
            if (face%codes(i) <= face%codes(i - 1)) ok = .false.
        end do
    end function

end program font_size_check
