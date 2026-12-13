! Area: gui
! Modultest für variable Schriften (truetype_variation.f90) an der eingecheckten Adwaita Sans: Achsen und Instanzen
! aus fvar, Umrisse und Vorschübe an neun Lagen gegen die Bezugswerte aus fontTools
! (test/reference/font_variation_adwaita.txt) auf 1/64 Einheit, Vorschübe aus HVAR gleich denen aus den
! Phantompunkten, die Vorgabelage bitgleich zur Schrift ohne Wahl, Klemmen und Fehler, Unterschneidung unverändert,
! Tinte wächst mit dem Gewicht.
program truetype_variation_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_positive_inf
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: files, only: read_binary_file
    use :: truetype
    use :: truetype_variation, only: advance_delta, font_variation, variation_read, variation_set
    implicit none

    character(len=*), parameter :: SANS_PATH = "assets/fonts/AdwaitaSans-Regular.ttf"
    character(len=*), parameter :: LIBERATION_PATH = "assets/fonts/LiberationSans-Regular.ttf"
    character(len=*), parameter :: REFERENCE = "test/reference/font_variation_adwaita.txt"
    real(real64), parameter :: TOLERANCE = 1.0_real64 / 64.0_real64
    ! Runden der Zufallsprüfung an den Tabellen fvar, avar, gvar und HVAR (je Runde alle Zeichen von Latin-1).
    integer, parameter :: FUZZ_ROUNDS = 120
    type(font_file) :: font, plain, liberation
    character(len=:), allocatable :: error
    integer :: failures, i, glyph
    logical :: clamped, same
    real(c_float), allocatable :: points(:, :), plain_points(:, :), image(:, :), plain_image(:, :)
    logical, allocatable :: on_curve(:), plain_on(:)
    integer, allocatable :: ends(:), plain_ends(:), hvar_advances(:)
    integer :: left, top, plain_left, plain_top, weight
    real :: ink(5), worst
    integer(int64) :: state

    failures = 0
    call font%load(SANS_PATH, error)
    call plain%load(SANS_PATH, error)
    call check("Adwaita Sans lässt sich lesen", font%ready .and. plain%ready)
    if (.not. font%ready) error stop 1

    ! --- fvar: Achsen und benannte Instanzen ---
    call check("zwei Achsen opsz und wght", font%variation%axis_count == 2)
    if (font%variation%axis_count == 2) then
        call check("Achse opsz 14 bis 32, Vorgabe 14", font%variation%tags(1) == "opsz" .and. &
                   font%variation%axis_min(1) == 14 .and. font%variation%axis_default(1) == 14 .and. &
                   font%variation%axis_max(1) == 32)
        call check("Achse wght 100 bis 900, Vorgabe 400", font%variation%tags(2) == "wght" .and. &
                   font%variation%axis_min(2) == 100 .and. font%variation%axis_default(2) == 400 .and. &
                   font%variation%axis_max(2) == 900)
    end if
    call check("neun benannte Instanzen, die siebte (Bold) bei wght 700", font%variation%instance_count == 9)
    if (font%variation%instance_count == 9) call check("Instanzen Thin bis Black in Schritten von 100", &
        all(nint(font%variation%instances(2, :)) == [(100 * i, i = 1, 9)]) .and. &
        all(nint(font%variation%instances(1, :)) == 14))
    call check("avar, gvar und HVAR gefunden", font%variation%avar >= 0 .and. font%variation%gvar >= 0 .and. &
               font%variation%hvar >= 0)

    ! --- Vorgabelage: nichts ändert sich ---
    call font%set_variation(["wght", "opsz"], [400.0_real64, 14.0_real64], error)
    call check("wght 400 ist die Vorgabe: keine Variation", len(error) == 0 .and. .not. font%varied)
    same = .true.
    do glyph = 0, font%glyph_count - 1, 7
        call font%outline(glyph, points, on_curve, ends)
        call plain%outline(glyph, plain_points, plain_on, plain_ends)
        if (size(points) /= size(plain_points)) then
            same = .false.
        else if (any(points /= plain_points)) then
            same = .false.
        end if
        if (font%advance_of(glyph) /= plain%advance_of(glyph)) same = .false.
    end do
    call check("Vorgabelage: Umrisse und Vorschübe bitgleich", same)

    ! --- Bezugswerte aus fontTools ---
    call compare_reference(worst)
    print '(a, f0.6, a)', "truetype_variation_check: größte Abweichung gegen fontTools ", worst, " Einheiten"
    call check("größte Abweichung unter 1/1000 Einheit (Rundung von real32)", worst < 1.0e-3)

    ! --- Vorschübe aus HVAR gleich denen aus den Phantompunkten ---
    call font%set_variation(["wght"], [700.0_real64], error)
    allocate (hvar_advances(font%glyph_count))
    do glyph = 0, font%glyph_count - 1
        hvar_advances(glyph + 1) = font%advance_of(glyph)
    end do
    call font%set_variation(["wght"], [700.0_real64], error, use_phantoms=.true.)
    same = .true.
    do glyph = 0, font%glyph_count - 1
        if (abs(font%advance_of(glyph) - hvar_advances(glyph + 1)) > 1) same = .false.
    end do
    call check("wght 700: Vorschübe aus HVAR und aus den Phantompunkten auf eine Einheit gleich", same)
    call check("wght 700: fetter ist breiter (a, m)", hvar_advances(font%glyph_of(97) + 1) > &
               plain%advance_of(plain%glyph_of(97)) .and. hvar_advances(font%glyph_of(109) + 1) > &
               plain%advance_of(plain%glyph_of(109)))

    ! --- Unterschneidung: aus kern (Adwaita hat keine, GPOS liest die Engine nicht), von der Lage unberührt ---
    call check("Unterschneidung A/V unverändert", font%kerning(font%glyph_of(65), font%glyph_of(86)) == &
               plain%kerning(plain%glyph_of(65), plain%glyph_of(86)))

    ! --- Klemmen und Fehler ---
    call font%set_variation(["wght"], [1000.0_real64], error, clamped)
    call font%outline(font%glyph_of(97), points, on_curve, ends)
    call font%set_variation(["wght"], [900.0_real64], error)
    call font%outline(font%glyph_of(97), plain_points, plain_on, plain_ends)
    call check("wght 1000 wird auf 900 geklemmt", clamped .and. all(points == plain_points))
    call font%set_variation(["wdth"], [100.0_real64], error)
    call check("unbekannte Achse wdth: Ursache, Vorgabeinstanz", len(error) > 0 .and. .not. font%varied)
    if (len(error) > 0) print '(2a)', "  Meldung: ", error
    call font%set_variation(["wght"], [ieee_value(1.0_real64, ieee_positive_inf)], error)
    call check("unendlicher Wert: Ursache", len(error) > 0 .and. .not. font%varied)
    call liberation%load(LIBERATION_PATH, error)
    call liberation%set_variation(["wght"], [700.0_real64], error)
    call check("Liberation Sans hat keine Achsen: Ursache", len(error) > 0 .and. .not. liberation%varied)

    ! --- Bild: Tinte wächst mit dem Gewicht, Vorgabe bitgleich ---
    call font%set_variation(["wght"], [400.0_real64], error)
    call font%render(font%glyph_of(111), 48.0 / 2048.0, image, left, top)
    call plain%render(plain%glyph_of(111), 48.0 / 2048.0, plain_image, plain_left, plain_top)
    call check("Bild des o bei wght 400 bitgleich", all(shape(image) == shape(plain_image)) .and. &
               left == plain_left .and. top == plain_top)
    if (all(shape(image) == shape(plain_image))) call check("  und Bildpunkt für Bildpunkt", all(image == plain_image))
    do i = 1, 5
        weight = 300 + 100 * i
        call font%set_variation(["wght"], [real(weight, real64)], error)
        call font%render(font%glyph_of(111), 48.0 / 2048.0, image, left, top)
        ink(i) = sum(image)
    end do
    call check("Tinte des o wächst von 400 bis 800", all(ink(2:5) > ink(1:4)) .and. ink(4) > 1.2 * ink(1))
    print '(a, 5(1x, f0.1))', "truetype_variation_check: Tinte des o bei 48 px, wght 400 bis 800:", ink

    call fuzz_tables(FUZZ_ROUNDS)
    call overflow_guards()

    if (failures > 0) then
        print '(a, i0, a)', "truetype_variation_check: ", failures, " Prüfungen gescheitert"
        error stop 1
    end if
    print '(a)', "truetype_variation_check: alle Prüfungen bestanden"

contains

    ! Zufallsprüfung: einzelne Bytes oder 16-Bit-Felder der Variationstabellen werden verändert, die Schrift geladen
    ! und an wght 700 (jede dritte Runde mit Vorschüben aus den Phantompunkten) vermessen. Erwartet: kein Abbruch
    ! (auch unter sanitize), endliche Punkte, stimmige Züge, Vorschübe in 0..65535.
    subroutine fuzz_tables(rounds)
        integer, intent(in) :: rounds

        integer(c_int8_t), allocatable :: original(:), bytes(:)
        integer :: offsets(4), lengths(4), tables, i, k, round, table, at, code, n, loaded
        type(font_file) :: shaken
        character(len=4) :: tag
        logical :: broken

        if (.not. read_binary_file(SANS_PATH, original)) then
            call check("Schrift für die Zufallsprüfung lesbar", .false.)
            return
        end if
        offsets = -1
        lengths = 0
        tables = byte_at(original, 4) * 256 + byte_at(original, 5)
        do i = 0, tables - 1
            at = 12 + 16 * i
            do k = 1, 4
                tag(k:k) = achar(byte_at(original, at + k - 1))
            end do
            k = findloc(["fvar", "avar", "gvar", "HVAR"], tag, dim=1)
            if (k == 0) cycle
            offsets(k) = word_at(original, at + 8)
            lengths(k) = word_at(original, at + 12)
        end do
        call check("Zufallsprüfung: alle vier Variationstabellen gefunden", all(offsets > 0))
        if (.not. all(offsets > 0)) return
        state = 7046029254386353131_int64
        loaded = 0
        do round = 1, rounds
            bytes = original
            table = 1 + below(4)
            n = 1 + below(8)
            do k = 1, n
                ! Ein Drittel der Änderungen trifft Kopf und Verweise am Anfang der Tabelle, der Rest irgendwo.
                if (below(3) == 0) then
                    at = offsets(table) + below(min(lengths(table), 64))
                else
                    at = offsets(table) + below(lengths(table))
                end if
                select case (below(3))
                case (0)
                    bytes(at + 1) = int(below(256) - 128, c_int8_t)
                case (1)
                    bytes(at + 1) = -1_c_int8_t
                    if (at + 2 <= size(bytes)) bytes(at + 2) = -1_c_int8_t
                case default
                    bytes(at + 1) = 0_c_int8_t
                    if (at + 2 <= size(bytes)) bytes(at + 2) = 0_c_int8_t
                end select
            end do
            call shaken%load_bytes(bytes, error)
            if (.not. shaken%ready) cycle
            loaded = loaded + 1
            call shaken%set_variation(["wght"], [700.0_real64], error, use_phantoms=mod(round, 3) == 0)
            broken = .false.
            do code = 32, 255
                glyph = shaken%glyph_of(code)
                if (shaken%advance_of(glyph) < 0 .or. shaken%advance_of(glyph) > 65535) broken = .true.
                call shaken%outline(glyph, points, on_curve, ends)
                if (size(points, 2) /= size(on_curve)) broken = .true.
                if (any(.not. abs(points) <= huge(1.0_c_float))) broken = .true.
                if (size(ends) > 0) then
                    if (ends(size(ends)) /= size(on_curve)) broken = .true.
                end if
            end do
            if (broken) then
                call check("Zufallsprüfung: stimmiger Umriss", .false.)
                print '(a, i0, a, i0)', "  Runde ", round, ", Tabelle ", table
            end if
        end do
        call check("Zufallsprüfung: die meisten Schriften lassen sich laden", loaded > rounds / 2)
        print '(a, i0, a, i0, a)', "truetype_variation_check: Zufallsprüfung ", rounds, " Runden, ", loaded, " geladen"
    end subroutine fuzz_tables

    ! Verweise und Zeilen aus einer Datei dürfen nicht überlaufen: gvar mit 0x7FFFFFFF und ein HVAR-Eintrag, dessen
    ! inner * row_size über 2 hoch 31 liegt (Zeile 6 statt hinter den Daten).
    subroutine overflow_guards()
        integer(c_int8_t), allocatable :: original(:), bytes(:), crafted(:)
        type(font_variation) :: var
        integer :: fvar, avar, gvar, hvar, i
        real(real64) :: delta

        if (.not. read_binary_file(SANS_PATH, original)) then
            call check("Schrift für die Überlaufprüfung lesbar", .false.)
            return
        end if
        fvar = table_offset(original, "fvar")
        avar = table_offset(original, "avar")
        gvar = table_offset(original, "gvar")
        hvar = table_offset(original, "HVAR")
        call check("Überlaufprüfung: die vier Tabellen gefunden", min(fvar, avar, gvar, hvar) >= 0)
        if (min(fvar, avar, gvar, hvar) < 0) return

        bytes = original
        call put32(bytes, gvar + 8, 2147483647)
        call variation_read(var, bytes, fvar, avar, gvar, hvar)
        call check("gvar: sharedTuplesOffset 0x7FFFFFFF wird verworfen", var%gvar == -1)

        allocate (crafted(66000))
        crafted = 0_c_int8_t
        call put16(crafted, 0, 1)
        call put16(crafted, 4, 16)
        call put16(crafted, 8, 1)
        call put16(crafted, 10, 20)
        do i = 0, 3
            crafted(17 + i) = int(iachar("wght"(i + 1:i + 1)), c_int8_t)
        end do
        call put32(crafted, 20, -65536)
        call put32(crafted, 24, 0)
        call put32(crafted, 28, 65536)
        call put16(crafted, 64, 1)
        call put32(crafted, 68, 16)
        call put32(crafted, 72, 0)
        call put16(crafted, 80, 1)
        call put32(crafted, 82, 16)
        call put16(crafted, 86, 1)
        call put32(crafted, 88, 32)
        call put16(crafted, 96, 1)
        call put16(crafted, 98, 2)
        call put16(crafted, 100, 49152)
        call put16(crafted, 102, 16384)
        call put16(crafted, 104, 16384)
        call put16(crafted, 106, 49152)
        call put16(crafted, 108, 16384)
        call put16(crafted, 110, 16384)
        call put16(crafted, 112, 65535)
        call put16(crafted, 114, 32768)
        call put16(crafted, 116, 32768)
        do i = 0, 32767
            call put16(crafted, 118 + 2 * i, 1)
        end do
        call variation_read(var, crafted, 0, -1, -1, 64)
        call check("HVAR: der Speicher wird gelesen", var%hvar == 64 .and. var%region_count == 2)
        call variation_set(var, crafted, [1.0_real64])
        delta = advance_delta(var, crafted, 65534)
        call check("HVAR: inner * row_size läuft nicht über (keine Verschiebung statt 32.768)", delta == 0.0_real64)
    end subroutine overflow_guards

    ! Lage einer Tabelle in der Schrift, -1 wenn es sie nicht gibt.
    integer function table_offset(bytes, wanted) result(offset)
        integer(c_int8_t), intent(in) :: bytes(:)
        character(len=4), intent(in) :: wanted

        character(len=4) :: tag
        integer :: tables, i, at, k

        tables = byte_at(bytes, 4) * 256 + byte_at(bytes, 5)
        offset = -1
        do i = 0, tables - 1
            at = 12 + 16 * i
            do k = 1, 4
                tag(k:k) = achar(byte_at(bytes, at + k - 1))
            end do
            if (tag == wanted) then
                offset = word_at(bytes, at + 8)
                return
            end if
        end do
    end function table_offset

    ! 16 und 32 Bit mit dem höchstwertigen Byte voran, wie in der Datei.
    subroutine put16(bytes, at, value)
        integer(c_int8_t), intent(inout) :: bytes(:)
        integer, intent(in) :: at, value

        bytes(at + 1) = int(iand(shiftr(value, 8), 255), c_int8_t)
        bytes(at + 2) = int(iand(value, 255), c_int8_t)
    end subroutine put16

    subroutine put32(bytes, at, value)
        integer(c_int8_t), intent(inout) :: bytes(:)
        integer, intent(in) :: at, value

        bytes(at + 1) = int(iand(shiftr(value, 24), 255), c_int8_t)
        bytes(at + 2) = int(iand(shiftr(value, 16), 255), c_int8_t)
        bytes(at + 3) = int(iand(shiftr(value, 8), 255), c_int8_t)
        bytes(at + 4) = int(iand(value, 255), c_int8_t)
    end subroutine put32

    ! Zufallszahl 0..limit-1 aus einer festen Folge (xorshift).
    integer function below(limit) result(value)
        integer, intent(in) :: limit

        state = ieor(state, shiftl(state, 13))
        state = ieor(state, shiftr(state, 7))
        state = ieor(state, shiftl(state, 17))
        value = int(modulo(shiftr(state, 11), int(max(limit, 1), int64)))
    end function below

    integer function byte_at(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = iand(int(bytes(at + 1)), 255)
    end function byte_at

    integer function word_at(bytes, at) result(value)
        integer(c_int8_t), intent(in) :: bytes(:)
        integer, intent(in) :: at

        value = ior(shiftl(byte_at(bytes, at) * 256 + byte_at(bytes, at + 1), 16), &
                    byte_at(bytes, at + 2) * 256 + byte_at(bytes, at + 3))
    end function word_at

    subroutine check(name, ok)
        character(len=*), intent(in) :: name
        logical, intent(in) :: ok

        if (.not. ok) then
            failures = failures + 1
            print '(2a)', "GESCHEITERT: ", name
        end if
    end subroutine check

    ! Liest die Bezugswerte und vergleicht je Lage jedes Zeichen: gleiche Zahl der Punkte, gleiche Art (auf der Kurve
    ! oder Leitpunkt), jede Koordinate auf TOLERANCE, Vorschub gleich dem gerundeten von fontTools.
    subroutine compare_reference(worst)
        real, intent(out) :: worst

        integer :: unit, status, code, count, k, at, cases, glyphs, bad_points, bad_advances, on, position
        character(len=512) :: line
        character(len=4), allocatable :: tags(:)
        real(real64), allocatable :: values(:)
        real(real64) :: width, x, y
        character(len=64) :: word

        worst = 0.0
        cases = 0
        glyphs = 0
        bad_points = 0
        bad_advances = 0
        open (newunit=unit, file=REFERENCE, status="old", action="read", iostat=status)
        call check("Bezugswerte lesbar ("//REFERENCE//")", status == 0)
        if (status /= 0) return
        do
            read (unit, '(a)', iostat=status) line
            if (status /= 0) exit
            if (line(1:1) == "#") cycle
            if (line(1:5) == "case ") then
                ! "case opsz=24 wght=650": je Wort ein Kennzeichen und ein Wert.
                allocate (tags(0), values(0))
                position = 6
                do while (position <= len_trim(line))
                    at = index(line(position:), " ")
                    if (at == 0) at = len_trim(line(position:)) + 1
                    word = line(position:position + at - 2)
                    position = position + at
                    if (len_trim(word) < 6) cycle
                    tags = [tags, word(1:4)]
                    read (word(6:), *) x
                    values = [values, x]
                end do
                call font%set_variation(tags, values, error)
                if (len(error) > 0) print '(2a)', "  ", error
                deallocate (tags, values)
                cases = cases + 1
                cycle
            end if
            read (line(7:), *) code, width, count
            glyphs = glyphs + 1
            glyph = font%glyph_of(code)
            call font%outline(glyph, points, on_curve, ends)
            if (font%advance_of(glyph) /= nint(width)) then
                bad_advances = bad_advances + 1
                if (bad_advances <= 5) print '(a, i0, a, i0, a, f0.3)', "  Vorschub von ", code, ": ", &
                    font%advance_of(glyph), " statt ", width
            end if
            if (size(on_curve) /= count) then
                bad_points = bad_points + 1
                print '(a, i0, a, i0, a, i0)', "  Punkte von ", code, ": ", size(on_curve), " statt ", count
            end if
            do k = 1, count
                read (unit, *) x, y, on
                if (k > size(on_curve)) cycle
                worst = max(worst, real(abs(points(1, k) - x)), real(abs(points(2, k) - y)))
                if (abs(points(1, k) - x) > TOLERANCE .or. abs(points(2, k) - y) > TOLERANCE .or. &
                    on_curve(k) .neqv. (on == 1)) then
                    bad_points = bad_points + 1
                    if (bad_points <= 5) print '(a, i0, a, i0, 4(1x, f0.4))', "  Punkt ", k, " von ", code, &
                        points(:, k), x, y
                end if
            end do
        end do
        close (unit)
        call check("neun Lagen und alle Zeichen gelesen", cases == 9 .and. glyphs > 9 * 30)
        call check("Umrisse auf 1/64 Einheit gleich fontTools", bad_points == 0)
        call check("Vorschübe gleich den gerundeten von fontTools", bad_advances == 0)
    end subroutine compare_reference

end program truetype_variation_check
