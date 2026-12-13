! Schriften als Daten, ohne GPU und ohne Zeichenweg: ein Zeichen mit seinem Ausschnitt im Atlas (glyph_box), eine
! Schrift aus sortierten Unicode-Nummern mit Unterschneidung (type_face), UTF-8 nach Unicode und die Maße eines Texts.
! Die Textschicht (text_overlay.f90) und die Zeichenliste der Oberfläche (ui_shapes.f90, ui_draw.f90) setzen denselben
! Text mit denselben Zahlen; deshalb liegen die gemeinsamen Teile hier (text_overlay reicht sie unter denselben Namen
! weiter).
!
! Die eingebaute Schrift (Schrift 0) ist ein Atlas gleich breiter Zeichen: 16 Spalten, 14 Zeilen, Zeichen 32 bis 255, je
! Zelle halb so breit wie hoch.
module type_faces
    use, intrinsic :: iso_c_binding, only: c_float, c_null_ptr, c_ptr
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: glyph_box, type_face, utf8_to_codes, utf8_to_latin1, codes_to_utf8, glyph_index, pair_key, kerning_of, &
              shown_index, face_width, face_advance, darken_strength, sdf_weight_texels, sdf_length_texels, &
              builtin_block, face_block, rotate_point, rotated_rect

    ! Drehung eines Texts um 90°: keine, gegen den Uhrzeigersinn (Lesen von unten nach oben) oder im
    ! Uhrzeigersinn. Bei 90° liegt das Raster genau; die Zeichen werden nur gedreht abgetastet, nicht neu gerastert.
    integer, parameter, public :: TEXT_ROTATE_NONE = 0, TEXT_ROTATE_CCW = 1, TEXT_ROTATE_CW = 2

    ! Steht für eine ungültige Folge in UTF-8 und, wenn die Schrift es hat, für Zeichen, die ihr fehlen.
    integer, parameter, public :: REPLACEMENT_CHARACTER = 65533
    integer, parameter, public :: LINE_FEED = 10, QUESTION_MARK = 63
    ! Atlas der eingebauten Schrift: Spalten, Zeilen, erstes Zeichen; Breite eines Zeichens zu seiner Höhe.
    integer, parameter, public :: ATLAS_COLUMNS = 16, ATLAS_ROWS = 14, FIRST_CODE = 32
    real(c_float), parameter, public :: GLYPH_ASPECT = 0.5_c_float

    ! Ein Zeichen einer Schrift mit eigenem Atlas. Längen in Zeilenhöhen: mal der Größe der Beschriftung genommen
    ! ergeben sie Einheiten der Zeichenfläche.
    type :: glyph_box
        real(c_float) :: uv(4) = 0.0_c_float          ! Ausschnitt im Atlas: links, oben, rechts, unten
        real(c_float) :: offset(2) = 0.0_c_float      ! linke obere Ecke des Bilds ab Schreibstelle und Oberkante der Zeile
        real(c_float) :: extent(2) = 0.0_c_float      ! Breite und Höhe des Bilds (0: nichts zu zeichnen)
        real(c_float) :: sample_rect(4) = 0.0_c_float  ! Ausschnitt in Bildpunkten, nur mit type_face%clamped
        real(c_float) :: advance = 0.0_c_float        ! so weit rückt die Schreibstelle vor
    end type glyph_box

    ! Eine Schrift: ihr Atlas, ihre Zeichen als aufsteigend sortierte Unicode-Nummern (codes) mit je einem
    ! glyph_box an derselben Stelle, der Abstand der Zeilen und, wenn die Schrift das führt, die Unterschneidung
    ! als sortierte Liste der Paare (pair_key aus erstem und zweitem Zeichen) mit dem Versatz in Zeilenhöhen.
    ! fallback ist die Stelle des Zeichens, das für fehlende steht (Ersatzzeichen, sonst Fragezeichen; 0: keins).
    type :: type_face
        type(c_ptr) :: texture = c_null_ptr
        integer, allocatable :: codes(:)
        type(glyph_box), allocatable :: glyphs(:)
        integer :: fallback = 0
        real(c_float) :: line = 1.0_c_float
        ! Zeichen mit eigener Farbe (Schrift aus einem fertigen Bild): Sie gehen im Shader den Weg der Bilder, die
        ! Farbe der Beschriftung tönt sie nur; sonst gibt der Atlas die Form und die Beschriftung die Farbe.
        logical :: colored = .false.
        logical :: clamped = .false.                  ! Rand jedes Zeichens klemmen, ohne Mipmaps
        ! Schriftseite mit Stem-Darkening (font_size.f90): Der Alphakanal trägt die gedunkelte Deckung, der rote die
        ! ungedunkelte. Der Zeichenweg mischt beide nach der Helligkeit der Textfarbe (darken_strength), damit helle
        ! Tinte auf dunklem Grund nicht so fett wird wie dunkle auf hellem. darken_scale dosiert die helle Tinte
        ! (1 = ein Drittel, 0,25 = ein Viertel davon; dunkle Tinte bleibt voll).
        logical :: darkened = .false.
        real(c_float) :: darken_scale = 1.0_c_float
        ! SDF-Schrift (sdf_pages.f90): Die Seite trägt je Texel ein Byte des Abstandsfelds (ein Kanal, R8).
        ! sdf_range ist die Reichweite R in Texeln, sdf_em die Atlas-Bildpunkte je Geviert; der Shader rechnet die
        ! Deckung aus dem Abstand und der Zahl der Texel je Bildpunkt (ui.frag FLAG_SDF).
        logical :: sdf = .false.
        real(c_float) :: sdf_range = 0.0_c_float
        real(c_float) :: sdf_em = 0.0_c_float
        ! Atlas-Bildpunkte je Zeilenhöhe (ascent - descent in Geviert mal sdf_em). Effektmaße des Texts
        ! stehen in Zeilenhöhen wie die Textgröße und werden damit zu Texeln (sdf_length_texels).
        real(c_float) :: sdf_line = 0.0_c_float
        integer(int64), allocatable :: kern_pairs(:)
        real(c_float), allocatable :: kern_shifts(:)
    end type type_face

contains

    ! Wandelt UTF-8 in Unicode-Nummern. Jede ungültige Folge wird zu einem Ersatzzeichen (U+FFFD), und zwar ihr
    ! längster gültiger Anfang als eines (wie es Unicode empfiehlt): Ein Folgebyte ohne Anfang, ein Anfangsbyte, das
    ! es nicht gibt (zu lang kodiert, über U+10FFFF), Ersatzwerte (U+D800 bis U+DFFF) und abgebrochene Folgen.
    pure function utf8_to_codes(text) result(codes)
        character(len=*), intent(in) :: text
        integer, allocatable :: codes(:)

        integer :: i, count, byte, next, needed, code, low, high, k

        allocate (codes(len(text)))
        count = 0
        i = 1
        do while (i <= len(text))
            byte = iachar(text(i:i))
            count = count + 1
            i = i + 1
            codes(count) = REPLACEMENT_CHARACTER
            ! Zahl der Folgebytes und der erlaubte Bereich des ersten davon (Tabelle 3-7 des Unicode-Standards).
            low = 128
            high = 191
            select case (byte)
            case (0:127)
                codes(count) = byte
                cycle
            case (194:223)
                needed = 1
                code = byte - 192
            case (224:239)
                needed = 2
                code = byte - 224
                if (byte == 224) low = 160
                if (byte == 237) high = 159
            case (240:244)
                needed = 3
                code = byte - 240
                if (byte == 240) low = 144
                if (byte == 244) high = 143
            case default
                cycle
            end select
            do k = 1, needed
                if (i > len(text)) exit
                next = iachar(text(i:i))
                if (next < low .or. next > high) exit
                code = 64 * code + next - 128
                i = i + 1
                low = 128
                high = 191
                if (k == needed) codes(count) = code
            end do
        end do
        codes = codes(:count)
    end function utf8_to_codes

    ! Wandelt UTF-8 in die Zeichennummern von Latin-1 (0 bis 255) für die eingebaute Schrift. Was es dort nicht gibt
    ! und was ungültig ist, wird zum Fragezeichen.
    pure function utf8_to_latin1(text) result(codes)
        character(len=*), intent(in) :: text
        integer, allocatable :: codes(:)

        integer :: i

        codes = utf8_to_codes(text)
        do i = 1, size(codes)
            if (codes(i) > 255) codes(i) = QUESTION_MARK
        end do
    end function utf8_to_latin1

    ! Stelle des Zeichens code in der Schrift (Suche in der sortierten Liste); 0, wenn sie es nicht hat.
    pure function glyph_index(face, code) result(found)
        type(type_face), intent(in) :: face
        integer, intent(in) :: code
        integer :: found

        integer :: low, high, middle

        found = 0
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
                found = middle
                return
            end if
        end do
    end function glyph_index

    ! Schlüssel eines Paars für die Liste der Unterschneidungen: steigt mit dem ersten, dann mit dem zweiten Zeichen.
    elemental function pair_key(left, right) result(key)
        integer, intent(in) :: left, right
        integer(int64) :: key

        key = int(left, int64) * 2097152_int64 + int(right, int64)
    end function pair_key

    ! Unterschneidung zwischen den Zeichen left und right in Zeilenhöhen (0, wenn die Schrift für das Paar keine
    ! führt).
    pure function kerning_of(face, left, right) result(shift)
        type(type_face), intent(in) :: face
        integer, intent(in) :: left, right
        real(c_float) :: shift

        integer(int64) :: key
        integer :: low, high, middle

        shift = 0.0_c_float
        if (.not. allocated(face%kern_pairs)) return
        key = pair_key(left, right)
        low = 1
        high = size(face%kern_pairs)
        do while (low <= high)
            middle = (low + high) / 2
            if (face%kern_pairs(middle) < key) then
                low = middle + 1
            else if (face%kern_pairs(middle) > key) then
                high = middle - 1
            else
                shift = face%kern_shifts(middle)
                return
            end if
        end do
    end function kerning_of

    ! Stelle, unter der ein Zeichen gezeichnet wird: seine eigene, für Steuerzeichen und was der Schrift fehlt die
    ! des Ersatzzeichens (0: gar nichts).
    pure function shown_index(face, code) result(found)
        type(type_face), intent(in) :: face
        integer, intent(in) :: code
        integer :: found

        found = 0
        if (code >= FIRST_CODE .and. .not. (code >= 127 .and. code < 160)) found = glyph_index(face, code)
        if (found == 0) found = face%fallback
    end function shown_index

    ! Unicode-Nummern als UTF-8 (für Schriften mit Zeichen auf Abruf): Ungültiges wird zum Ersatzzeichen.
    pure function codes_to_utf8(codes) result(text)
        integer, intent(in) :: codes(:)
        character(len=:), allocatable :: text

        integer :: i, code, n

        allocate (character(len=4 * size(codes)) :: text)
        n = 0
        do i = 1, size(codes)
            code = codes(i)
            if (code < 0 .or. code > 1114111 .or. (code >= 55296 .and. code <= 57343)) &
                code = REPLACEMENT_CHARACTER
            if (code < 128) then
                text(n + 1:n + 1) = char(code)
                n = n + 1
            else if (code < 2048) then
                text(n + 1:n + 1) = char(192 + code / 64)
                text(n + 2:n + 2) = char(128 + mod(code, 64))
                n = n + 2
            else if (code < 65536) then
                text(n + 1:n + 1) = char(224 + code / 4096)
                text(n + 2:n + 2) = char(128 + mod(code / 64, 64))
                text(n + 3:n + 3) = char(128 + mod(code, 64))
                n = n + 3
            else
                text(n + 1:n + 1) = char(240 + code / 262144)
                text(n + 2:n + 2) = char(128 + mod(code / 4096, 64))
                text(n + 3:n + 3) = char(128 + mod(code / 64, 64))
                text(n + 4:n + 4) = char(128 + mod(code, 64))
                n = n + 4
            end if
        end do
        text = text(:n)
    end function codes_to_utf8

    ! Fester Vorschub einer Festschrift bei der Zeilenhöhe scale, in Einheiten: der Vorschub von M, sonst von 0, sonst
    ! von der Leertaste. Fehlt alles, gilt der halbe Vorschub der eingebauten Schrift (Zeichenbreite zu Höhe).
    pure function face_advance(face, scale) result(advance)
        type(type_face), intent(in) :: face
        real(c_float), intent(in) :: scale
        real(c_float) :: advance

        integer, parameter :: probes(3) = [77, 48, 32]
        integer :: i, at

        advance = GLYPH_ASPECT * scale
        do i = 1, size(probes)
            at = glyph_index(face, probes(i))
            if (at == 0) cycle
            advance = face%glyphs(at)%advance * scale
            return
        end do
    end function face_advance

    ! Breite der längsten Zeile von codes in dieser Schrift bei der Zeilenhöhe scale.
    pure function face_width(face, codes, scale) result(width)
        type(type_face), intent(in) :: face
        integer, intent(in) :: codes(:)
        real(c_float), intent(in) :: scale
        real(c_float) :: width

        real(c_float) :: run
        integer :: i, code, before, at

        width = 0.0_c_float
        run = 0.0_c_float
        before = -1
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) then
                run = 0.0_c_float
                before = -1
                cycle
            end if
            at = shown_index(face, codes(i))
            if (at == 0) cycle
            code = face%codes(at)
            if (before >= 0) run = run + kerning_of(face, before, code)
            run = run + face%glyphs(at)%advance
            width = max(width, run * scale)
            before = code
        end do
    end function face_width

    ! Maße des Textblocks der eingebauten Schrift (für die Drehung um 90°): Breite der längsten Zeile und Höhe
    ! aller Zeilen. Dieselben Zahlen wie emit_builtin in ui_shapes.f90.
    pure subroutine builtin_block(codes, scale, width, height)
        integer, intent(in) :: codes(:)
        real(c_float), intent(in) :: scale
        real(c_float), intent(out) :: width, height

        integer :: i, run, lines
        real(c_float) :: advance

        advance = GLYPH_ASPECT * scale
        width = 0.0_c_float
        run = 0
        lines = 1
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) then
                lines = lines + 1
                run = 0
            else
                run = run + 1
                width = max(width, real(run, c_float) * advance)
            end if
        end do
        height = real(lines, c_float) * scale
    end subroutine builtin_block

    ! Maße des Textblocks einer Schrift: Breite der längsten Zeile wie face_width, Höhe aus der Zeilenzahl und
    ! dem Zeilenabstand der Schrift.
    pure subroutine face_block(face, codes, scale, width, height)
        type(type_face), intent(in) :: face
        integer, intent(in) :: codes(:)
        real(c_float), intent(in) :: scale
        real(c_float), intent(out) :: width, height

        integer :: i, lines

        width = face_width(face, codes, scale)
        lines = 1
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) lines = lines + 1
        end do
        height = scale + real(lines - 1, c_float) * scale * face%line
    end subroutine face_block

    ! Bildet einen Punkt des ungedrehten Textblocks auf den gedrehten ab. lx, ly sind Abstände von der linken
    ! oberen Ecke des Blocks, px, py die Abstände von derselben Ecke nach der Drehung. Gegen den Uhrzeigersinn läuft
    ! die Zeile nach oben (px = ly, py = Blockbreite - lx), im Uhrzeigersinn nach unten (px = Blockhöhe - ly, py = lx).
    pure subroutine rotate_point(rotation, block_width, block_height, lx, ly, px, py)
        integer, intent(in) :: rotation
        real(c_float), intent(in) :: block_width, block_height, lx, ly
        real(c_float), intent(out) :: px, py

        select case (rotation)
        case (TEXT_ROTATE_CCW)
            px = ly
            py = block_width - lx
        case (TEXT_ROTATE_CW)
            px = block_height - ly
            py = lx
        case default
            px = lx
            py = ly
        end select
    end subroutine rotate_point

    ! Achsenparalleles Rechteck eines gedrehten Zeichens: lx, ly und lx + dx, ly + dy sind die Ecken im
    ! ungedrehten Block, x0, y0, x1, y1 das umschließende Rechteck nach der Drehung (Abstände von der Ecke des Blocks).
    pure subroutine rotated_rect(rotation, block_width, block_height, lx, ly, dx, dy, x0, y0, x1, y1)
        integer, intent(in) :: rotation
        real(c_float), intent(in) :: block_width, block_height, lx, ly, dx, dy
        real(c_float), intent(out) :: x0, y0, x1, y1

        select case (rotation)
        case (TEXT_ROTATE_CCW)
            x0 = ly
            y0 = block_width - lx - dx
            x1 = ly + dy
            y1 = block_width - lx
        case (TEXT_ROTATE_CW)
            x0 = block_height - ly - dy
            y0 = lx
            x1 = block_height - ly
            y1 = lx + dx
        case default
            x0 = lx
            y0 = ly
            x1 = lx + dx
            y1 = ly + dy
        end select
    end subroutine rotated_rect

    ! Stärke des Stem-Darkenings nach der Helligkeit der Textfarbe. Dunkle Tinte bekommt den vollen Versatz, helle ein
    ! Drittel. Grund ist die sRGB-Kennlinie: Dieselbe lineare Deckung erscheint hell auf dunklem Grund fast dreimal so
    ! kräftig wie dunkel auf hellem (Deckung 0,5 ergibt dort 0,74, hier 0,26 des Wegs zum Grund), dieselbe Aufweitung
    ! kauft auf dunklem Grund also viel mehr scheinbare Schwärze. Deshalb braucht helle Tinte nur etwa ein Drittel des
    ! Zusatzes, sonst laufen bei 10 und 11 Bildpunkten die Zähler zu. dose dosiert diesen Anteil im Thema: 1 ist das
    ! Drittel, 0,25 ein Viertel davon (ein Zwölftel), 0 schaltet das Darkening heller Tinte ab. Dunkle Tinte behält
    ! immer den vollen Versatz. ink sind lineare Farbwerte (die ersten drei; eine Deckkraft als vierter Wert stört
    ! nicht); die Kurve geht glatt (smoothstep) von Leuchtdichte 0,02 bis 0,30 von 1 auf den Anteil der hellen Tinte.
    pure function darken_strength(ink, dose) result(strength)
        real(c_float), intent(in) :: ink(:)
        real(c_float), intent(in), optional :: dose
        real(c_float) :: strength

        real(c_float), parameter :: DARK_LUMA = 0.02_c_float, LIGHT_LUMA = 0.30_c_float
        real(c_float), parameter :: LIGHT_SHARE = 1.0_c_float / 3.0_c_float
        real(c_float) :: share, luma, t

        share = LIGHT_SHARE
        if (present(dose)) share = LIGHT_SHARE * min(max(dose, 0.0_c_float), 1.0_c_float)
        ! Leuchtdichte nach Rec. 709, wie im Zeichenweg; Farben sind linear.
        luma = 0.2126_c_float * ink(1) + 0.7152_c_float * ink(2) + 0.0722_c_float * ink(3)
        t = min(max((luma - DARK_LUMA) / (LIGHT_LUMA - DARK_LUMA), 0.0_c_float), 1.0_c_float)
        t = t * t * (3.0_c_float - 2.0_c_float * t)
        strength = 1.0_c_float - (1.0_c_float - share) * t
    end function darken_strength

    ! Gewicht eines Texts in einer SDF-Schrift als Verschiebung der Schwelle in Texeln: weight in Geviert (positiv
    ! fetter, negativ dünner) mal Atlas-Bildpunkte je Geviert, geklemmt auf drei Viertel der Reichweite, damit die
    ! Rampe der Kante im Feld bleibt. Nicht endliche Werte gelten als 0.
    pure function sdf_weight_texels(face, weight) result(texels)
        type(type_face), intent(in) :: face
        real(c_float), intent(in) :: weight
        real(c_float) :: texels

        real(c_float) :: limit

        texels = 0.0_c_float
        if (.not. face%sdf) return
        if (.not. abs(weight) <= huge(weight)) return
        limit = 0.75_c_float * face%sdf_range
        texels = min(max(weight * face%sdf_em, -limit), limit)
    end function sdf_weight_texels

    ! Ein Effektmaß des Texts (Umrissbreite, Weichheit des Schattens, Reichweite des Leuchtens) in Zeilenhöhen, wie
    ! sie die Textgröße nennt, als Texel des Abstandsfelds: mal den Atlas-Bildpunkten je Zeilenhöhe (sdf_line).
    ! Nicht endliche Werte und Schriften ohne Feld ergeben 0; der Aufrufer klemmt auf die Reichweite.
    pure function sdf_length_texels(face, length) result(texels)
        type(type_face), intent(in) :: face
        real(c_float), intent(in) :: length
        real(c_float) :: texels

        texels = 0.0_c_float
        if (.not. face%sdf) return
        if (.not. abs(length) <= huge(length)) return
        texels = length * face%sdf_line
    end function sdf_length_texels

end module type_faces
