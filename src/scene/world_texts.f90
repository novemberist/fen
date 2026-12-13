! Text in der 3D-Welt: Rechenkerne ohne Grafik. Ein Text wird einmal je Änderung in Zeichen gesetzt
! (layout_world_glyphs: Rechtecke in Zeilenhöhen, y nach oben, und ihr Ausschnitt der SDF-Seite), je Bild bekommt er
! seinen Ort und zwei Achsen in der Welt (orient_world_text). Der Vertex-Shader (shaders/world_text.vert) setzt beides
! zusammen: Ecke = Ort + rechts · x + oben · y, die Achsen tragen schon die Größe in Metern je Zeile.
module world_texts
    use, intrinsic :: iso_c_binding, only: c_float
    use :: type_faces, only: type_face, shown_index, kerning_of, LINE_FEED
    implicit none
    private

    public :: layout_world_glyphs, orient_world_text, turn_axes

    ! Zahlen je Zeichen im Speicher-Buffer: Rechteck (links, unten, rechts, oben) in Zeilenhöhen und Ausschnitt der
    ! Seite (links, oben, rechts, unten) wie glyph_box%uv.
    integer, parameter, public :: WORLD_GLYPH_FLOATS = 8
    ! Arten: fest im Raum (Schild), zur Kamera gedreht (wie Partikel: parallel zum Bild, aufrecht auch bei geneigter
    ! Kamera), aufrecht (nur um die Hochachse zur Kamera gedreht), in fester Bildgröße (parallel zu den
    ! Kanten des Bilds, die Größe in Bildpunkten je Zeile; der Vertex-Shader rechnet die Ecken im Bildraum).
    integer, parameter, public :: WORLD_TEXT_FIXED = 0, WORLD_TEXT_FACE = 1, WORLD_TEXT_UPRIGHT = 2, &
        WORLD_TEXT_SCREEN = 3

contains

    ! Setzt codes in der Schrift face. anchor (je 0 bis 1) legt fest, welcher Punkt des Textblocks am Ort des Texts
    ! liegt: x 0 links, 0,5 Mitte, 1 rechts (jede Zeile für sich nach ihrer Breite ausgerichtet), y 0 Oberkante der
    ! ersten Zeile, 1 Unterkante der letzten. Die Höhe einer Zeile ist 1 (ascent bis descent), der Abstand der Zeilen
    ! face%line. glyphs(:, k) bekommt Rechteck und Ausschnitt des k-ten gezeichneten Zeichens; Zeichen ohne Bild
    ! (Leerzeichen) rücken nur vor. Passen nicht alle in glyphs, zählt count nur die geschriebenen und cut ist wahr.
    ! width, height: Breite der längsten Zeile und Höhe des Blocks in Zeilenhöhen.
    pure subroutine layout_world_glyphs(face, codes, anchor, glyphs, count, width, height, cut)
        type(type_face), intent(in) :: face
        integer, intent(in) :: codes(:)
        real(c_float), intent(in) :: anchor(2)
        real(c_float), intent(inout) :: glyphs(:, :)
        integer, intent(out) :: count
        real(c_float), intent(out) :: width, height
        logical, intent(out) :: cut

        real(c_float), allocatable :: line_width(:)
        real(c_float) :: pen, run, top, left, base
        integer :: i, at, code, before, line, lines

        count = 0
        cut = .false.
        lines = 1
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) lines = lines + 1
        end do
        allocate (line_width(lines))
        ! Erster Durchgang: Breite jeder Zeile (wie face_width, je Zeile getrennt).
        line_width = 0.0_c_float
        line = 1
        run = 0.0_c_float
        before = -1
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) then
                line = line + 1
                run = 0.0_c_float
                before = -1
                cycle
            end if
            at = shown_index(face, codes(i))
            if (at == 0) cycle
            code = face%codes(at)
            if (before >= 0) run = run + kerning_of(face, before, code)
            run = run + face%glyphs(at)%advance
            line_width(line) = max(line_width(line), run)
            before = code
        end do
        width = maxval(line_width)
        height = real(lines - 1, c_float) * face%line + 1.0_c_float
        top = anchor(2) * height
        ! Zweiter Durchgang: die Zeichen. glyph_box%offset zählt ab Oberkante der Zeile nach unten.
        line = 1
        pen = -anchor(1) * line_width(1)
        base = top
        before = -1
        do i = 1, size(codes)
            if (codes(i) == LINE_FEED) then
                line = line + 1
                pen = -anchor(1) * line_width(line)
                base = top - real(line - 1, c_float) * face%line
                before = -1
                cycle
            end if
            at = shown_index(face, codes(i))
            if (at == 0) cycle
            code = face%codes(at)
            if (before >= 0) pen = pen + kerning_of(face, before, code)
            associate (glyph => face%glyphs(at))
                if (glyph%extent(1) > 0.0_c_float .and. glyph%extent(2) > 0.0_c_float) then
                    if (count >= size(glyphs, 2)) then
                        cut = .true.
                        return
                    end if
                    count = count + 1
                    left = pen + glyph%offset(1)
                    glyphs(1:4, count) = [left, base - glyph%offset(2) - glyph%extent(2), left + glyph%extent(1), &
                                          base - glyph%offset(2)]
                    glyphs(5:8, count) = glyph%uv
                end if
                pen = pen + glyph%advance
            end associate
            before = code
        end do
    end subroutine layout_world_glyphs

    ! Drehung aus drei Winkeln im Bogenmaß wie bei Entities (erst z, dann x, dann y; entities%matrices_kernel):
    ! die ersten beiden Spalten, also wohin x und y des Texts zeigen. Die Vorderseite des Texts ist +z.
    pure subroutine turn_axes(turn, right, up)
        real(c_float), intent(in) :: turn(3)
        real(c_float), intent(out) :: right(3), up(3)

        real(c_float) :: cx, sx, cy, sy, cz, sz

        cx = cos(turn(1)); sx = sin(turn(1))
        cy = cos(turn(2)); sy = sin(turn(2))
        cz = cos(turn(3)); sz = sin(turn(3))
        right = [cy * cz + sy * sx * sz, cx * sz, -sy * cz + cy * sx * sz]
        up = [-cy * sz + sy * sx * cz, cx * cz, sy * sz + cy * sx * cz]
    end subroutine turn_axes

    ! Ort und Achsen eines Texts in der Welt für dieses Bild. place ist der Ort (ohne Träger in der Welt, mit Träger
    ! im Raum der Entity, deren gemischte Matrix carrier ist: Der Ort folgt Lage, Drehung und Größe der Entity), turn
    ! die eigene Drehung (nur WORLD_TEXT_FIXED; mit Träger nach dessen Drehung, ohne seine Größe). eye und forward:
    ! Ort und Blickrichtung (Länge 1) der Kamera. size: Meter je Zeilenhöhe; right und up kommen damit malgenommen
    ! zurück. Zur Kamera gedrehte Texte stehen wie Partikel parallel zum Bild und aufrecht (rechts waagerecht);
    ! aufrechte drehen nur um die Hochachse und zeigen zur Kamera. Genau von oben gesehen hat ein aufrechter Text
    ! keine Seite: Er nimmt dann die Rechte des Bilds. In fester Bildgröße (WORLD_TEXT_SCREEN) ist size die Höhe einer
    ! Zeile in Bildpunkten, und right, up sind (size, 0, 0) und (0, size, 0) in Bildpunkten des Bilds.
    pure subroutine orient_world_text(mode, place, turn, carried, carrier, eye, forward, size, origin, right, up)
        integer, intent(in) :: mode
        real(c_float), intent(in) :: place(3), turn(3), carrier(4, 4), eye(3), forward(3), size
        logical, intent(in) :: carried
        real(c_float), intent(out) :: origin(3), right(3), up(3)

        real(c_float) :: toward(3), length, axes(3, 3), own_right(3), own_up(3), view_right(3)
        integer :: k

        if (carried) then
            origin = matmul(carrier(1:3, 1:3), place) + carrier(1:3, 4)
        else
            origin = place
        end if
        ! Rechte des Bilds wie im Renderer (Partikel): waagerecht, senkrecht zum Blick.
        view_right = [-forward(3), 0.0_c_float, forward(1)]
        length = norm2(view_right)
        if (length < 1.0e-6_c_float) then
            view_right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
        else
            view_right = view_right / length
        end if
        select case (mode)
        case (WORLD_TEXT_SCREEN)
            right = [1.0_c_float, 0.0_c_float, 0.0_c_float]
            up = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        case (WORLD_TEXT_FACE)
            right = view_right
            up = [right(2) * forward(3) - right(3) * forward(2), right(3) * forward(1) - right(1) * forward(3), &
                  right(1) * forward(2) - right(2) * forward(1)]
        case (WORLD_TEXT_UPRIGHT)
            toward = eye - origin
            toward(2) = 0.0_c_float
            length = norm2(toward)
            if (length < 1.0e-6_c_float) then
                right = view_right
            else
                ! Rechts von der Kamera aus gesehen: die Vorderseite (+z) zeigt zu ihr.
                right = [toward(3), 0.0_c_float, -toward(1)] / length
            end if
            up = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        case default
            call turn_axes(turn, own_right, own_up)
            if (carried) then
                do k = 1, 3
                    axes(:, k) = carrier(1:3, k)
                    length = norm2(axes(:, k))
                    if (length > 1.0e-12_c_float) axes(:, k) = axes(:, k) / length
                end do
                right = matmul(axes, own_right)
                up = matmul(axes, own_up)
            else
                right = own_right
                up = own_up
            end if
        end select
        right = right * size
        up = up * size
    end subroutine orient_world_text

end module world_texts
