! Textmaße und Wortumbruch für das Layout; dieselben Vorschübe und Unterschneidungen wie der Zeichenweg.
! Dazu die Abbildung vom Quelltext auf den ausgegebenen Text und daraus die Lage der Schreibmarke (caret_x)
! und die Byteposition zu einem Punkt (index_at), ohne Marke oder Markierung zu zeichnen.
module ui_text_layout
    use, intrinsic :: iso_c_binding, only: c_float
    use :: type_faces, only: type_face, utf8_to_codes, face_width, GLYPH_ASPECT
    use :: ui_layout_data, only: layout_text
    implicit none
    private
    public :: text_measure, text_fit, text_width, text_wrapped
    public :: text_caret_position, text_index_at, text_line_rects
contains
    real(c_float) function text_width(text, font, scale, faces) result(width)
        character( * ), intent(in) :: text
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale
        type(type_face), intent(in) :: faces(:)
        integer, allocatable :: codes(:)
        integer :: i, run
        codes = utf8_to_codes(text)
        if (font > 0 .and. font <= size(faces)) then
            width = face_width(faces(font), codes, scale)
        else
            width = 0
            run = 0
            do i = 1, size(codes)
                if (codes(i) == 10) then
                    run = 0
                else
                    run = run + 1
                    width = max(width, real(run, c_float) * scale * GLYPH_ASPECT)
                end if
            end do
        end if
    end function
    pure real(c_float) function line_height(font, scale, faces) result(height)
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale
        type(type_face), intent(in) :: faces(:)
        height = scale
        if (font > 0 .and. font <= size(faces)) height = scale * faces(font)%line
    end function
    pure logical function space(byte)
        character, intent(in) :: byte
        space = byte == ' ' .or. iachar(byte) == 9 .or. iachar(byte) == 13 .or. iachar(byte) == 10
    end function
    subroutine text_measure(cache, font, scale, faces)
        type(layout_text), intent(inout) :: cache
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale
        type(type_face), intent(in) :: faces(:)
        integer :: i, first, lines
        if (.not. cache%dirty) return
        if (.not. allocated(cache%source)) cache%source = ''
        cache%intrinsic(1) = text_width(cache%source, font, scale, faces)
        cache%minimum = 0
        lines = 1
        first = 0
        do i = 1, len(cache%source) + 1
            if (i <= len(cache%source)) then
                if (iachar(cache%source(i:i)) == 10) lines = lines + 1
                if (.not. space(cache%source(i:i))) then
                    if (first == 0) first = i
                    cycle
                end if
            end if
            if (first > 0) cache%minimum = max(cache%minimum, text_width(cache%source(first:i - 1), font, scale, faces))
            first = 0
        end do
        cache%intrinsic(2) = scale + real(lines - 1, c_float) * line_height(font, scale, faces)
        cache%width = -1
        cache%dirty = .false.
    end subroutine

    ! Bricht den Text für die Breite um und legt die Abbildung map an: map(k) ist die Byteposition im Quelltext zur
    ! Grenze k im ausgegebenen Text. Gefaltete Leerzeichen und eingefügte Zeilenwechsel bilden mehrere Quellbytes auf
    ! eine Grenze ab; so findet die Schreibmarke hinter jedem Umbruch wieder ihre Stelle. Leerzeichen am Anfang einer
    ! Quellzeile (Einrückung nach einem ausdrücklichen Zeilenwechsel) bleiben stehen; an einem weichen Umbruch
    ! entfallen sie.
    subroutine text_fit(cache, font, scale, faces, width, wrap, height)
        type(layout_text), intent(inout) :: cache
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale, width
        type(type_face), intent(in) :: faces(:)
        logical, intent(in) :: wrap
        real(c_float), intent(out) :: height
        character(:), allocatable :: output, line, word, candidate
        integer, allocatable :: out_map(:), line_src(:)
        integer :: i, j, first, lines, n, line_len, row_start
        logical :: row_first, line_has_word
        call text_measure(cache, font, scale, faces)
        if (cache%width /= width .or. .not. allocated(cache%shown)) then
            n = len(cache%source)
            if (.not. wrap) then
                cache%shown = cache%source
                allocate (out_map(0:n))
                do i = 0, n
                    out_map(i) = i
                end do
                if (allocated(cache%map)) deallocate (cache%map)
                allocate (cache%map(0:n))
                cache%map = out_map
            else
                ! Wortgrenzen bleiben Bytepositionen: UTF-8-Folgebytes sind keine ASCII-Leerzeichen.
                allocate (character(n) :: output)
                output(:) = ' '
                allocate (out_map(0:n), line_src(n))
                out_map = 0
                line = ''
                line_len = 0
                first = 0
                lines = 0
                row_start = 1
                row_first = .true.
                line_has_word = .false.
                do i = 1, n + 1
                    if (i <= n) then
                        if (.not. space(cache%source(i:i))) then
                            if (first == 0) first = i
                            cycle
                        end if
                    end if
                    if (first > 0) then
                        word = cache%source(first:i - 1)
                        ! Leerzeichen am Anfang einer Quellzeile sind Einrückung: Sie bleiben nach einem
                        ! ausdrücklichen Zeilenwechsel stehen. An einem weichen Umbruch entfallen sie.
                        if (row_first .and. line_len == 0 .and. first > row_start) then
                            line = cache%source(row_start:first - 1)
                            line_len = len(line)
                            do j = 1, line_len
                                line_src(j) = row_start + j - 2
                            end do
                        end if
                        candidate = word
                        if (line_len > 0) then
                            if (line_has_word) then
                                candidate = line // ' ' // word
                            else
                                candidate = line // word
                            end if
                        end if
                        if (line_has_word .and. text_width(candidate, font, scale, faces) > width + 1e-6_c_float) then
                            ! Zeile ausgeben, dann ein eingefügter Zeilenwechsel. Die Grenze dahinter ist der Anfang
                            ! des nächsten Worts; die Leerzeichen dazwischen fallen im Bild weg.
                            do j = 1, line_len
                                output(lines + j:lines + j) = line(j:j)
                                out_map(lines + j) = line_src(j) + 1
                            end do
                            lines = lines + line_len + 1
                            output(lines:lines) = new_line('a')
                            out_map(lines) = first - 1
                            line = word
                            line_len = len(word)
                            do j = 1, line_len
                                line_src(j) = first - 1 + j - 1
                            end do
                            line_has_word = .true.
                        else
                            if (line_len > 0) then
                                if (line_has_word) then
                                    ! Ein gefaltetes Leerzeichen steht für die Lücke bis zum nächsten Wort: Die
                                    ! Grenze dahinter ist dessen Anfang.
                                    line = candidate
                                    line_src(line_len + 1) = max(line_src(line_len) + 1, first - 2)
                                    line_len = line_len + 1
                                else
                                    ! Einrückung und erstes Wort stehen ohne zusätzliches Leerzeichen nebeneinander.
                                    line = candidate
                                end if
                            else
                                line = word
                            end if
                            do j = 1, len(word)
                                line_src(line_len + j) = first - 1 + j - 1
                            end do
                            line_len = line_len + len(word)
                            line_has_word = .true.
                        end if
                        first = 0
                        row_first = .false.
                    end if
                    if (i <= n) then
                        if (iachar(cache%source(i:i)) /= 10) cycle
                    end if
                    ! Eine Quellzeile aus lauter Leerzeichen bleibt als eingerückte Leerzeile stehen.
                    if (line_len == 0 .and. row_first .and. i > row_start) then
                        line = cache%source(row_start:i - 1)
                        line_len = len(line)
                        do j = 1, line_len
                            line_src(j) = row_start + j - 2
                        end do
                    end if
                    do j = 1, line_len
                        output(lines + j:lines + j) = line(j:j)
                        out_map(lines + j) = line_src(j) + 1
                    end do
                    if (i <= n) then
                        ! Ausdrücklicher Zeilenwechsel: Grenze davor ist die Stelle des Zeichens, dahinter die
                        ! Stelle nach ihm.
                        out_map(lines + line_len) = i - 1
                        lines = lines + line_len + 1
                        output(lines:lines) = new_line('a')
                        out_map(lines) = i
                    else
                        lines = lines + line_len
                    end if
                    line = ''
                    line_len = 0
                    line_has_word = .false.
                    row_start = i + 1
                    row_first = .true.
                end do
                ! Das Ende des Texts bleibt erreichbar, auch wenn Leerzeichen am Ende weggefallen sind.
                out_map(lines) = n
                cache%shown = output(:lines)
                if (allocated(cache%map)) deallocate (cache%map)
                allocate (cache%map(0:lines))
                cache%map = out_map(:lines)
            end if
            cache%width = width
        end if
        lines = 0
        do i = 1, len(cache%shown)
            if (iachar(cache%shown(i:i)) == 10) lines = lines + 1
        end do
        height = scale + real(lines, c_float) * line_height(font, scale, faces)
    end subroutine

    ! Der Text mit den Umbrüchen, die das native Layout bei wrap macht: derselbe Lauf von text_fit (Leerraum faltet
    ! sich zwischen Wörtern, ausdrückliche Zeilenwechsel und ihre Einrückung bleiben, zu lange Wörter werden nicht
    ! geteilt, UTF-8 nie an Bytes). ui.wrap zerlegt die Zeilenwechsel in seine Liste; die Prüfung ui_umbruch vergleicht
    ! die gezeichneten Zeilen beider Wege.
    subroutine text_wrapped(source, font, scale, faces, width, shown)
        character(len=*), intent(in) :: source
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale, width
        type(type_face), intent(in) :: faces(:)
        character(len=:), allocatable, intent(out) :: shown
        type(layout_text) :: cache
        real(c_float) :: height

        cache%source = source
        cache%dirty = .true.
        call text_fit(cache, font, scale, faces, max(width, 0.0_c_float), .true., height)
        shown = cache%shown
    end subroutine text_wrapped

    pure logical function continuation(byte)
        integer, intent(in) :: byte
        continuation = byte >= 128 .and. byte < 192
    end function

    ! Ob die Byteposition mitten in einem UTF-8-Zeichen liegt (das nächste Byte ist ein Folgebyte).
    pure logical function inside_character(text, offset) result(inside)
        character(len=*), intent(in) :: text
        integer, intent(in) :: offset
        inside = .false.
        if (offset <= 0 .or. offset >= len(text)) return
        inside = continuation(iachar(text(offset + 1:offset + 1)))
    end function

    ! Die Byteposition der Schreibmarke auf eine Zeichengrenze ziehen (nie in eine UTF-8-Folge hinein).
    pure integer function snap_offset(text, offset) result(inside)
        character(len=*), intent(in) :: text
        integer, intent(in) :: offset
        inside = max(0, min(offset, len(text)))
        do while (inside > 0 .and. inside < len(text))
            if (.not. continuation(iachar(text(inside + 1:inside + 1)))) exit
            inside = inside - 1
        end do
    end function

    ! Grenze k im ausgegebenen Text zur Byteposition offset: die größte Grenze, deren Quellposition nicht dahinter
    ! liegt; 0, wenn keine.
    pure integer function shown_boundary(cache, offset) result(k)
        type(layout_text), intent(in) :: cache
        integer, intent(in) :: offset
        integer :: j
        k = 0
        if (.not. allocated(cache%map)) return
        do j = 0, size(cache%map) - 1
            if (cache%map(j) <= offset) then
                k = j
            else
                exit
            end if
        end do
    end function

    ! Lage der Zeile, in der Grenze k liegt: erste Grenze der Zeile (ab 0) und Nummer der Zeile (ab 0).
    pure subroutine line_of(cache, k, first, number)
        type(layout_text), intent(in) :: cache
        integer, intent(in) :: k
        integer, intent(out) :: first, number
        integer :: j
        first = 0
        number = 0
        if (.not. allocated(cache%shown)) return
        do j = 1, min(k, len(cache%shown))
            if (iachar(cache%shown(j:j)) == 10) then
                number = number + 1
                first = j
            end if
        end do
    end subroutine

    ! Breite des ausgegebenen Texts von Grenze first bis Grenze last (beide auf derselben Zeile).
    real(c_float) function line_width(cache, font, scale, faces, first, last) result(width)
        type(layout_text), intent(in) :: cache
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale
        type(type_face), intent(in) :: faces(:)
        integer, intent(in) :: first, last
        width = 0
        if (last <= first) return
        width = text_width(cache%shown(first + 1:last), font, scale, faces)
    end function

    ! Lage der Schreibmarke an der Byteposition index: x ab dem linken Rand des Texts, Oberkante der Zeile (top) und
    ! deren Höhe, in Einheiten der Zeichenfläche. Umbruch und gefaltete Leerzeichen kommen aus der Abbildung von
    ! text_fit; die Position wird auf eine Zeichengrenze gezogen.
    subroutine text_caret_position(cache, font, scale, faces, width, wrap, index, x, top, height)
        type(layout_text), intent(inout) :: cache
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale, width
        type(type_face), intent(in) :: faces(:)
        logical, intent(in) :: wrap
        integer, intent(in) :: index
        real(c_float), intent(out) :: x, top, height
        real(c_float) :: fitted
        integer :: k, first, number
        call text_fit(cache, font, scale, faces, width, wrap, fitted)
        k = shown_boundary(cache, snap_offset(cache%source, index))
        call line_of(cache, k, first, number)
        x = line_width(cache, font, scale, faces, first, k)
        height = line_height(font, scale, faces)
        top = real(number, c_float) * height
    end subroutine

    ! Byteposition, deren Schreibmarke dem Punkt (x ab Textanfang, y ab Textoberkante) am nächsten liegt. y wählt die
    ! Zeile, x die Grenze darin; Gleichstand nimmt die frühere Grenze.
    integer function text_index_at(cache, font, scale, faces, width, wrap, point_x, point_y) result(index)
        type(layout_text), intent(inout) :: cache
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale, width, point_x, point_y
        type(type_face), intent(in) :: faces(:)
        logical, intent(in) :: wrap
        real(c_float) :: fitted, height, w, best
        integer :: k, first, number, last, line, j
        call text_fit(cache, font, scale, faces, width, wrap, fitted)
        height = line_height(font, scale, faces)
        line = 0
        if (height > 0) line = max(0, int(floor(point_y / height)))
        call line_of(cache, len(cache%shown), first, number)
        if (line > number) line = number
        first = 0
        number = 0
        last = len(cache%shown)
        do j = 1, len(cache%shown)
            if (iachar(cache%shown(j:j)) == 10) then
                if (number == line) then
                    last = j - 1
                    exit
                end if
                number = number + 1
                first = j
            end if
        end do
        k = first
        best = abs(line_width(cache, font, scale, faces, first, first) - point_x)
        do j = first + 1, last
            ! Grenzen mitten in einem UTF-8-Zeichen sind keine Stellen der Schreibmarke.
            if (inside_character(cache%source, cache%map(j))) cycle
            w = abs(line_width(cache, font, scale, faces, first, j) - point_x)
            if (w < best) then
                best = w
                k = j
            end if
        end do
        index = snap_offset(cache%source, cache%map(k))
    end function

    ! Rechtecke einer Auswahl von Byteposition first bis last, je Zeile eines: x, y, Breite, Höhe ab dem linken oberen
    ! Rand des Texts. Höchstens size(rects, 2) Rechtecke; mehr Zeilen fallen weg.
    subroutine text_line_rects(cache, font, scale, faces, width, wrap, first, last, rects, count)
        type(layout_text), intent(inout) :: cache
        integer, intent(in) :: font
        real(c_float), intent(in) :: scale, width
        type(type_face), intent(in) :: faces(:)
        logical, intent(in) :: wrap
        integer, intent(in) :: first, last
        real(c_float), intent(inout) :: rects(:, :)
        integer, intent(out) :: count
        real(c_float) :: fitted, height, x1, x2
        integer :: low, high, k0, k1, line, j, start, finish
        count = 0
        call text_fit(cache, font, scale, faces, width, wrap, fitted)
        height = line_height(font, scale, faces)
        low = snap_offset(cache%source, min(first, last))
        high = snap_offset(cache%source, max(first, last))
        if (high <= low) return
        k0 = shown_boundary(cache, low)
        k1 = shown_boundary(cache, high)
        if (k1 <= k0) return
        start = 0
        line = 0
        do while (start < k1)
            finish = start
            do j = start + 1, len(cache%shown)
                if (iachar(cache%shown(j:j)) == 10) exit
                finish = j
            end do
            if (finish < start) finish = start
            if (finish > k1) finish = k1
            if (finish > start) then
                x1 = line_width(cache, font, scale, faces, start, max(start, min(k0, finish)))
                x2 = line_width(cache, font, scale, faces, start, max(start, min(k1, finish)))
                if (x2 > x1 .and. count < size(rects, 2)) then
                    count = count + 1
                    rects(1, count) = x1
                    rects(2, count) = real(line, c_float) * height
                    rects(3, count) = x2 - x1
                    rects(4, count) = height
                end if
            end if
            if (finish >= len(cache%shown)) exit
            start = finish + 1
            line = line + 1
        end do
    end subroutine
end module ui_text_layout
