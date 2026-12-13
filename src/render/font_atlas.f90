! Macht aus einer TrueType-Schrift (truetype.f90) das, was text_overlay zum Zeichnen braucht: ein Bild mit den
! verlangten Zeichen nebeneinander (weiß, die Form in der Deckkraft) und je Zeichen, wo es darin liegt, wie groß es
! ist und wie weit die Schreibstelle danach vorrückt. Welche Zeichen, sagen Bereiche von Unicode-Nummern; die
! Vorgabe (DEFAULT_RANGES) reicht für die Sprachen Mittel- und Westeuropas. Reine Rechnung; die Textur legt der
! Aufrufer an.
module font_atlas
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: text_overlay, only: REPLACEMENT_CHARACTER, glyph_box, pair_key, type_face
    use :: truetype, only: font_file
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: bake_face

    ! Latin-1 und Latin Extended-A (Tschechisch, Polnisch, Ungarisch ...), allgemeine Satzzeichen (Gedankenstriche,
    ! Anführungszeichen, Auslassungspunkte, Promille), das Eurozeichen und das Ersatzzeichen für Fehlendes.
    integer, parameter, public :: DEFAULT_RANGES(2, 6) = reshape([32, 126, 160, 255, 256, 383, 8208, 8240, 8364, 8364, &
                                                                  REPLACEMENT_CHARACTER, REPLACEMENT_CHARACTER], [2, 6])
    ! Mehr Zeichen packt eine Schrift nicht; bei 256 Bildpunkten Zeilenhöhe ergibt das schon ein sehr großes Bild.
    integer, parameter, public :: MAX_FACE_CODES = 2048
    ! Freie Bildpunkte um jedes Zeichen: Beim Verkleinern und Weichzeichnen scheint sonst der Nachbar herein.
    integer, parameter :: PADDING = 2
    integer, parameter :: SPACE = 32, NO_BREAK_SPACE = 160, QUESTION_MARK = 63

contains

    ! Rechnet die Zeichen von font in den Bereichen ranges (je Spalte erstes und letztes Zeichen; Vorgabe
    ! DEFAULT_RANGES) so, dass eine Zeile (Höhe über plus Tiefe unter der Grundlinie) pixel_height Bildpunkte hoch
    ! ist, und packt sie zeilenweise in pixels (Kanal, Spalte, Zeile). Aufgenommen wird, was die Schrift hat; ohne
    ! Steuerzeichen. face bekommt die Maße in Zeilenhöhen; seine Textur bleibt leer.
    subroutine bake_face(font, pixel_height, pixels, face, ranges)
        type(font_file), intent(in) :: font
        integer, intent(in) :: pixel_height
        integer(c_int8_t), allocatable, intent(out) :: pixels(:, :, :)
        type(type_face), intent(out) :: face
        integer, intent(in), optional :: ranges(:, :)

        type :: picture
            real(c_float), allocatable :: coverage(:, :)
            integer :: left = 0, top = 0, x = 0, y = 0
        end type picture
        type(picture), allocatable :: pictures(:)
        integer, allocatable :: codes(:), glyphs(:), pairs_found(:)
        integer(int64), allocatable :: keys(:)
        real(c_float), allocatable :: shifts(:)
        real(c_float) :: scale, line, baseline
        integer :: count, i, j, width, height, area, pen_x, pen_y, row_height, w, h, shift, column, row, pair_count

        if (present(ranges)) then
            codes = wanted_codes(font, ranges)
        else
            codes = wanted_codes(font, DEFAULT_RANGES)
        end if
        count = size(codes)
        allocate (pictures(count), glyphs(count), face%glyphs(count))
        face%codes = codes
        line = real(max(pixel_height, 4), c_float)
        scale = line / real(font%ascent - font%descent, c_float)
        baseline = real(font%ascent, c_float) * scale
        face%line = real(font%ascent - font%descent + max(font%line_gap, 0), c_float) / real(font%ascent - font%descent, c_float)

        area = 0
        do i = 1, count
            glyphs(i) = font%glyph_of(codes(i))
            face%glyphs(i)%advance = real(font%advance_of(glyphs(i)), c_float) * scale / line
            if (codes(i) == SPACE .or. codes(i) == NO_BREAK_SPACE) cycle
            call font%render(glyphs(i), scale, pictures(i)%coverage, pictures(i)%left, pictures(i)%top)
            area = area + (size(pictures(i)%coverage, 1) + PADDING) * (size(pictures(i)%coverage, 2) + PADDING)
        end do
        ! Für Fehlendes: das Ersatzzeichen, wenn die Schrift es hat, sonst das Fragezeichen.
        do i = 1, count
            if (codes(i) == QUESTION_MARK .and. face%fallback == 0) face%fallback = i
            if (codes(i) == REPLACEMENT_CHARACTER) face%fallback = i
        end do

        ! Breite: die Zweierpotenz, mit der das Bild etwa quadratisch wird; dann Zeile um Zeile füllen. Ein Zeichen,
        ! das breiter ist als das Bild, macht es breiter.
        width = 64
        do while (width * width < area + area / 4)
            width = 2 * width
        end do
        do i = 1, count
            if (allocated(pictures(i)%coverage)) then
                do while (size(pictures(i)%coverage, 1) + 2 * PADDING > width)
                    width = 2 * width
                end do
            end if
        end do
        pen_x = PADDING
        pen_y = PADDING
        row_height = 0
        do i = 1, count
            if (.not. allocated(pictures(i)%coverage)) cycle
            w = size(pictures(i)%coverage, 1)
            h = size(pictures(i)%coverage, 2)
            if (w == 0) cycle
            if (pen_x + w + PADDING > width) then
                pen_x = PADDING
                pen_y = pen_y + row_height + PADDING
                row_height = 0
            end if
            pictures(i)%x = pen_x
            pictures(i)%y = pen_y
            pen_x = pen_x + w + PADDING
            row_height = max(row_height, h)
        end do
        height = pen_y + row_height + PADDING

        allocate (pixels(4, width, height))
        pixels(1:3, :, :) = -1_c_int8_t
        pixels(4, :, :) = 0_c_int8_t
        do i = 1, count
            if (.not. allocated(pictures(i)%coverage)) cycle
            w = size(pictures(i)%coverage, 1)
            h = size(pictures(i)%coverage, 2)
            if (w == 0) cycle
            associate (this => pictures(i))
                do row = 1, h
                    do column = 1, w
                        shift = nint(255.0_c_float * this%coverage(column, row))
                        pixels(4, this%x + column, this%y + row) = int(merge(shift - 256, shift, shift > 127), c_int8_t)
                    end do
                end do
                face%glyphs(i)%uv = [real(this%x, c_float) / real(width, c_float), real(this%y, c_float) / real(height, c_float), &
                                     real(this%x + w, c_float) / real(width, c_float), &
                                     real(this%y + h, c_float) / real(height, c_float)]
                face%glyphs(i)%offset = [real(this%left, c_float), baseline - real(this%top, c_float)] / line
                face%glyphs(i)%extent = real([w, h], c_float) / line
            end associate
        end do

        ! Unterschneidung nur für die Paare, für die die Schrift eine führt; in der Reihenfolge der Schleifen
        ! entsteht die Liste schon sortiert.
        allocate (keys(64), shifts(64), pairs_found(0))
        pair_count = 0
        do i = 1, count
            if (glyphs(i) == 0) cycle
            do j = 1, count
                if (glyphs(j) == 0) cycle
                shift = font%kerning(glyphs(i), glyphs(j))
                if (shift == 0) cycle
                if (pair_count == size(keys)) then
                    keys = [keys, keys]
                    shifts = [shifts, shifts]
                end if
                pair_count = pair_count + 1
                keys(pair_count) = pair_key(codes(i), codes(j))
                shifts(pair_count) = real(shift, c_float) * scale / line
            end do
        end do
        if (pair_count > 0) then
            face%kern_pairs = keys(:pair_count)
            face%kern_shifts = shifts(:pair_count)
        end if
    end subroutine bake_face

    ! Die Zeichen aus ranges, die font hat (Leerzeichen gelten immer), aufsteigend und jedes einmal, höchstens
    ! MAX_FACE_CODES. Steuerzeichen (unter 32 und 127 bis 159) bleiben draußen.
    function wanted_codes(font, ranges) result(codes)
        type(font_file), intent(in) :: font
        integer, intent(in) :: ranges(:, :)
        integer, allocatable :: codes(:)

        logical, allocatable :: taken(:)
        integer :: range, code, top, count

        top = 0
        do range = 1, size(ranges, 2)
            top = max(top, min(ranges(2, range), 1114111))
        end do
        allocate (taken(0:top))
        taken = .false.
        do range = 1, size(ranges, 2)
            do code = max(ranges(1, range), SPACE), min(ranges(2, range), top)
                if (code >= 127 .and. code < 160) cycle
                taken(code) = code == SPACE .or. code == NO_BREAK_SPACE .or. font%glyph_of(code) > 0
            end do
        end do
        call limit_miss("Schriftzeichen im Atlas", count_true(taken) - MAX_FACE_CODES, MAX_FACE_CODES)
        allocate (codes(min(count_true(taken), MAX_FACE_CODES)))
        count = 0
        do code = 0, top
            if (.not. taken(code)) cycle
            if (count == size(codes)) exit
            count = count + 1
            codes(count) = code
        end do
    end function wanted_codes

    pure function count_true(flags) result(n)
        logical, intent(in) :: flags(:)
        integer :: n

        n = count(flags)
    end function count_true

end module font_atlas
