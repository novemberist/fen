! Eine Schrift als Abstandsfeld auf einer Atlasseite, Zeichen auf Abruf. Wie die Seiten je Pixelgröße (font_size.f90)
! entsteht ein Zeichen beim ersten Gebrauch und kommt in Regale einer festen Seite; statt der Deckung trägt die Seite
! je Texel das Byte des Abstandsfelds (sdf_glyphs.f90), ein Kanal, frei gebliebene Stellen 0 (ganz außen).
!
! Vorgabe: 64 Atlas-Bildpunkte je Geviert, Reichweite 6 Texel, Seite 2048 × 2048 (4 MiB), je Schrift wählbar (24 bis 128
! je Geviert, Reichweite 2 bis 16). Die Maße stehen wie bei der Seite je Pixelgröße in Zeilenhöhen (Vorschub,
! Unterschneidung aus kern, Versätze, Ausdehnung samt der R + 1 Texel Luft), sie wachsen also linear mit der Größe.
!
! Reine Rechnung ohne GPU: Textur, Hochladen und Shader liegen beim Aufrufer (text_overlay.f90). Kommen mit einem Text
! mindestens SDF_PARALLEL_GLYPHS neue Zeichen dazu, rechnen mehrere Threads ihre Felder nebeneinander; eingetragen wird
! danach der Reihe nach, die Seite ist also dieselbe wie mit einem Thread.
module sdf_pages
    use, intrinsic :: iso_c_binding, only: c_float, c_int8_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: type_faces, only: type_face, glyph_box, pair_key, utf8_to_codes, LINE_FEED, QUESTION_MARK, &
                             REPLACEMENT_CHARACTER
    use :: truetype, only: font_file
    use :: sdf_glyphs, only: sdf_field, glyph_sdf
    use :: font_size, only: insert_glyph, lookup, sort_pairs, fallback_code
    use :: parallel, only: thread_count
    use :: runtime_limits, only: limit_miss
    implicit none
    private

    public :: sdf_page, sdf_page_load, sdf_page_ensure, sdf_page_take_dirty

    integer, parameter, public :: SDF_DEFAULT_EM = 64, SDF_DEFAULT_RANGE = 6, SDF_PAGE_SIDE = 2048
    integer, parameter, public :: SDF_MIN_EM = 24, SDF_MAX_EM = 128, SDF_MIN_RANGE = 2, SDF_MAX_RANGE = 16
    ! Ab so vielen neuen Zeichen eines Texts rechnen mehrere Threads (gemessen).
    integer, parameter, public :: SDF_PARALLEL_GLYPHS = 8
    ! Ein Texel Abstand zwischen zwei Feldern und zum Rand der Seite. Die Felder haben selbst R + 1 Texel Luft, ihre
    ! äußersten Texel sind 0 wie die freie Seite; der Abstand hält nur die Regale sauber getrennt.
    integer, parameter :: GUTTER = 1
    integer, parameter :: SPACE = 32, NO_BREAK_SPACE = 160

    type :: sdf_page
        type(font_file) :: source
        type(type_face) :: face
        integer :: em_pixels = SDF_DEFAULT_EM, range = SDF_DEFAULT_RANGE, side = SDF_PAGE_SIDE
        integer(c_int8_t), allocatable :: pixels(:, :)   ! (Spalte, Zeile), oberste Zeile zuerst
        integer(int64), allocatable :: pair_keys(:)
        real(c_float), allocatable :: pair_shifts(:)
        integer :: pair_count = 0
        logical :: pairs_pending = .false.
        integer :: shelf_x = GUTTER, shelf_y = GUTTER, shelf_high = 0
        ! Seit dem letzten Abholen neu geschriebenes Rechteck (0-basiert, halboffen); y1 <= y0 heißt: nichts.
        integer :: dirty_x0 = SDF_PAGE_SIDE, dirty_y0 = SDF_PAGE_SIDE, dirty_x1 = 0, dirty_y1 = 0
        logical :: full = .false.
        integer :: glyphs_added = 0
        ! Geraden vor und nach dem Vereinigen über alle Zeichen der Seite (für Kosten und Prüfungen).
        integer(int64) :: segments = 0, kept = 0, texels = 0
    end type sdf_page

contains

    ! Lädt die Schrift path und legt die leere Seite an. em_pixels, range und side (Kantenlänge der Seite, Vorgabe
    ! 2048; kleiner nur für Prüfungen) sind wählbar; außerhalb der Grenzen nennt error den Grund.
    subroutine sdf_page_load(self, path, error, em_pixels, range, side)
        type(sdf_page), intent(inout) :: self
        character(len=*), intent(in) :: path
        character(len=:), allocatable, intent(out) :: error
        integer, intent(in), optional :: em_pixels, range, side

        error = ""
        self%em_pixels = SDF_DEFAULT_EM
        if (present(em_pixels)) self%em_pixels = em_pixels
        self%range = SDF_DEFAULT_RANGE
        if (present(range)) self%range = range
        self%side = SDF_PAGE_SIDE
        if (present(side)) self%side = side
        if (self%em_pixels < SDF_MIN_EM .or. self%em_pixels > SDF_MAX_EM) then
            error = "SDF-Schrift: 24 bis 128 Bildpunkte je Geviert"
            return
        end if
        if (self%range < SDF_MIN_RANGE .or. self%range > SDF_MAX_RANGE) then
            error = "SDF-Schrift: Reichweite 2 bis 16 Texel"
            return
        end if
        if (self%side < 64 .or. self%side > SDF_PAGE_SIDE) then
            error = "SDF-Schrift: Seite 64 bis 2048 Texel"
            return
        end if
        call self%source%load(path, error)
        if (.not. self%source%ready) return
        if (self%source%ascent - self%source%descent <= 0) then
            error = "SDF-Schrift: Höhe der Zeile nicht positiv"
            return
        end if
        if (allocated(self%face%codes)) deallocate (self%face%codes)
        if (allocated(self%face%glyphs)) deallocate (self%face%glyphs)
        if (allocated(self%face%kern_pairs)) deallocate (self%face%kern_pairs)
        if (allocated(self%face%kern_shifts)) deallocate (self%face%kern_shifts)
        if (allocated(self%pair_keys)) deallocate (self%pair_keys)
        if (allocated(self%pair_shifts)) deallocate (self%pair_shifts)
        if (allocated(self%pixels)) deallocate (self%pixels)
        self%face%line = real(self%source%ascent - self%source%descent + max(self%source%line_gap, 0), c_float) / &
                         real(self%source%ascent - self%source%descent, c_float)
        self%face%fallback = 0
        allocate (self%face%codes(0), self%face%glyphs(0))
        allocate (self%pixels(self%side, self%side))
        self%pixels = 0_c_int8_t
        self%pair_count = 0
        self%pairs_pending = .false.
        self%shelf_x = GUTTER
        self%shelf_y = GUTTER
        self%shelf_high = 0
        self%dirty_x0 = self%side
        self%dirty_y0 = self%side
        self%dirty_x1 = 0
        self%dirty_y1 = 0
        self%full = .false.
        self%glyphs_added = 0
        self%segments = 0
        self%kept = 0
        self%texels = 0
    end subroutine sdf_page_load

    ! Holt die Zeichen von text in die Seite, soweit sie fehlen; changed sagt, ob die Seite sich geändert hat
    ! (Bereich über sdf_page_take_dirty). Fehlende Zeichen der Schrift stehen als Ersatzzeichen, sonst Fragezeichen.
    subroutine sdf_page_ensure(self, text, changed)
        type(sdf_page), intent(inout) :: self
        character(len=*), intent(in) :: text
        logical, intent(out) :: changed

        integer, allocatable :: codes(:), wanted(:), glyphs(:)
        type(sdf_field), allocatable :: fields(:)
        integer :: i, code, count, k, threads

        changed = .false.
        if (.not. self%source%ready .or. .not. allocated(self%pixels)) return
        codes = utf8_to_codes(text)
        allocate (wanted(size(codes)), glyphs(size(codes)))
        count = 0
        do i = 1, size(codes)
            code = codes(i)
            if (code == LINE_FEED) cycle
            if (code < SPACE .or. (code >= 127 .and. code < 160)) cycle
            if (code /= SPACE .and. code /= NO_BREAK_SPACE) then
                if (self%source%glyph_of(code) == 0) code = fallback_code(self%source)
            end if
            if (code == 0) cycle
            if (lookup(self%face, code) > 0) cycle
            if (any(wanted(:count) == code)) cycle
            count = count + 1
            wanted(count) = code
            glyphs(count) = self%source%glyph_of(code)
        end do
        if (count == 0) return

        ! Die Felder entstehen unabhängig voneinander; nur das Eintragen in die Seite geht der Reihe nach.
        allocate (fields(count))
        threads = 1
        if (count >= SDF_PARALLEL_GLYPHS) threads = max(1, min(thread_count(), count / 2))
        !$omp parallel do schedule(dynamic) num_threads(threads) if (threads > 1)
        do k = 1, count
            if (wanted(k) /= SPACE .and. wanted(k) /= NO_BREAK_SPACE .and. glyphs(k) > 0) &
                call glyph_sdf(self%source, glyphs(k), self%em_pixels, self%range, fields(k))
        end do
        !$omp end parallel do
        do k = 1, count
            call store_glyph(self, wanted(k), glyphs(k), fields(k))
        end do
        if (self%pairs_pending) call publish_pairs(self)
        changed = self%dirty_y1 > self%dirty_y0
    end subroutine sdf_page_ensure

    ! Meldet das seit dem letzten Aufruf geschriebene Rechteck (0-basiert, halboffen); ohne Änderung y1 <= y0.
    subroutine sdf_page_take_dirty(self, x0, y0, x1, y1)
        type(sdf_page), intent(inout) :: self
        integer, intent(out) :: x0, y0, x1, y1

        x0 = self%dirty_x0
        y0 = self%dirty_y0
        x1 = self%dirty_x1
        y1 = self%dirty_y1
        self%dirty_x0 = self%side
        self%dirty_y0 = self%side
        self%dirty_x1 = 0
        self%dirty_y1 = 0
    end subroutine sdf_page_take_dirty

    ! Legt das Feld eines Zeichens in ein Regal der Seite und trägt das Zeichen samt Unterschneidung ein.
    subroutine store_glyph(self, code, glyph, field)
        type(sdf_page), intent(inout) :: self
        integer, intent(in) :: code, glyph
        type(sdf_field), intent(in) :: field

        real(c_float) :: scale, line, baseline, advance, page
        integer :: x, y, w, h, at

        scale = real(self%em_pixels, c_float) / real(self%source%units_per_em, c_float)
        line = real(self%source%ascent - self%source%descent, c_float) * scale
        baseline = real(self%source%ascent, c_float) * scale
        advance = real(self%source%advance_of(glyph), c_float) * scale
        page = real(self%side, c_float)
        self%glyphs_added = self%glyphs_added + 1
        w = field%width
        h = field%height
        if (glyph <= 0) then
            call insert_glyph(self%face, code, glyph_box())
            return
        end if
        self%segments = self%segments + field%segments
        self%kept = self%kept + field%kept
        self%texels = self%texels + int(w, int64) * int(h, int64)
        if (w <= 0 .or. h <= 0 .or. .not. allocated(field%bytes)) then
            call insert_glyph(self%face, code, glyph_box(advance=advance / line))
            call add_kernels(self, code, glyph)
            return
        end if
        if (w + 2 * GUTTER > self%side .or. h + 2 * GUTTER > self%side) then
            call limit_miss("Zeichen größer als die SDF-Seite", 1, self%side)
            call insert_glyph(self%face, code, glyph_box())
            return
        end if
        if (self%shelf_x + w + GUTTER > self%side) then
            self%shelf_x = GUTTER
            self%shelf_y = self%shelf_y + self%shelf_high + GUTTER
            self%shelf_high = 0
        end if
        if (self%shelf_y + h + GUTTER > self%side .or. self%full) then
            if (.not. self%full) call limit_miss("Zeichen der SDF-Seite", 1, self%side * self%side)
            self%full = .true.
            call insert_glyph(self%face, code, glyph_box())
            return
        end if
        x = self%shelf_x
        y = self%shelf_y
        self%shelf_x = x + w + GUTTER
        self%shelf_high = max(self%shelf_high, h)
        self%pixels(x + 1:x + w, y + 1:y + h) = field%bytes
        call insert_glyph(self%face, code, glyph_box(uv=[real(x, c_float), real(y, c_float), real(x + w, c_float), &
                                                          real(y + h, c_float)] / page, &
                                                   offset=[real(field%left, c_float), &
                                                           baseline - real(field%top, c_float)] / line, &
                                                   extent=real([w, h], c_float) / line, &
                                                   advance=advance / line))
        at = lookup(self%face, code)
        if (code == QUESTION_MARK .and. self%face%fallback == 0) self%face%fallback = at
        if (code == REPLACEMENT_CHARACTER .and. at > 0) self%face%fallback = at
        self%dirty_x0 = min(self%dirty_x0, x)
        self%dirty_y0 = min(self%dirty_y0, y)
        self%dirty_x1 = max(self%dirty_x1, x + w)
        self%dirty_y1 = max(self%dirty_y1, y + h)
        call add_kernels(self, code, glyph)
    end subroutine store_glyph

    ! Unterschneidung des neuen Zeichens gegenüber allen bisherigen, in beide Richtungen, in Zeilenhöhen (ungerundet
    ! wie bei der Seite je Pixelgröße).
    subroutine add_kernels(self, code, glyph)
        type(sdf_page), intent(inout) :: self
        integer, intent(in) :: code, glyph

        real(c_float) :: units
        integer :: i, other_code, other_glyph, shift

        units = real(self%source%ascent - self%source%descent, c_float)
        do i = 1, size(self%face%codes)
            other_code = self%face%codes(i)
            if (other_code == code) cycle
            other_glyph = self%source%glyph_of(other_code)
            if (other_glyph == 0) cycle
            shift = self%source%kerning(glyph, other_glyph)
            if (shift /= 0) call add_pair(self, code, other_code, real(shift, c_float) / units)
            shift = self%source%kerning(other_glyph, glyph)
            if (shift /= 0) call add_pair(self, other_code, code, real(shift, c_float) / units)
        end do
    end subroutine add_kernels

    ! Hängt ein Paar unsortiert an; publish_pairs sortiert am Ende von sdf_page_ensure.
    subroutine add_pair(self, left, right, shift)
        type(sdf_page), intent(inout) :: self
        integer, intent(in) :: left, right
        real(c_float), intent(in) :: shift

        integer(int64), allocatable :: keys(:)
        real(c_float), allocatable :: shifts(:)
        integer :: room

        room = 0
        if (allocated(self%pair_keys)) room = size(self%pair_keys)
        if (self%pair_count >= room) then
            room = max(64, 2 * room)
            allocate (keys(room), shifts(room))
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

    subroutine publish_pairs(self)
        type(sdf_page), intent(inout) :: self

        call sort_pairs(self%pair_keys, self%pair_shifts, self%pair_count)
        self%face%kern_pairs = self%pair_keys(:self%pair_count)
        self%face%kern_shifts = self%pair_shifts(:self%pair_count)
        self%pairs_pending = .false.
    end subroutine publish_pairs

end module sdf_pages
