! Datenmodell des SVG-Lesers: eine Geometrie aus Formen (Pfade als Move/Line/Cubic/Close), Stilen und
! Transformationen, ohne Bezug zu einem Rasterer oder Grafikgerät. Dazu die Zahlenleser und die affinen Matrizen
! (2 x 3), die alle Teile des Lesers teilen.
!
! Namen tragen die Vorsilbe svg_, damit sie sich in der Engine nicht mit anderen Modulen stoßen.
!
! Fehler werden als Text gemeldet: Alle Routinen mit `error` tun nichts, solange `error` nicht leer ist, und setzen
! beim ersten Fehler eine Meldung, die mit "SVG: " beginnt. Der Aufrufer legt `error` leer an.
module svg_types
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private

    public :: SVG_REAL
    public :: SVG_MOVE, SVG_LINE, SVG_CUBIC, SVG_CLOSE
    public :: SVG_SHAPE, SVG_GROUP_BEGIN, SVG_GROUP_END
    public :: SVG_PAINT_NONE, SVG_PAINT_RGB, SVG_PAINT_CURRENT
    public :: SVG_NONZERO, SVG_EVENODD, SVG_CAP_BUTT, SVG_CAP_ROUND, SVG_CAP_SQUARE
    public :: SVG_JOIN_MITER, SVG_JOIN_ROUND, SVG_JOIN_BEVEL
    public :: SVG_IDENTITY, SVG_MAX_BYTES, SVG_MAX_ITEMS, SVG_MAX_COMMANDS, SVG_MAX_ITEM_COMMANDS, SVG_MAX_DEPTH
    public :: SVG_MAX_COORDINATE
    public :: svg_paint, svg_style, svg_command, svg_item, svg_document
    public :: svg_multiply, svg_apply, svg_skip_separators, svg_read_number, svg_read_numbers
    public :: svg_add_command, svg_add_item

    integer, parameter :: SVG_REAL = real64

    ! Art eines Pfadbefehls: Anfang eines Teilpfads, Gerade, kubische Kurve (zwei Stützpunkte und Ende), Schließen.
    integer, parameter :: SVG_MOVE = 1, SVG_LINE = 2, SVG_CUBIC = 3, SVG_CLOSE = 4
    ! Art eines Eintrags im Dokument: eine Form, Anfang und Ende einer Gruppe (die Gruppe trägt eine eigene
    ! Deckkraft und wird beim Zeichnen auf einer eigenen Ebene zusammengesetzt).
    integer, parameter :: SVG_SHAPE = 1, SVG_GROUP_BEGIN = 2, SVG_GROUP_END = 3
    ! Art einer Farbangabe: keine, feste Farbe, "currentColor" (die Farbe bestimmt, wer zeichnet).
    integer, parameter :: SVG_PAINT_NONE = 0, SVG_PAINT_RGB = 1, SVG_PAINT_CURRENT = 2
    integer, parameter :: SVG_NONZERO = 0, SVG_EVENODD = 1
    integer, parameter :: SVG_CAP_BUTT = 0, SVG_CAP_ROUND = 1, SVG_CAP_SQUARE = 2
    integer, parameter :: SVG_JOIN_MITER = 0, SVG_JOIN_ROUND = 1, SVG_JOIN_BEVEL = 2

    ! Grenzen: Dateien sind fremde Daten. Größe der Quelle, Einträge (Formen und Gruppenränder) und Pfadbefehle je
    ! Dokument, Befehle je Form, Schachtelungstiefe der Elemente und Betrag jeder Koordinate (größere Werte machen
    ! die Rechnung mit Matrizen und Bögen unzuverlässig).
    integer, parameter :: SVG_MAX_BYTES = 1048576, SVG_MAX_ITEMS = 2048, SVG_MAX_COMMANDS = 65536
    integer, parameter :: SVG_MAX_ITEM_COMMANDS = 8192, SVG_MAX_DEPTH = 32
    real(SVG_REAL), parameter :: SVG_MAX_COORDINATE = 1.0e12_SVG_REAL
    ! Größter Betrag, den eine Zahl in der Datei haben darf.
    real(SVG_REAL), parameter :: MAX_NUMBER = 1.0e9_SVG_REAL

    ! Affine Matrix (a b c d e f) des Standards als 2 x 3: Spalten (a,b), (c,d), (e,f).
    real(SVG_REAL), parameter :: SVG_IDENTITY(2, 3) = reshape([1.0_SVG_REAL, 0.0_SVG_REAL, 0.0_SVG_REAL, &
        1.0_SVG_REAL, 0.0_SVG_REAL, 0.0_SVG_REAL], [2, 3])

    type :: svg_paint
        integer :: kind = SVG_PAINT_RGB
        real(SVG_REAL) :: rgb(3) = 0.0_SVG_REAL, alpha = 1.0_SVG_REAL
    end type svg_paint

    ! Stil einer Form, vererbt von Gruppe zu Form. Vorgabe wie im Standard: schwarze Füllung, kein Strich.
    ! `opacity` erbt nicht: Die Deckkraft einer Gruppe gilt für die Gruppe als Ganzes.
    type :: svg_style
        type(svg_paint) :: fill = svg_paint(SVG_PAINT_RGB, [0.0_SVG_REAL, 0.0_SVG_REAL, 0.0_SVG_REAL], 1.0_SVG_REAL)
        type(svg_paint) :: stroke = svg_paint(SVG_PAINT_NONE, [0.0_SVG_REAL, 0.0_SVG_REAL, 0.0_SVG_REAL], 1.0_SVG_REAL)
        type(svg_paint) :: color = svg_paint(SVG_PAINT_CURRENT, [0.0_SVG_REAL, 0.0_SVG_REAL, 0.0_SVG_REAL], 1.0_SVG_REAL)
        real(SVG_REAL) :: opacity = 1.0_SVG_REAL, fill_opacity = 1.0_SVG_REAL, stroke_opacity = 1.0_SVG_REAL
        real(SVG_REAL) :: stroke_width = 1.0_SVG_REAL, miter_limit = 4.0_SVG_REAL
        integer :: rule = SVG_NONZERO, cap = SVG_CAP_BUTT, join = SVG_JOIN_MITER
    end type svg_style

    ! Ein Pfadbefehl in absoluten Koordinaten des Elements: p(1:2) Punkt (Move, Line) oder erster Stützpunkt, p(3:4)
    ! zweiter Stützpunkt, p(5:6) Endpunkt (Cubic).
    type :: svg_command
        integer :: kind = 0
        real(SVG_REAL) :: p(6) = 0.0_SVG_REAL
    end type svg_command

    ! Eine Form (SVG_SHAPE) mit Stil, Matrix vom Element in die Zeichenfläche des Dokuments, ihrer id und ihren Befehlen;
    ! `count` Befehle sind belegt. Gruppenränder tragen den Stil (Deckkraft) und keine Befehle.
    type :: svg_item
        integer :: kind = SVG_SHAPE, count = 0
        ! Wert des Attributs id einer Form (gekürzt auf 32 Zeichen, leer ohne); der Symbolatlas liest daran die Stufe
        ! `small-mid`, der Rasterer nicht.
        character(len=32) :: id = ''
        type(svg_style) :: style
        real(SVG_REAL) :: transform(2, 3) = SVG_IDENTITY
        type(svg_command), allocatable :: commands(:)
    end type svg_item

    ! Das gelesene Dokument. `view` ist die viewBox (x, y, Breite, Höhe), `aspect` ob das Seitenverhältnis erhalten
    ! bleibt, `slice` ob der Inhalt die Fläche füllt statt hineinzupassen, `align` die Ausrichtung (0 bis 1 je Achse),
    ! `natural_size` die Größe nach width/height (sonst die der viewBox), `ready` ob das Lesen gelang.
    type :: svg_document
        logical :: ready = .false., aspect = .true., slice = .false.
        real(SVG_REAL) :: view(4) = [0.0_SVG_REAL, 0.0_SVG_REAL, 24.0_SVG_REAL, 24.0_SVG_REAL]
        real(SVG_REAL) :: align(2) = 0.5_SVG_REAL, natural_size(2) = 24.0_SVG_REAL
        integer :: count = 0, total_commands = 0
        type(svg_item), allocatable :: items(:)
    end type svg_document

contains

    ! c = a nach b: erst b, dann a.
    pure function svg_multiply(a, b) result(c)
        real(SVG_REAL), intent(in) :: a(2, 3), b(2, 3)
        real(SVG_REAL) :: c(2, 3)

        c(:, 1:2) = matmul(a(:, 1:2), b(:, 1:2))
        c(:, 3) = matmul(a(:, 1:2), b(:, 3)) + a(:, 3)
    end function svg_multiply

    pure function svg_apply(m, p) result(q)
        real(SVG_REAL), intent(in) :: m(2, 3), p(2)
        real(SVG_REAL) :: q(2)

        q = matmul(m(:, 1:2), p) + m(:, 3)
    end function svg_apply

    ! Überspringt Leerraum und Kommas zwischen Zahlen.
    subroutine svg_skip_separators(text, pos)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: pos

        do while (pos <= len(text))
            if (index(' ,' // achar(9) // achar(10) // achar(13), text(pos:pos)) == 0) exit
            pos = pos + 1
        end do
    end subroutine svg_skip_separators

    ! Liest eine Zahl (Vorzeichen, Ziffern, Punkt, Exponent) ab pos und rückt hinter sie. Endlich und höchstens 1e9.
    subroutine svg_read_number(text, pos, value, ok)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: pos
        real(SVG_REAL), intent(out) :: value
        logical, intent(out) :: ok

        integer :: start, digits, fraction, io

        value = 0.0_SVG_REAL
        ok = .false.
        call svg_skip_separators(text, pos)
        start = pos
        if (pos > len(text)) return
        if (index('+-', text(pos:pos)) > 0) pos = pos + 1
        call skip_digits(text, pos, digits)
        if (pos <= len(text)) then
            if (text(pos:pos) == '.') then
                pos = pos + 1
                call skip_digits(text, pos, fraction)
                digits = digits + fraction
            end if
        end if
        if (digits == 0) return
        if (pos <= len(text)) then
            if (index('eE', text(pos:pos)) > 0) then
                pos = pos + 1
                if (pos <= len(text)) then
                    if (index('+-', text(pos:pos)) > 0) pos = pos + 1
                end if
                call skip_digits(text, pos, digits)
                if (digits == 0) return
            end if
        end if
        read (text(start:pos - 1), *, iostat=io) value
        if (io /= 0) return
        ok = ieee_is_finite(value)
        if (abs(value) > MAX_NUMBER) ok = .false.
    end subroutine svg_read_number

    subroutine skip_digits(text, pos, count)
        character(len=*), intent(in) :: text
        integer, intent(inout) :: pos
        integer, intent(out) :: count

        count = 0
        do while (pos <= len(text))
            if (index('0123456789', text(pos:pos)) == 0) exit
            count = count + 1
            pos = pos + 1
        end do
    end subroutine skip_digits

    ! Liest alle Zahlen des Textes in values; mehr als size(values) oder eine ungültige Zahl ist ein Fehler (ok falsch).
    subroutine svg_read_numbers(text, values, count, ok)
        character(len=*), intent(in) :: text
        real(SVG_REAL), intent(out) :: values(:)
        integer, intent(out) :: count
        logical, intent(out) :: ok

        integer :: pos

        pos = 1
        count = 0
        ok = .true.
        values = 0.0_SVG_REAL
        do
            call svg_skip_separators(text, pos)
            if (pos > len(text)) exit
            if (count == size(values)) then
                ok = .false.
                return
            end if
            count = count + 1
            call svg_read_number(text, pos, values(count), ok)
            if (.not. ok) return
        end do
    end subroutine svg_read_numbers

    ! Hängt einen Befehl an die Form. p hat so viele Werte, wie die Art braucht (2, 6 oder 1 für Close).
    subroutine svg_add_command(item, kind, p, error)
        type(svg_item), intent(inout) :: item
        integer, intent(in) :: kind
        real(SVG_REAL), intent(in) :: p(:)
        character(len=:), allocatable, intent(inout) :: error

        type(svg_command), allocatable :: larger(:)

        if (len(error) > 0) return
        if (item%count >= SVG_MAX_ITEM_COMMANDS) then
            error = 'SVG: mehr als 8192 Befehle in einem Pfad'
            return
        end if
        if (kind /= SVG_CLOSE) then
            if (.not. all(ieee_is_finite(p)) .or. any(abs(p) > SVG_MAX_COORDINATE)) then
                error = 'SVG: Koordinate außerhalb des Zahlenbereichs'
                return
            end if
        end if
        if (.not. allocated(item%commands)) allocate (item%commands(32))
        if (item%count == size(item%commands)) then
            allocate (larger(2 * item%count))
            larger(:item%count) = item%commands(:item%count)
            call move_alloc(larger, item%commands)
        end if
        item%count = item%count + 1
        item%commands(item%count)%kind = kind
        item%commands(item%count)%p(:size(p)) = p
    end subroutine svg_add_command

    ! Hängt einen Eintrag an das Dokument (Form oder Gruppenrand).
    subroutine svg_add_item(doc, item, error)
        type(svg_document), intent(inout) :: doc
        type(svg_item), intent(in) :: item
        character(len=:), allocatable, intent(inout) :: error

        type(svg_item), allocatable :: larger(:)

        if (len(error) > 0) return
        if (doc%count >= SVG_MAX_ITEMS .or. doc%total_commands + item%count > SVG_MAX_COMMANDS) then
            error = 'SVG: Grenze für Formen/Pfadbefehle erreicht'
            return
        end if
        if (.not. allocated(doc%items)) allocate (doc%items(16))
        if (doc%count == size(doc%items)) then
            allocate (larger(2 * doc%count))
            larger(:doc%count) = doc%items(:doc%count)
            call move_alloc(larger, doc%items)
        end if
        doc%count = doc%count + 1
        doc%total_commands = doc%total_commands + item%count
        doc%items(doc%count) = item
    end subroutine svg_add_item

end module svg_types
