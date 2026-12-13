! Liest JSON-Text in einen Baum aus Knoten. Gedacht für Formate wie glTF, deren Beschreibung JSON ist.
! Der Baum liegt in flachen Arrays; ein Knoten ist eine Nummer (0 bedeutet: nicht vorhanden). Zeichenketten und
! Schlüssel bleiben als Bereiche im Ausgangstext, der deshalb im Dokument mitgeführt wird.
module json
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use, intrinsic :: ieee_arithmetic, only: ieee_get_rounding_mode, ieee_nearest, ieee_round_type, operator(==)
    use :: load_timing, only: load_scope, load_enter, LOAD_TIME_GLTF
    implicit none
    private

    public :: json_document

    integer, parameter, public :: JSON_NULL = 0, JSON_FALSE = 1, JSON_TRUE = 2, JSON_NUMBER = 3, JSON_STRING = 4, &
                                  JSON_ARRAY = 5, JSON_OBJECT = 6
    integer, parameter :: MAX_DEPTH = 256
    integer(int64), parameter :: MAX_DOCUMENT_BYTES = 512_int64 * 1024 * 1024

    type :: node
        integer :: kind = JSON_NULL
        integer :: first_child = 0          ! erster Eintrag eines Arrays oder Objekts
        integer :: next = 0                 ! nächster Eintrag im selben Array oder Objekt
        integer :: child_count = 0
        integer :: key_start = 1, key_end = 0       ! Schlüssel, wenn der Knoten in einem Objekt steht
        integer :: text_start = 1, text_end = 0     ! Inhalt einer Zeichenkette ohne Anführungszeichen
        real(real64) :: number = 0.0_real64
    end type node
    integer(int64), parameter :: NODE_BYTES = storage_size(node(), kind=int64) / 8

    type :: json_document
        private
        character(len=:), allocatable :: text
        type(node), allocatable :: nodes(:)
        integer :: used = 0
    contains
        procedure :: parse
        procedure :: root
        procedure :: kind
        procedure :: count => child_count
        procedure :: member
        procedure :: element
        procedure :: first
        procedure :: next
        procedure :: number
        procedure :: integer_value
        procedure :: string
        procedure :: key
    end type json_document

    character(len=*), parameter :: WHITESPACE = " " // achar(9) // achar(10) // achar(13)

contains

    ! Liest text. error ist leer, wenn der Text gültiges JSON war, sonst steht dort die Ursache mit Position.
    subroutine parse(self, text, error, max_bytes)
        class(json_document), intent(out) :: self
        character(len=*), intent(in) :: text
        character(len=:), allocatable, intent(out) :: error
        integer(int64), intent(in), optional :: max_bytes

        integer :: position, top, allocation_status
        integer(int64) :: budget, text_bytes
        type(ieee_round_type) :: rounding
        logical :: fast_numbers

        type(load_scope) :: load_watch

        call load_enter(load_watch, LOAD_TIME_GLTF)
        call ieee_get_rounding_mode(rounding)
        fast_numbers = rounding == ieee_nearest .and. radix(0.0_real64) == 2 .and. digits(0.0_real64) == 53
        error = ""
        position = 1
        budget = MAX_DOCUMENT_BYTES
        if (present(max_bytes)) budget = min(budget, max_bytes)
        text_bytes = len(text, kind=int64) * (storage_size(' ') / 8)
        if (budget < 64 * NODE_BYTES) then
            call fail("Speichergrenze des Dokuments erreicht")
            return
        end if
        if (text_bytes > budget - 64 * NODE_BYTES) then
            call fail("Speichergrenze des Dokuments erreicht")
            return
        end if
        allocate (character(len=len(text)) :: self%text, stat=allocation_status)
        if (allocation_status == 0) allocate (self%nodes(64), stat=allocation_status)
        if (allocation_status /= 0) then
            call fail("Speicher für das Dokument nicht verfügbar")
            return
        end if
        self%text(:) = text
        call parse_value(0, top)
        if (len(error) > 0) return
        call skip_whitespace()
        if (position <= len(text)) call fail("Text hinter dem Ende des Dokuments")

    contains

        recursive subroutine parse_value(depth, id)
            integer, intent(in) :: depth
            integer, intent(out) :: id

            integer :: finish, status

            id = 0
            if (depth > MAX_DEPTH) then
                call fail("zu tief verschachtelt")
                return
            end if
            call skip_whitespace()
            if (position > len(text)) then
                call fail("unerwartetes Ende")
                return
            end if

            id = new_node()
            if (id == 0) return
            select case (text(position:position))
            case ("{")
                self%nodes(id)%kind = JSON_OBJECT
                call parse_members(depth, id, "}")
            case ("[")
                self%nodes(id)%kind = JSON_ARRAY
                call parse_members(depth, id, "]")
            case ('"')
                self%nodes(id)%kind = JSON_STRING
                call parse_string(self%nodes(id)%text_start, self%nodes(id)%text_end)
            case ("t")
                self%nodes(id)%kind = JSON_TRUE
                call expect_word("true")
            case ("f")
                self%nodes(id)%kind = JSON_FALSE
                call expect_word("false")
            case ("n")
                self%nodes(id)%kind = JSON_NULL
                call expect_word("null")
            case default
                finish = verify(text(position:), "+-0123456789.eE")
                finish = merge(position + finish - 2, len(text), finish > 0)
                status = 1
                if (finish >= position) then
                    if (fast_numbers) then
                        if (exact_number(text(position:finish), self%nodes(id)%number)) status = 0
                    end if
                    if (status /= 0) read (text(position:finish), *, iostat=status) self%nodes(id)%number
                end if
                if (status /= 0) then
                    call fail("Wert erwartet")
                    return
                end if
                self%nodes(id)%kind = JSON_NUMBER
                position = finish + 1
            end select
        end subroutine parse_value

        ! Einträge eines Arrays oder Objekts bis zur schließenden Klammer closing.
        recursive subroutine parse_members(depth, parent, closing)
            integer, intent(in) :: depth, parent
            character(len=1), intent(in) :: closing

            integer :: child, previous, key_start, key_end

            position = position + 1
            previous = 0
            call skip_whitespace()
            if (position <= len(text)) then
                if (text(position:position) == closing) then
                    position = position + 1
                    return
                end if
            end if

            do
                key_start = 1
                key_end = 0
                if (closing == "}") then
                    call skip_whitespace()
                    if (position > len(text)) then
                        call fail("unerwartetes Ende")
                        return
                    end if
                    if (text(position:position) /= '"') then
                        call fail("Schlüssel erwartet")
                        return
                    end if
                    call parse_string(key_start, key_end)
                    if (len(error) > 0) return
                    call skip_whitespace()
                    if (position > len(text)) then
                        call fail("unerwartetes Ende")
                        return
                    end if
                    if (text(position:position) /= ":") then
                        call fail("Doppelpunkt erwartet")
                        return
                    end if
                    position = position + 1
                end if

                call parse_value(depth + 1, child)
                if (len(error) > 0) return
                self%nodes(child)%key_start = key_start
                self%nodes(child)%key_end = key_end
                if (previous == 0) then
                    self%nodes(parent)%first_child = child
                else
                    self%nodes(previous)%next = child
                end if
                previous = child
                self%nodes(parent)%child_count = self%nodes(parent)%child_count + 1

                call skip_whitespace()
                if (position > len(text)) then
                    call fail("unerwartetes Ende")
                    return
                end if
                if (text(position:position) == closing) then
                    position = position + 1
                    return
                end if
                if (text(position:position) /= ",") then
                    call fail("Komma oder schließende Klammer erwartet")
                    return
                end if
                position = position + 1
            end do
        end subroutine parse_members

        ! Überspringt eine Zeichenkette und liefert die Grenzen ihres Inhalts.
        subroutine parse_string(start, finish)
            integer, intent(out) :: start, finish

            position = position + 1
            start = position
            do while (position <= len(text))
                if (text(position:position) == '"') then
                    finish = position - 1
                    position = position + 1
                    return
                end if
                ! Hinter einem Rückstrich steht ein maskiertes Zeichen, auch ein Anführungszeichen.
                if (text(position:position) == "\") position = position + 1
                position = position + 1
            end do
            finish = start - 1
            call fail("Zeichenkette nicht abgeschlossen")
        end subroutine parse_string

        subroutine expect_word(word)
            character(len=*), intent(in) :: word

            if (position + len(word) - 1 > len(text)) then
                call fail("Wert erwartet")
            else if (text(position:position + len(word) - 1) /= word) then
                call fail("Wert erwartet")
            else
                position = position + len(word)
            end if
        end subroutine expect_word

        subroutine skip_whitespace()
            integer :: offset

            if (position > len(text)) return
            offset = verify(text(position:), WHITESPACE)
            position = merge(position + offset - 1, len(text) + 1, offset > 0)
        end subroutine skip_whitespace

        function new_node() result(id)
            integer :: id

            type(node), allocatable :: larger(:)
            integer :: capacity, status

            id = 0
            if (self%used == size(self%nodes)) then
                if (3_int64 * self%used * NODE_BYTES > budget - text_bytes) then
                    call fail("Speichergrenze des Dokuments erreicht")
                    return
                end if
                capacity = 2 * self%used
                allocate (larger(capacity), stat=status)
                if (status /= 0) then
                    call fail("Speicher für JSON-Knoten nicht verfügbar")
                    return
                end if
                larger(:self%used) = self%nodes
                call move_alloc(larger, self%nodes)
            end if
            self%used = self%used + 1
            id = self%used
        end function new_node

        subroutine fail(message)
            character(len=*), intent(in) :: message

            character(len=16) :: where

            if (len(error) > 0) return
            write (where, '(i0)') min(position, len(text) + 1)
            error = "JSON, Zeichen " // trim(where) // ": " // message
        end subroutine fail

    end subroutine parse

    ! Schneller Weg mit genau einer Rundung: Mantisse bis 2**53 und 10**abs(power) bis 10**22 sind
    ! exakt in binary64 darstellbar. INTEGER -> REAL ist damit exakt, danach rundet nur * oder /.
    ! Kein gerundeter Kehrwert, keine Folge von Multiplikationen; andere Formen bleiben beim bisherigen READ.
    ! Der Aufrufer prüft einmal je Dokument das Format und den Rundungsmodus (nearest).
    function exact_number(text, value) result(ok)
        character(len=*), intent(in) :: text
        real(real64), intent(out) :: value
        logical :: ok

        integer(int64), parameter :: EXACT_LIMIT = 9007199254740992_int64
        real(real64), parameter :: POWERS(0:22) = [1e0_real64, 1e1_real64, 1e2_real64, 1e3_real64, &
            1e4_real64, 1e5_real64, 1e6_real64, 1e7_real64, 1e8_real64, 1e9_real64, 1e10_real64, &
            1e11_real64, 1e12_real64, 1e13_real64, 1e14_real64, 1e15_real64, 1e16_real64, &
            1e17_real64, 1e18_real64, 1e19_real64, 1e20_real64, 1e21_real64, 1e22_real64]
        integer(int64) :: mantissa
        integer :: i, digit, fraction, exponent, exponent_sign, power, digit_count
        logical :: negative, dotted

        ok = .false.
        value = 0.0_real64
        ! Auch die Zähler bleiben begrenzt; sehr lange Zahlen liest der bewährte Rückfall.
        if (len(text) == 0 .or. len(text) > 64) return
        i = 1
        negative = text(i:i) == "-"
        if (negative) i = i + 1
        mantissa = 0_int64
        fraction = 0
        digit_count = 0
        dotted = .false.
        do while (i <= len(text))
            digit = iachar(text(i:i)) - iachar("0")
            if (digit >= 0 .and. digit <= 9) then
                if (mantissa > (EXACT_LIMIT - digit) / 10_int64) return
                mantissa = 10_int64 * mantissa + digit
                digit_count = digit_count + 1
                if (dotted) fraction = fraction + 1
            else if (text(i:i) == "." .and. .not. dotted) then
                if (digit_count == 0) return
                dotted = .true.
            else
                exit
            end if
            i = i + 1
        end do
        if (digit_count == 0) return
        if (dotted .and. fraction == 0) return
        exponent = 0
        exponent_sign = 1
        if (i <= len(text)) then
            if (text(i:i) /= "e" .and. text(i:i) /= "E") return
            i = i + 1
            if (i > len(text)) return
            if (text(i:i) == "-" .or. text(i:i) == "+") then
                if (text(i:i) == "-") exponent_sign = -1
                i = i + 1
            end if
            if (i > len(text)) return
            do while (i <= len(text))
                digit = iachar(text(i:i)) - iachar("0")
                if (digit < 0 .or. digit > 9) return
                if (exponent > 100) return
                exponent = 10 * exponent + digit
                i = i + 1
            end do
        end if
        power = exponent_sign * exponent - fraction
        if (abs(power) > 22) return
        value = real(mantissa, real64)
        if (negative) value = -value       ! Auch -0 behält sein Vorzeichen.
        if (power > 0) value = value * POWERS(power)
        if (power < 0) value = value / POWERS(-power)
        ok = .true.
    end function exact_number

    ! Der oberste Knoten; 0 bei leerem Dokument.
    pure function root(self) result(id)
        class(json_document), intent(in) :: self
        integer :: id

        id = min(1, self%used)
    end function root

    ! Art des Knotens (JSON_OBJECT, JSON_ARRAY, ...); JSON_NULL auch für den Knoten 0.
    pure function kind(self, id) result(value)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        integer :: value

        value = JSON_NULL
        if (id >= 1 .and. id <= self%used) value = self%nodes(id)%kind
    end function kind

    ! Anzahl der Einträge eines Arrays oder Objekts; sonst 0.
    pure function child_count(self, id) result(value)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        integer :: value

        value = 0
        if (id >= 1 .and. id <= self%used) value = self%nodes(id)%child_count
    end function child_count

    ! Eintrag eines Objekts mit diesem Schlüssel; 0, wenn es ihn nicht gibt oder id kein Objekt ist.
    pure function member(self, id, name) result(child)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        character(len=*), intent(in) :: name
        integer :: child

        child = 0
        if (self%kind(id) /= JSON_OBJECT) return
        child = self%nodes(id)%first_child
        do while (child /= 0)
            if (self%nodes(child)%key_end - self%nodes(child)%key_start + 1 == len(name)) then
                if (self%text(self%nodes(child)%key_start:self%nodes(child)%key_end) == name) return
            end if
            child = self%nodes(child)%next
        end do
    end function member

    ! Eintrag eines Arrays an der Stelle index (ab 0, wie in JSON-Formaten üblich); 0, wenn es ihn nicht gibt.
    pure function element(self, id, index) result(child)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id, index
        integer :: child

        integer :: i

        child = 0
        if (self%kind(id) /= JSON_ARRAY .or. index < 0) return
        child = self%nodes(id)%first_child
        do i = 1, index
            if (child == 0) return
            child = self%nodes(child)%next
        end do
    end function element

    ! Erster Eintrag eines Arrays oder Objekts; zusammen mit next zum Durchlaufen.
    pure function first(self, id) result(child)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        integer :: child

        child = 0
        if (id >= 1 .and. id <= self%used) child = self%nodes(id)%first_child
    end function first

    pure function next(self, id) result(sibling)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        integer :: sibling

        sibling = 0
        if (id >= 1 .and. id <= self%used) sibling = self%nodes(id)%next
    end function next

    ! Zahlenwert des Knotens; default, wenn der Knoten fehlt oder keine Zahl ist.
    pure function number(self, id, default) result(value)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        real(real64), intent(in) :: default
        real(real64) :: value

        value = default
        if (self%kind(id) == JSON_NUMBER) value = self%nodes(id)%number
    end function number

    pure function integer_value(self, id, default) result(value)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id, default
        integer :: value

        value = default
        ! Zahlen, die keine ganze Zahl von 32 Bit ergeben (1e30, unendlich), werden zur kleinsten Zahl: Jede Prüfung
        ! auf einen gültigen Bereich (Nummer, Anzahl, Lage) verwirft sie dann, statt still die Vorgabe zu nehmen.
        if (self%kind(id) == JSON_NUMBER) then
            if (abs(self%nodes(id)%number) < real(huge(0), real64)) then
                value = nint(self%nodes(id)%number)
            else
                value = -huge(0)
            end if
        end if
    end function integer_value

    ! Inhalt einer Zeichenkette; leer, wenn der Knoten fehlt oder keine Zeichenkette ist. Die Maskierungen
    ! \" \\ \/ \n \t werden aufgelöst, \uXXXX wird zu UTF-8 (so schreibt etwa Blender Umlaute).
    pure function string(self, id) result(value)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        character(len=:), allocatable :: value

        integer :: i, length, code, low, status

        value = ""
        if (self%kind(id) /= JSON_STRING) return
        associate (raw => self%text(self%nodes(id)%text_start:self%nodes(id)%text_end))
            if (index(raw, "\") == 0) then
                value = raw
                return
            end if
            ! Das Ergebnis ist höchstens so lang wie der Rohtext.
            value = repeat(" ", len(raw))
            length = 0
            i = 1
            do while (i <= len(raw))
                length = length + 1
                if (raw(i:i) == "\" .and. i < len(raw)) then
                    select case (raw(i + 1:i + 1))
                    case ("n"); value(length:length) = achar(10)
                    case ("t"); value(length:length) = achar(9)
                    case ('"', "\", "/"); value(length:length) = raw(i + 1:i + 1)
                    case ("u")
                        status = 1
                        if (i + 5 <= len(raw)) read (raw(i + 2:i + 5), '(z4)', iostat=status) code
                        if (status /= 0) then
                            value(length:length) = "\"
                            i = i + 1
                            cycle
                        end if
                        i = i + 4
                        ! Zeichen jenseits von 16 Bit stehen als Paar aus zwei Hälften da.
                        if (code >= 55296 .and. code <= 56319 .and. i + 7 <= len(raw)) then
                            if (raw(i + 2:i + 3) == "\u") then
                                read (raw(i + 4:i + 7), '(z4)', iostat=status) low
                                if (status == 0) then
                                    if (low >= 56320 .and. low <= 57343) then
                                        code = 65536 + (code - 55296) * 1024 + (low - 56320)
                                        i = i + 6
                                    end if
                                end if
                            end if
                        end if
                        if (code < 128) then
                            value(length:length) = achar(code)
                        else if (code < 2048) then
                            value(length:length + 1) = achar(192 + code / 64) // achar(128 + modulo(code, 64))
                            length = length + 1
                        else if (code < 65536) then
                            value(length:length + 2) = achar(224 + code / 4096) // achar(128 + modulo(code / 64, 64)) &
                                                       // achar(128 + modulo(code, 64))
                            length = length + 2
                        else
                            value(length:length + 3) = achar(240 + code / 262144) // achar(128 + modulo(code / 4096, 64)) &
                                                       // achar(128 + modulo(code / 64, 64)) // achar(128 + modulo(code, 64))
                            length = length + 3
                        end if
                    case default
                        value(length:length) = "\"
                        i = i - 1
                    end select
                    i = i + 2
                else
                    value(length:length) = raw(i:i)
                    i = i + 1
                end if
            end do
            value = value(:length)
        end associate
    end function string

    ! Schlüssel, unter dem der Knoten in seinem Objekt steht; leer bei Array-Einträgen.
    pure function key(self, id) result(value)
        class(json_document), intent(in) :: self
        integer, intent(in) :: id
        character(len=:), allocatable :: value

        value = ""
        if (id >= 1 .and. id <= self%used) value = self%text(self%nodes(id)%key_start:self%nodes(id)%key_end)
    end function key

end module json
