! Kurzform von Bildnamen für Meldungen: Ein
! Bildname recipe:1;… trägt das ganze Rezept und ist einige tausend Zeichen lang. In Meldungen und im Platzprotokoll
! steht er als recipe:<Kanal> <Breite>x<Höhe> <8 Hex> (<n> Zeichen), auch eingebettet hinter layers:, pack:, array:,
! decal-array: oder zwischen |. Die Hexziffern sind ein Prüfwert über den Namen nur für die Ausgabe, nie ein Schlüssel.
module image_names
    use, intrinsic :: iso_fortran_env, only: int64
    implicit none
    private

    public :: brief_image_name, longest_image_name, RECIPE_PREFIX
    ! Längste Bildnamen je Bild (Programmkarte, Glied einer Liste, Decal): nur gegen Unsinn aus Skripten; ein Name
    ! recipe:… hat nach seiner Grammatik höchstens rund 11.900 Zeichen (32 Knoten, jeder Wert 15 Zeichen).
    integer, parameter, public :: MAX_IMAGE_NAME = 16384

    character(len=*), parameter :: RECIPE_PREFIX = "recipe:"

contains

    ! name mit jedem eingebetteten recipe:-Glied in Kurzform; ohne ein solches Glied unverändert.
    function brief_image_name(name) result(brief)
        character(len=*), intent(in) :: name
        character(len=:), allocatable :: brief

        character(len=:), allocatable :: part
        integer :: at, start, finish

        if (index(name, RECIPE_PREFIX) == 0) then
            brief = name
            return
        end if
        brief = ""
        at = 1
        do
            start = index(name(at:), RECIPE_PREFIX)
            if (start == 0) then
                brief = brief // name(at:)
                exit
            end if
            start = at + start - 1
            finish = start
            do while (finish < len(name))
                if (name(finish + 1:finish + 1) == "|" .or. name(finish + 1:finish + 1) == "#") exit
                finish = finish + 1
            end do
            ! Unterprogramm statt Funktion: Hauptprogramm und Vorladethread rufen das zugleich (threads.f90, text_lock).
            call member_brief(name(start:finish), part)
            brief = brief // name(at:start - 1) // part
            at = finish + 1
            if (at > len(name)) exit
        end do
    end function brief_image_name

    ! Länge des längsten Glieds einer Liste a|b|… (die Grenze gilt je Bild, nicht nur der Summe).
    pure integer function longest_image_name(name) result(longest)
        character(len=*), intent(in) :: name
        integer :: i, start

        longest = 0
        start = 1
        do i = 1, len(name) + 1
            if (i <= len(name)) then
                if (name(i:i) /= "|") cycle
            end if
            longest = max(longest, i - start)
            start = i + 1
        end do
    end function longest_image_name

    ! Ein Glied recipe:1;<B>x<H>;<Kanal>;… in Kurzform.
    subroutine member_brief(member, brief)
        character(len=*), intent(in) :: member
        character(len=:), allocatable, intent(out) :: brief

        character(len=:), allocatable :: rest, size_text, channel
        ! Platz für Längen bis 10 Ziffern (8 Hex + „ (“ + Länge + „ Zeichen)“); vorher 24, ein Glied ab
        ! 100.000 Zeichen brach das Programm mit „End of record“ ab.
        character(len=40) :: tail
        integer :: bar

        size_text = "?"
        channel = "?"
        rest = member(len(RECIPE_PREFIX) + 1:)
        bar = index(rest, ";")
        if (bar > 0) then
            rest = rest(bar + 1:)
            bar = index(rest, ";")
            if (bar > 1) then
                size_text = rest(:bar - 1)
                rest = rest(bar + 1:)
                bar = index(rest, ";")
                if (bar > 1) channel = rest(:bar - 1)
            end if
        end if
        if (len(size_text) > 9) size_text = "?"
        if (len(channel) > 6) channel = "?"
        write (tail, '(z8.8, a, i0, a)') check_value(member), " (", len(member), " Zeichen)"
        brief = RECIPE_PREFIX // channel // " " // size_text // " " // trim(tail)
    end subroutine member_brief

    ! FNV-1a über die Bytes, 32 Bit (nur für die Ausgabe).
    pure function check_value(text) result(value)
        character(len=*), intent(in) :: text
        integer(int64) :: value

        integer :: i

        value = 2166136261_int64
        do i = 1, len(text)
            value = ieor(value, int(iachar(text(i:i)), int64))
            value = iand(value * 16777619_int64, 4294967295_int64)
        end do
    end function check_value

end module image_names
