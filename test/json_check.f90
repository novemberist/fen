! Area: core
! Modultest für json: Werte aller Arten, Verschachtelung, Zugriff und Fehlerfälle.
program json_check
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: json
    implicit none

    type(json_document) :: document
    character(len=:), allocatable :: error
    integer :: failures, root, node, total

    failures = 0

    call document%parse('{"name": "Würfel", "count": 3, "scale": -1.5e2, "on": true, "off": false, ' // &
                        '"nothing": null, "list": [10, 20, [30, 40]], "inner": {"deep": {"x": 7}}, "empty": [], ' // &
                        '"none": {}}', error)
    call check("gültiges Dokument", len(error) == 0)
    root = document%root()
    call check("oberster Knoten ist ein Objekt mit zehn Einträgen", &
               document%kind(root) == JSON_OBJECT .and. document%count(root) == 10)
    call check("Zeichenkette", document%string(document%member(root, "name")) == "Würfel")
    call check("ganze Zahl", document%integer_value(document%member(root, "count"), 0) == 3)
    call check("Zahl mit Exponent", abs(document%number(document%member(root, "scale"), 0.0_real64) + 150.0_real64) < 1e-9)
    call check("true und false", document%kind(document%member(root, "on")) == JSON_TRUE .and. &
               document%kind(document%member(root, "off")) == JSON_FALSE)
    call check("null", document%member(root, "nothing") /= 0 .and. document%kind(document%member(root, "nothing")) == JSON_NULL)
    call check("fehlender Schlüssel liefert 0", document%member(root, "does-not-exist") == 0)
    call check("Schlüssel muss ganz passen", document%member(root, "nam") == 0 .and. document%member(root, "names") == 0)
    call check("Vorgabewert bei fehlendem Knoten", document%integer_value(0, -1) == -1 .and. len(document%string(0)) == 0)

    node = document%member(root, "list")
    call check("Array mit drei Einträgen", document%kind(node) == JSON_ARRAY .and. document%count(node) == 3)
    call check("Zugriff ab 0", document%integer_value(document%element(node, 0), 0) == 10 .and. &
               document%integer_value(document%element(node, 1), 0) == 20)
    call check("verschachteltes Array", document%integer_value(document%element(document%element(node, 2), 1), 0) == 40)
    call check("Index außerhalb liefert 0", document%element(node, 3) == 0 .and. document%element(node, -1) == 0)
    call check("verschachtelte Objekte", &
               document%integer_value(document%member(document%member(document%member(root, "inner"), "deep"), "x"), 0) == 7)
    call check("leeres Array und leeres Objekt", document%count(document%member(root, "empty")) == 0 .and. &
               document%kind(document%member(root, "none")) == JSON_OBJECT .and. document%count(document%member(root, "none")) == 0)

    total = 0
    node = document%first(document%member(root, "list"))
    do while (node /= 0)
        total = total + 1
        node = document%next(node)
    end do
    call check("Durchlaufen mit first und next", total == 3)
    call check("Schlüssel eines Eintrags", document%key(document%first(root)) == "name")

    call document%parse('"a\"b\\c\/d\ne"', error)
    call check("maskierte Zeichen", len(error) == 0 .and. &
               document%string(document%root()) == 'a"b\c/d' // achar(10) // "e")
    call document%parse("  [ 1 ,2 ]  " // new_line("a"), error)
    call check("Leerraum außen und innen", len(error) == 0 .and. document%count(document%root()) == 2)
    call document%parse("42", error)
    call check("einzelne Zahl als Dokument", len(error) == 0 .and. document%integer_value(document%root(), 0) == 42)

    call document%parse('{"a": 1,}', error)
    call check("Komma vor schließender Klammer: Fehler", len(error) > 0)
    call document%parse('{"a" 1}', error)
    call check("fehlender Doppelpunkt: Fehler", index(error, "Doppelpunkt") > 0)
    call document%parse('[1, 2', error)
    call check("offenes Array: Fehler", len(error) > 0)
    call document%parse('"offen', error)
    call check("offene Zeichenkette: Fehler", len(error) > 0)
    call document%parse('[1] 2', error)
    call check("Text hinter dem Dokument: Fehler", len(error) > 0)
    call document%parse("", error)
    call check("leerer Text: Fehler", len(error) > 0)
    call document%parse("[wahr]", error)
    call check("unbekanntes Wort: Fehler mit Position", index(error, "Zeichen 2") > 0)
    call document%parse(repeat("[", 1000), error)
    call check("extreme Verschachtelung: Fehler statt Absturz", len(error) > 0)

    call document%parse('{"a":"S\u00e4ule","b":"\u20ac 5","c":"\ud83d\ude00","d":"x\uZZZZ"}', error)
    call check("\u-Maskierung: Umlaut als UTF-8", document%string(document%member(document%root(), "a")) == "Säule")
    call check("\u-Maskierung: drei Bytes", document%string(document%member(document%root(), "b")) == "€ 5")
    call check("\u-Maskierung: Paar aus zwei Hälften", document%string(document%member(document%root(), "c")) == "😀")
    call check("\u-Maskierung: ungültige bleibt stehen", document%string(document%member(document%root(), "d")) == "x\uZZZZ")
    call document%parse('"x\u12"', error)
    call check("\u-Maskierung: abgeschnittene bleibt stehen", len(error) == 0 .and. &
               document%string(document%root()) == "x\u12")

    call document%parse('"' // repeat("x", 4096) // '"', error, max_bytes=4096_int64)
    call check("Text und erster Knotenvorrat zählen zum Budget", index(error, "Speichergrenze") > 0)
    call document%parse("[" // repeat("0,", 1023) // "0]", error, max_bytes=8192_int64)
    call check("Flaches Array wird beim Wachsen begrenzt", index(error, "Speichergrenze") > 0)
    call document%parse("[" // repeat("0,", 1023) // "0]", error)
    call check("Dasselbe Array passt unter die Standardgrenze", len(error) == 0 .and. &
               document%count(document%root()) == 1024)

    if (failures > 0) then
        print '(a, i0, a)', "json_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "json_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
            if (allocated(error)) then
                if (len(error) > 0) print '(2a)', "  Meldung des Parsers: ", error
            end if
        end if
    end subroutine check

end program json_check
