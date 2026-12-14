! Area: gui
! Modultest für den SVG-Leser (svg_types, svg_styles, svg_paths, svg_reader, svg_geometry): Zahlen, Transformationen,
! Farben und Stile, Pfade und Bögen, Grundformen, Namensräume und XML-Besonderheiten, Grenzen, abgeflachte
! Streckenzüge und die Matrix der Zeichenfläche. Dazu 31 Prüfungen, die vom Text bis zum Bildpunkt rechnen und dafür
! den Prüfrasterer svg_reference benutzen (er ist ein Orakel, kein Weg der Anzeige).
program svg_check
    use :: svg_types
    use :: svg_geometry
    use :: svg_reader
    use :: svg_reference
    implicit none

    integer, parameter :: wp = SVG_REAL
    real(wp), parameter :: PI = acos(-1.0_wp)

    type(svg_document) :: doc
    integer, allocatable :: pixels(:, :, :)
    character(len=:), allocatable :: error
    integer :: failures

    failures = 0

    call numbers_and_transforms()
    call colors_and_styles()
    call paths()
    call shapes_and_elements()
    call xml_and_namespaces()
    call limits()
    call flattening_and_viewport()
    call reference_pictures()
    call sample_file()

    if (failures > 0) then
        print '(a, i0, a)', "svg_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "svg_check: alle Prüfungen bestanden"

contains

    ! --- Zahlen und Transformationen ---

    subroutine numbers_and_transforms()
        real(wp) :: v, list(6), m(2, 3)
        integer :: pos, n
        logical :: ok

        pos = 1
        call svg_read_number('1e3', pos, v, ok)
        call check("Zahl mit Exponent", ok .and. v == 1000.0_wp .and. pos == 4)
        pos = 1
        call svg_read_number(' -.5,', pos, v, ok)
        call check("Zahl ohne führende Null, Komma bleibt stehen", ok .and. v == -0.5_wp .and. pos == 5)
        pos = 1
        call svg_read_number('+3.', pos, v, ok)
        call check("Zahl mit Punkt am Ende", ok .and. v == 3.0_wp)
        pos = 1
        call svg_read_number('1.5.5', pos, v, ok)
        call check("zweiter Punkt beginnt die nächste Zahl", ok .and. v == 1.5_wp .and. pos == 4)
        pos = 1
        call svg_read_number('1e', pos, v, ok)
        call check("Exponent ohne Ziffern", .not. ok)
        pos = 1
        call svg_read_number('-', pos, v, ok)
        call check("Vorzeichen ohne Ziffern", .not. ok)
        pos = 1
        call svg_read_number('', pos, v, ok)
        call check("leere Eingabe", .not. ok)
        pos = 1
        call svg_read_number('1e999', pos, v, ok)
        call check("Überlauf", .not. ok)
        pos = 1
        call svg_read_number('2e9', pos, v, ok)
        call check("Betrag über 1e9", .not. ok)
        call svg_read_numbers('1, 2 3,4', list, n, ok)
        call check("Zahlenliste", ok .and. n == 4 .and. list(4) == 4.0_wp)
        call svg_read_numbers('1 2 3 4 5 6 7', list, n, ok)
        call check("zu lange Zahlenliste", .not. ok)

        m = item_matrix('transform="translate(2 3) scale(2)"')
        call check("translate und scale", near(m, reshape([2.0_wp, 0.0_wp, 0.0_wp, 2.0_wp, 2.0_wp, 3.0_wp], [2, 3])))
        m = item_matrix('transform="matrix(1 2 3 4 5 6)"')
        call check("matrix", near(m, reshape([1.0_wp, 2.0_wp, 3.0_wp, 4.0_wp, 5.0_wp, 6.0_wp], [2, 3])))
        m = item_matrix('transform="rotate(90)"')
        call check("rotate 90 Grad", near(m, reshape([0.0_wp, 1.0_wp, -1.0_wp, 0.0_wp, 0.0_wp, 0.0_wp], [2, 3])))
        m = item_matrix('transform="rotate(90 5 5)"')
        call check("rotate um einen Punkt lässt ihn stehen", near(svg_apply(m, [5.0_wp, 5.0_wp]), [5.0_wp, 5.0_wp]))
        m = item_matrix('transform="skewX(45)"')
        call check("skewX", near(m, reshape([1.0_wp, 0.0_wp, 1.0_wp, 1.0_wp, 0.0_wp, 0.0_wp], [2, 3])))
        m = item_matrix('transform="skewY(45)"')
        call check("skewY", near(m, reshape([1.0_wp, 1.0_wp, 0.0_wp, 1.0_wp, 0.0_wp, 0.0_wp], [2, 3])))
        m = item_matrix('transform="translate(10) scale(2,3)"')
        call check("translate mit einem Wert, scale mit zwei", &
                   near(m, reshape([2.0_wp, 0.0_wp, 0.0_wp, 3.0_wp, 10.0_wp, 0.0_wp], [2, 3])))
        call invalid_shape('transform="translate(1 2 3)"', "translate mit drei Werten")
        call invalid_shape('transform="scale()"', "scale ohne Wert")
        call invalid_shape('transform="rotate(1 2)"', "rotate mit zwei Werten")
        call invalid_shape('transform="matrix(1 2)"', "matrix mit zwei Werten")
        call invalid_shape('transform="foo(1)"', "unbekannte Transformation")
        call invalid_shape('transform="translate(1"', "offene Klammer")
        call invalid_shape('transform="translate"', "Name ohne Klammer")
        call invalid_shape('transform="skewX(90)"', "Scherung um 90 Grad")
        call invalid_shape('transform="translate(a)"', "Buchstabe als Wert")
        call invalid_shape('transform="scale(1e9) scale(1e9)"', "Matrix außerhalb des Bereichs")
        call parse('<svg viewBox="0 0 10 10"><g transform="translate(2 1)"><rect width="2" height="2" ' // &
                   'transform="scale(2)"/></g></svg>')
        call check("Matrix erbt von der Gruppe", near(doc%items(3)%transform, &
                   reshape([2.0_wp, 0.0_wp, 0.0_wp, 2.0_wp, 2.0_wp, 1.0_wp], [2, 3])))
    end subroutine numbers_and_transforms

    ! --- Farben und Stile ---

    subroutine colors_and_styles()
        type(svg_style) :: style

        style = shape_style('fill="#1238"')
        call check("Hexfarbe mit Alpha", style%fill%kind == SVG_PAINT_RGB .and. near1(style%fill%alpha, 136.0_wp / 255.0_wp) &
                   .and. near1(style%fill%rgb(3), 51.0_wp / 255.0_wp))
        style = shape_style('fill="#FF8000"')
        call check("Hexfarbe in Großbuchstaben", near1(style%fill%rgb(1), 1.0_wp) .and. &
                   near1(style%fill%rgb(2), 128.0_wp / 255.0_wp))
        style = shape_style('fill="#11223344"')
        call check("achtstellige Hexfarbe", near1(style%fill%alpha, 68.0_wp / 255.0_wp))
        style = shape_style('fill="RED"')
        call check("Farbname in Großbuchstaben", style%fill%kind == SVG_PAINT_RGB .and. near1(style%fill%rgb(1), 1.0_wp))
        style = shape_style('fill="rgb(100%, 0%, 50%)"')
        call check("rgb mit Prozenten", near1(style%fill%rgb(3), 0.5_wp))
        style = shape_style('fill="rgb(0,255,51)"')
        call check("rgb mit Zahlen", near1(style%fill%rgb(3), 0.2_wp))
        style = shape_style('fill="currentColor" stroke="none"')
        call check("currentColor und none", style%fill%kind == SVG_PAINT_CURRENT .and. style%stroke%kind == SVG_PAINT_NONE)
        style = shape_style('fill="transparent"')
        call check("transparent", style%fill%kind == SVG_PAINT_RGB .and. style%fill%alpha == 0.0_wp)
        style = shape_style('')
        call check("Vorgaben: schwarz gefüllt, kein Strich, Breite 1", style%fill%kind == SVG_PAINT_RGB .and. &
                   all(style%fill%rgb == 0.0_wp) .and. style%stroke%kind == SVG_PAINT_NONE .and. style%stroke_width == 1.0_wp &
                   .and. style%miter_limit == 4.0_wp .and. style%rule == SVG_NONZERO)
        style = shape_style('fill="blue" style="fill:#f00; stroke : green ;stroke-width:3px"')
        call check("style überschreibt Attribute", near1(style%fill%rgb(1), 1.0_wp) .and. style%stroke%kind == SVG_PAINT_RGB &
                   .and. style%stroke_width == 3.0_wp)
        style = shape_style('fill-rule="evenodd" stroke-linecap="square" stroke-linejoin="bevel" stroke-miterlimit="2.5"')
        call check("Füllregel, Enden, Ecken, Gehrungsgrenze", style%rule == SVG_EVENODD .and. style%cap == SVG_CAP_SQUARE &
                   .and. style%join == SVG_JOIN_BEVEL .and. style%miter_limit == 2.5_wp)
        style = shape_style('opacity="50%" fill-opacity="0.25" stroke-opacity="1"')
        call check("Deckkraft in Prozent und als Zahl", near1(style%opacity, 0.5_wp) .and. near1(style%fill_opacity, 0.25_wp))
        style = shape_style('fill-opacity="3"')
        call check("Deckkraft wird auf 1 begrenzt", style%fill_opacity == 1.0_wp)
        call parse('<svg viewBox="0 0 10 10" fill="red" stroke="blue"><g opacity="0.5" color="#abcdef"><rect width="1" ' // &
                   'height="1" stroke-width="2"/></g></svg>')
        call check("Stil erbt von Gruppe zu Form, opacity nicht", error == '' .and. &
                   near1(doc%items(2)%style%opacity, 0.5_wp) .and. doc%items(3)%style%opacity == 1.0_wp .and. &
                   doc%items(3)%style%stroke%kind == SVG_PAINT_RGB .and. doc%items(3)%style%stroke_width == 2.0_wp .and. &
                   near1(doc%items(3)%style%color%rgb(1), 171.0_wp / 255.0_wp))
        call invalid_shape('fill="#12"', "Hexfarbe mit zwei Ziffern")
        call invalid_shape('fill="#ggg"', "Hexfarbe mit falscher Ziffer")
        call invalid_shape('fill="rgb(1,2)"', "rgb mit zwei Werten")
        call invalid_shape('fill="rgb(1,2,3,4)"', "rgb mit vier Werten")
        call invalid_shape('fill="rgba(1,2,3,4)"', "rgba")
        call invalid_shape('fill="hsl(0,0%,0%)"', "hsl")
        call invalid_shape('fill="url(#a)"', "Verlauf")
        call invalid_shape('fill=""', "leere Farbe")
        call invalid_shape('stroke-width="2mm"', "Einheit mm")
        call invalid_shape('stroke-width="-1"', "negative Konturbreite")
        call invalid_shape('stroke-miterlimit="0.5"', "Gehrungsgrenze unter 1")
        call invalid_shape('fill-rule="winding"', "unbekannte Füllregel")
        call invalid_shape('stroke-linecap="arrow"', "unbekanntes Linienende")
        call invalid_shape('stroke-linejoin="arcs"', "unbekannte Linienverbindung")
        call invalid_shape('opacity="x"', "Deckkraft keine Zahl")
        call invalid_shape('style="filter:blur(2px)"', "unbekannte Stileigenschaft")
        call invalid_shape('style="fill"', "style ohne Doppelpunkt")
        call invalid_shape('stroke-dasharray="2"', "Attribut ohne Unterstützung")
        call invalid_shape('class="a"', "Klasse")
    end subroutine colors_and_styles

    ! --- Pfade und Bögen ---

    subroutine paths()
        integer :: i
        real(wp) :: radius_error

        call parse_path('M0 0 L1 1 Z')
        call check("Move, Line, Close", error == '' .and. doc%items(2)%count == 3 .and. &
                   doc%items(2)%commands(1)%kind == SVG_MOVE .and. doc%items(2)%commands(2)%kind == SVG_LINE .and. &
                   doc%items(2)%commands(3)%kind == SVG_CLOSE)
        call parse_path('m1 1 2 2 3 3')
        call check("relatives Move mit folgenden Linien", doc%items(2)%count == 3 .and. &
                   near(doc%items(2)%commands(2)%p(1:2), [3.0_wp, 3.0_wp]) .and. &
                   near(doc%items(2)%commands(3)%p(1:2), [6.0_wp, 6.0_wp]))
        call parse_path('M1 1 H5 V7 h-1 v-1')
        call check("H, V, h, v", near(doc%items(2)%commands(2)%p(1:2), [5.0_wp, 1.0_wp]) .and. &
                   near(doc%items(2)%commands(3)%p(1:2), [5.0_wp, 7.0_wp]) .and. &
                   near(doc%items(2)%commands(5)%p(1:2), [4.0_wp, 6.0_wp]))
        call parse_path('M0 0 Q3 0 3 3')
        call check("quadratisch wird kubisch", doc%items(2)%commands(2)%kind == SVG_CUBIC .and. &
                   near(doc%items(2)%commands(2)%p, [2.0_wp, 0.0_wp, 3.0_wp, 1.0_wp, 3.0_wp, 3.0_wp]))
        call parse_path('M0 0 C0 1 1 2 2 2 S4 3 4 2')
        call check("S spiegelt den Stützpunkt", near(doc%items(2)%commands(3)%p(1:2), [3.0_wp, 2.0_wp]))
        call parse_path('M0 0 Q1 1 2 0 T4 0')
        call check("T spiegelt den Stützpunkt", near(doc%items(2)%commands(3)%p(1:2), &
                   [2.0_wp + 2.0_wp / 3.0_wp * ((3.0_wp) - 2.0_wp), 2.0_wp / 3.0_wp * (-1.0_wp)]))
        call parse_path('M0 0 L4 0 L4 4 Z L0 4')
        call check("Befehl nach Close geht vom Startpunkt aus", doc%items(2)%commands(5)%kind == SVG_LINE)
        call parse_path('M0 0 A5 5 0 0 1 5 5')
        call check("Viertelkreis wird in Kubiken von höchstens 45 Grad gerechnet", doc%items(2)%count >= 3 .and. &
                   near(doc%items(2)%commands(doc%items(2)%count)%p(5:6), [5.0_wp, 5.0_wp]))
        radius_error = 0.0_wp
        do i = 2, doc%items(2)%count
            radius_error = max(radius_error, abs(norm2(doc%items(2)%commands(i)%p(5:6) - [0.0_wp, 5.0_wp]) - 5.0_wp))
        end do
        call check("Endpunkte der Kubiken liegen auf dem Kreis", radius_error < 1.0e-9_wp)
        call parse_path('M0 0 A1 1 0 0 1 10 0')
        call check("zu kleine Radien wachsen zum Halbkreis über dem Durchmesser (sweep 1)", &
                   arc_on_circle(doc%items(2), [5.0_wp, 0.0_wp], 5.0_wp) < 1.0e-9_wp .and. &
                   minval([(doc%items(2)%commands(i)%p(6), i=2, doc%items(2)%count)]) < -4.0_wp .and. &
                   maxval([(doc%items(2)%commands(i)%p(6), i=2, doc%items(2)%count)]) < 1.0e-9_wp)
        call parse_path('M0 0 A1 1 0 0 0 10 0')
        call check("sweep 0 läuft auf der anderen Seite", &
                   arc_on_circle(doc%items(2), [5.0_wp, 0.0_wp], 5.0_wp) < 1.0e-9_wp .and. &
                   minval([(doc%items(2)%commands(i)%p(6), i=2, doc%items(2)%count)]) > -1.0e-9_wp)
        call parse_path('M0 0 A0 5 0 0 1 10 0')
        call check("Radius 0 ergibt eine Gerade", doc%items(2)%commands(2)%kind == SVG_LINE)
        call parse_path('M3 3 A5 5 0 0 1 3 3')
        call check("Bogen mit gleichem Anfang und Ende entfällt", doc%items(2)%count == 1)
        call parse_path('M5 5 5 5')
        call check("Pfad aus gleichen Punkten", error == '')
        call invalid_path('L1 1', "Pfad ohne Move")
        call invalid_path('10 10', "Pfad beginnt mit Zahl")
        call invalid_path('M0 0 L', "Befehl ohne Argumente")
        call invalid_path('M0 0 L1', "Befehl mit halben Argumenten")
        call invalid_path('M0 0 Z L5', "halbes Argument nach Close")
        call invalid_path('M0 0 Z 5 5', "Zahlen nach Close")
        call invalid_path('M0 0 A-1 1 0 0 1 1 1', "negativer Bogenradius")
        call invalid_path('M0 0 A1 1 0 2 0 1 1', "ungültiges Bogen-Flag")
        call invalid_path('M0 0 B1 1', "unbekannter Befehl")
        call invalid_path('M1e', "Exponent ohne Ziffern")
        call invalid_path('M0 0 L1e999 0', "Zahl außerhalb des Bereichs")
        call invalid_path('M0 0' // repeat(' l9e8 0', 1200), "angehäufte relative Koordinaten über 1e12")
    end subroutine paths

    ! --- Grundformen und Elemente ---

    subroutine shapes_and_elements()
        call parse('<svg viewBox="0 0 10 10"><rect x="1" y="2" width="3" height="4"/></svg>')
        call check("Rechteck: Move, drei Linien, Close", doc%count == 3 .and. doc%items(2)%count == 5 .and. &
                   near(doc%items(2)%commands(3)%p(1:2), [4.0_wp, 6.0_wp]))
        call parse('<svg viewBox="0 0 10 10"><rect width="4" height="4" rx="1"/></svg>')
        call check("Rechteck mit Rundung hat Kurven; ry folgt rx", doc%items(2)%count > 5 .and. &
                   doc%items(2)%commands(3)%kind == SVG_CUBIC)
        call parse('<svg viewBox="0 0 10 10"><rect width="4" height="4" rx="9" ry="9"/></svg>')
        call check("Rundung wird auf die halbe Seite begrenzt", error == '')
        call parse('<svg viewBox="0 0 10 10"><rect width="0" height="4"/><circle r="0"/><polygon points=""/></svg>')
        call check("leere Formen entfallen", error == '' .and. doc%count == 2)
        call parse('<svg viewBox="0 0 10 10"><circle cx="5" cy="5" r="2"/></svg>')
        call check("Kreis: Move, Bögen, Close", doc%items(2)%count >= 6 .and. doc%items(2)%commands(1)%kind == SVG_MOVE .and. &
                   near(doc%items(2)%commands(1)%p(1:2), [7.0_wp, 5.0_wp]) .and. &
                   doc%items(2)%commands(doc%items(2)%count)%kind == SVG_CLOSE)
        call parse('<svg viewBox="0 0 10 10"><ellipse cx="5" cy="5" rx="4" ry="2"/></svg>')
        call check("Ellipse", error == '' .and. near(doc%items(2)%commands(1)%p(1:2), [9.0_wp, 5.0_wp]))
        call parse('<svg viewBox="0 0 10 10"><line x1="1" y1="2" x2="3" y2="4"/></svg>')
        call check("Linie", doc%items(2)%count == 2 .and. near(doc%items(2)%commands(2)%p(1:2), [3.0_wp, 4.0_wp]))
        call parse('<svg viewBox="0 0 10 10"><polygon points="0,0 10,0 10,10"/><polyline points="1 2 3 4"/></svg>')
        call check("Vieleck geschlossen, Linienzug offen", doc%items(2)%count == 4 .and. &
                   doc%items(2)%commands(4)%kind == SVG_CLOSE .and. doc%items(3)%count == 2)
        call invalid_shape_element('<polygon points="0 0 1"/>', "ungerade Punktzahl")
        call invalid_shape_element('<polygon points="0 0 a b"/>', "Buchstaben als Punkte")
        call invalid_shape_element('<rect width="-1" height="1"/>', "negative Breite")
        call invalid_shape_element('<rect width="1" height="1" rx="-1"/>', "negativer Rechteckradius")
        call invalid_shape_element('<circle r="-1"/>', "negativer Kreisradius")
        call invalid_shape_element('<rect width="50%" height="1"/>', "Prozent als Länge")
        call invalid_shape_element('<rect width="1" height="1" bogus="1"/>', "unbekanntes Attribut")
        call invalid_shape_element('<path width="1" d="M0 0"/>', "Attribut eines anderen Elements")
        call invalid_shape_element('<filter/>', "Filter")
        call invalid_shape_element('<text>a</text>', "Text")
        call invalid_shape_element('<defs/>', "defs")
        call invalid_shape_element('<use/>', "use")
        call invalid_shape_element('<svg/>', "verschachtelte svg")
        call invalid_shape_element('<rect width="1" height="1"><title>t</title></rect>', "Kind einer Form")
        call invalid_shape_element('<title><g/></title>', "Kind von title")
        call invalid_shape_element('hallo', "Text im Wurzelelement")
        call parse('<svg viewBox="0 0 10 10"><title>Name</title><desc>a &amp; b &lt; c</desc><g><title>x</title></g></svg>')
        call check("title und desc tragen Text", error == '' .and. doc%count == 4)
        call parse('<svg viewBox="0 0 10 10"><g opacity="0.5"/></svg>')
        call check("leere Gruppe bleibt als Paar", doc%count == 4 .and. doc%items(2)%kind == SVG_GROUP_BEGIN .and. &
                   doc%items(3)%kind == SVG_GROUP_END)
        call invalid('<g viewBox="0 0 10 10"/>', "Wurzel nicht svg")
        call invalid('<svg viewBox="0 0 10 10"/><svg viewBox="0 0 10 10"/>', "zwei Wurzeln")
        call invalid('<svg viewBox="0 0 10 10"><g></svg>', "Tag-Verschachtelung")
        call invalid('<svg viewBox="0 0 10 10"><g></h></svg>', "falsches End-Tag")
        call invalid('<svg viewBox="0 0 10 10"></svg></svg>', "überzähliges End-Tag")
        call invalid('', "leere Quelle")
        call invalid('   ', "nur Leerraum")
        call invalid('text', "nur Text")
    end subroutine shapes_and_elements

    ! --- XML und Namensräume ---

    subroutine xml_and_namespaces()
        call parse('<?xml version="1.0" encoding="UTF-8" standalone="no"?>' // achar(13) // achar(10) // &
                   '<!-- Kommentar --><svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" ' // &
                   'xml:space="preserve" viewBox="0 0 10 10"><rect width="1" height="1"/></svg>')
        call check("Deklaration, Kommentar, Namensraum und xml:space", error == '' .and. doc%ready .and. doc%count == 3)
        call parse(char(239) // char(187) // char(191) // '<svg viewBox="0 0 10 10"/>')
        call check("Byte-Reihenfolge-Marke", error == '' .and. doc%ready)
        call parse('<svg:svg xmlns:svg="http://www.w3.org/2000/svg" viewBox="0 0 10 10"><svg:rect width="1" height="1"/>' // &
                   '</svg:svg>')
        call check("Elemente mit Namensraumvorsilbe", error == '' .and. doc%count == 3)
        call parse('<svg viewBox="0 0 10 10"><desc><![CDATA[a < b]]></desc><rect width="1" height="1" fill="&#35;f00"/></svg>')
        call check("CDATA und Zeichenreferenz in Attributen", error == '' .and. doc%items(2)%style%fill%rgb(1) == 1.0_wp)
        call parse('<svg viewBox="0 0 10 10"' // achar(10) // 'width="20"' // achar(9) // 'height="20"/>')
        call check("Zeilenumbruch und Tabulator zwischen Attributen", error == '' .and. doc%natural_size(1) == 20.0_wp)
        call invalid('<svg xmlns="http://example.com/other" viewBox="0 0 10 10"/>', "falscher Namensraum")
        call invalid('<svg xmlns:i="http://example.com/i" i:label="x" viewBox="0 0 10 10"/>', "Attribut eines fremden Namensraums")
        call invalid('<svg xmlns:s="http://example.com/s" viewBox="0 0 10 10"><s:namedview/></svg>', &
                     "Element eines fremden Namensraums")
        call invalid('<svg viewBox="0 0 10 10"><x:rect xmlns:x="http://example.com/x"/></svg>', "Element mit fremder Vorsilbe")
        call invalid('<svg viewBox="0 0 10 10"><p:rect/></svg>', "Vorsilbe ohne Namensraum")
        call invalid('<!DOCTYPE svg><svg viewBox="0 0 10 10"/>', "DTD")
        call invalid('<!DOCTYPE svg [<!ENTITY a "b">]><svg viewBox="0 0 10 10"/>', "Entity-Deklaration")
        call invalid('<svg viewBox="0 0 10 10" viewBox="0 0 1 1"/>', "doppelte Attribute")
        call invalid('<svg viewBox="0 0 10 10"><rect width="1&bogus;"/></svg>', "unbekannte Entity")
        call invalid('<svg viewBox="0 0 10 10"><rect width="1"/ ></svg>', "Schrägstrich ohne Spitzklammer")
        call invalid('<svg viewBox=0 0 10 10/>', "Attribut ohne Anführungszeichen")
        call invalid('<svg viewBox="0 0 10 10"><!-- offen </svg>', "offener Kommentar")
        call invalid('<svg viewBox="0 0 10 10"><rect width="' // char(1) // '"/></svg>', "Steuerzeichen")
        call invalid('<svg viewBox="0 0 10 10"><rect width="' // char(255) // '"/></svg>', "ungültiges UTF-8")
    end subroutine xml_and_namespaces

    ! --- Grenzen ---

    subroutine limits()
        character(len=:), allocatable :: text
        integer :: i

        text = '<svg viewBox="0 0 10 10">'
        do i = 1, 31
            text = text // '<g>'
        end do
        do i = 1, 31
            text = text // '</g>'
        end do
        call parse(text // '</svg>')
        call check("32 Ebenen sind erlaubt", error == '')
        text = '<svg viewBox="0 0 10 10">'
        do i = 1, 32
            text = text // '<g>'
        end do
        do i = 1, 32
            text = text // '</g>'
        end do
        call invalid(text // '</svg>', "33 Ebenen")
        text = '<svg viewBox="0 0 10 10">'
        do i = 1, 1023
            text = text // '<rect width="1" height="1"/>'
        end do
        call parse(text // '</svg>')
        call check("viele Formen", error == '' .and. doc%count == 1025)
        text = '<svg viewBox="0 0 10 10">'
        do i = 1, 2047
            text = text // '<rect width="1" height="1"/>'
        end do
        call invalid(text // '</svg>', "mehr als 2048 Einträge")
        text = '<svg viewBox="0 0 10 10"><path d="M0 0' // repeat(' L1 1', 8191) // '"/></svg>'
        call parse(text)
        call check("8192 Befehle in einem Pfad", error == '' .and. doc%items(2)%count == 8192)
        text = '<svg viewBox="0 0 10 10"><path d="M0 0' // repeat(' L1 1', 8192) // '"/></svg>'
        call invalid(text, "8193 Befehle in einem Pfad")
        text = '<svg viewBox="0 0 10 10">'
        do i = 1, 9
            text = text // '<path d="M0 0' // repeat(' L1 1', 7999) // '"/>'
        end do
        call invalid(text // '</svg>', "mehr als 65536 Befehle im Dokument")
        text = '<svg viewBox="0 0 10 10"><desc>' // repeat('a', SVG_MAX_BYTES) // '</desc></svg>'
        call invalid(text, "Quelle über 1 MiB")
        call svg_load('assets/svg/does-not-exist.svg', doc, error)
        call check("fehlende Datei", len(error) > 0 .and. .not. doc%ready)
    end subroutine limits

    ! --- Abflachen und Matrix der Zeichenfläche ---

    subroutine flattening_and_viewport()
        type(svg_polyline) :: poly
        real(wp) :: m(2, 3), area, deviation
        integer :: k

        call parse('<svg viewBox="0 0 10 10"><rect x="1" y="2" width="3" height="4"/></svg>')
        call svg_flatten(doc%items(2), 0.1_wp, poly, error)
        call check("Rechteck abgeflacht: ein geschlossener Teilpfad mit vier Punkten", error == '' .and. poly%contours == 1 &
                   .and. poly%count == 4 .and. poly%closed(1))
        call check("Fläche des Rechtecks", abs(abs(polygon_area(poly, 1)) - 12.0_wp) < 1.0e-12_wp)
        call parse('<svg viewBox="0 0 20 20"><circle cx="10" cy="10" r="5"/></svg>')
        call svg_flatten(doc%items(2), 0.01_wp, poly, error)
        area = abs(polygon_area(poly, 1))
        call check("Kreisfläche bis auf die Toleranz", error == '' .and. abs(area - PI * 25.0_wp) < 0.3_wp .and. &
                   area < PI * 25.0_wp)
        deviation = 0.0_wp
        do k = 1, poly%count
            deviation = max(deviation, abs(norm2(poly%p(:, k) - [10.0_wp, 10.0_wp]) - 5.0_wp))
        end do
        call check("Punkte des Kreises liegen auf dem Kreis", deviation < 0.01_wp)
        call svg_flatten(doc%items(2), 1.0e-9_wp, poly, error)
        call check("Abflachen mit absurd kleiner Toleranz meldet einen Fehler", len(error) > 0)
        error = ''
        call parse_path('M0 0 L10 0 L10 10 L0 10 L0 0 Z')
        call svg_flatten(doc%items(2), 0.1_wp, poly, error)
        call check("Schlusspunkt auf dem Startpunkt entfällt", poly%count == 4 .and. poly%closed(1))
        call parse_path('M0 0 L4 0 L4 4 Z L0 4 M7 7 L8 8')
        call svg_flatten(doc%items(2), 0.1_wp, poly, error)
        call check("Teilpfade: nach Close und nach Move neu", poly%contours == 3 .and. .not. poly%closed(3) .and. &
                   near(poly%p(:, poly%first(2)), [0.0_wp, 0.0_wp]))
        call parse('<svg viewBox="0 0 10 10"><path d="M5 5"/><line x1="1" y1="1" x2="1" y2="1"/></svg>')
        call svg_flatten(doc%items(2), 0.1_wp, poly, error)
        call check("einzelner Punkt", error == '' .and. poly%count == 1)

        call parse('<svg viewBox="0 0 10 10"/>')
        m = svg_viewport_matrix(doc, 20.0_wp, 10.0_wp)
        call check("meet: Maßstab 1, mittig", near(m, reshape([1.0_wp, 0.0_wp, 0.0_wp, 1.0_wp, 5.0_wp, 0.0_wp], [2, 3])))
        call parse('<svg viewBox="0 0 10 10" preserveAspectRatio="xMinYMin meet"/>')
        m = svg_viewport_matrix(doc, 20.0_wp, 10.0_wp)
        call check("xMinYMin: links", near(m(:, 3), [0.0_wp, 0.0_wp]))
        call parse('<svg viewBox="0 0 10 10" preserveAspectRatio="xMaxYMax meet"/>')
        m = svg_viewport_matrix(doc, 20.0_wp, 10.0_wp)
        call check("xMaxYMax: rechts", near(m(:, 3), [10.0_wp, 0.0_wp]))
        call parse('<svg viewBox="0 0 10 10" preserveAspectRatio="xMidYMid slice"/>')
        m = svg_viewport_matrix(doc, 20.0_wp, 10.0_wp)
        call check("slice füllt die Fläche", near(m, reshape([2.0_wp, 0.0_wp, 0.0_wp, 2.0_wp, 0.0_wp, -5.0_wp], [2, 3])))
        call parse('<svg viewBox="0 0 10 10" preserveAspectRatio="none"/>')
        m = svg_viewport_matrix(doc, 20.0_wp, 10.0_wp)
        call check("none streckt je Achse", near(m, reshape([2.0_wp, 0.0_wp, 0.0_wp, 1.0_wp, 0.0_wp, 0.0_wp], [2, 3])))
        call parse('<svg viewBox="-5 -5 10 10"/>')
        m = svg_viewport_matrix(doc, 10.0_wp, 10.0_wp)
        call check("viewBox mit negativem Ursprung", near(svg_apply(m, [-5.0_wp, -5.0_wp]), [0.0_wp, 0.0_wp]) .and. &
                   near(svg_apply(m, [5.0_wp, 5.0_wp]), [10.0_wp, 10.0_wp]))
        call parse('<svg width="48" height="32" viewBox="0 0 24 16"/>')
        call check("natürliche Größe aus width und height", near(doc%natural_size, [48.0_wp, 32.0_wp]))
        call parse('<svg width="100%" viewBox="0 0 24 16"/>')
        call check("width in Prozent bei vorhandener viewBox stört nicht", error == '' .and. &
                   near(doc%natural_size, [24.0_wp, 16.0_wp]))
        call parse('<svg width="12" height="9"/>')
        call check("ohne viewBox bestimmen width und height die Fläche", near(doc%view, [0.0_wp, 0.0_wp, 12.0_wp, 9.0_wp]))
        call invalid('<svg/>', "weder viewBox noch Größe")
        call invalid('<svg width="12"/>', "nur width")
        call invalid('<svg viewBox="0 0 0 10"/>', "leere viewBox")
        call invalid('<svg viewBox="0 0 10"/>', "viewBox mit drei Zahlen")
        call invalid('<svg viewBox="0 0 10 10" preserveAspectRatio="xMidYMid foo"/>', "unbekanntes preserveAspectRatio")
    end subroutine flattening_and_viewport

    ! --- 31 Prüfungen vom Text bis zum Bildpunkt ---

    subroutine reference_pictures()
        character(len=:), allocatable :: xml
        integer :: i, x, y, area

        call render('<rect x="2" y="2" width="6" height="6" fill="currentColor"/>', 10, 10)
        call check("currentColor", all(rgba(5, 5) == [18, 52, 86, 255]))
        call check("transparenter Hintergrund", alpha(1, 1) == 0)
        area = 0
        do y = 1, 10
            do x = 1, 10
                area = area + alpha(x, y)
            end do
        end do
        call check("exakte Rechteckfläche", area == 36 * 255)
        call render('<g opacity="0.5"><rect width="8" height="8" fill="red"/>' // &
                    '<rect x="4" width="6" height="8" fill="red"/></g>', 10, 10)
        call check("Gruppen-Opacity wird erst nach der Überlagerung angewandt", alpha(6, 4) == 128 .and. alpha(2, 4) == 128)
        call render('<rect width="10" height="10" fill="blue"/>' // &
                    '<rect width="10" height="10" fill="red" opacity="0.5"/>', 10, 10)
        call check("Source-over und Form-Opacity", all(rgba(5, 5) == [128, 0, 128, 255]))
        call render('<path fill-rule="evenodd" d="M0 0H10V10H0Z M3 3H7V7H3Z"/>', 10, 10)
        call check("evenodd-Loch", alpha(2, 2) == 255 .and. alpha(5, 5) == 0)
        call render('<path fill-rule="nonzero" d="M0 0H10V10H0Z M3 3H7V7H3Z"/>', 10, 10)
        call check("nonzero-Füllregel bei gleichgerichteten Konturen", alpha(5, 5) == 255)
        call render('<g transform="translate(2 1)"><rect width="2" height="2" transform="scale(2)"/></g>', 10, 10)
        call check("Reihenfolge verschachtelter Transformationen", alpha(3, 2) == 255 .and. alpha(2, 2) == 0 .and. alpha(7, 2) == 0)
        call render('<rect width="10" height="10" fill="blue" style="fill:#f00;fill-opacity:0.5"/>', 10, 10)
        call check("Inline-Style überschreibt Präsentationsattribute", all(rgba(5, 5) == [255, 0, 0, 128]))
        call render('<rect width="10" height="10" fill="#1238"/>', 10, 10)
        call check("RGBA-Hexfarbe", all(rgba(5, 5) == [17, 34, 51, 136]))
        call render('<rect width="10" height="10" fill="rgb(100%,0%,50%)"/>', 10, 10)
        call check("RGB-Prozentfarbe", all(rgba(5, 5) == [255, 0, 128, 255]))
        call render('<g color="#abcdef"><circle cx="5" cy="5" r="4" fill="currentColor"/></g>', 10, 10)
        call check("vererbtes color", all(rgba(5, 5) == [171, 205, 239, 255]))
        call render('<path d="M9 5A4 4 0 011 5A4 4 0 019 5Z"/>', 10, 10)
        area = 0
        do y = 1, 10
            do x = 1, 10
                area = area + alpha(x, y)
            end do
        end do
        call check("Bogenfläche und aneinanderliegende Bogen-Flags", abs(real(area, wp) / 255.0_wp - PI * 16.0_wp) < 1.5_wp)
        call render('<path d="m2 2 6 0 v6 h-6 z"/>', 10, 10)
        call check("relative und wiederholte Pfadargumente", alpha(5, 5) == 255 .and. alpha(1, 1) == 0)
        call render('<path d="M1 5Q3 1 5 5T9 5 C9 9 5 9 5 5 S1 1 1 5Z"/>', 64, 64)
        call check("quadratische/kubische und glatte Bézierkurven", any(pixels(4, :, :) /= 0))
        call render('<line x1="3" y1="5" x2="7" y2="5" stroke="red" stroke-width="2"/>', 10, 10)
        call check("butt-Linienende", alpha(2, 5) == 0 .and. alpha(4, 5) == 255)
        call render('<line x1="3" y1="5" x2="7" y2="5" stroke="red" stroke-width="2" stroke-linecap="square"/>', 10, 10)
        call check("square-Linienende", alpha(3, 5) == 255 .and. alpha(8, 5) == 255)
        call render('<line x1="3" y1="5" x2="7" y2="5" stroke="red" stroke-width="2" stroke-linecap="round"/>', 10, 10)
        call check("round-Linienende mit Kantenglättung", alpha(3, 5) > 0 .and. alpha(3, 5) < 255)
        call render('<path d="M2 2H6V8" fill="none" stroke="red" stroke-width="4" stroke-linejoin="miter"/>', 10, 10)
        call check("Miter-Verbindung außen", alpha(8, 1) == 255)
        call render('<path d="M2 2H6V8" fill="none" stroke="red" stroke-width="4" stroke-linejoin="bevel"/>', 10, 10)
        call check("Bevel schneidet die äußere Ecke ab", alpha(8, 1) == 0)
        call svg_parse('<svg viewBox="-5 -5 10 10"><rect x="-5" y="-5" width="10" height="10"/></svg>', doc, error)
        call check("negativer viewBox-Ursprung", error == '')
        call svg_render_reference(doc, 20, 10, 0, pixels, error)
        call check("viewBox-Rasterung", error == '')
        call check("meet erhält das Seitenverhältnis", alpha(2, 5) == 0 .and. alpha(7, 5) == 255 .and. alpha(19, 5) == 0)
        call svg_parse('<svg viewBox="0 0 10 10" preserveAspectRatio="none"><rect width="10" height="10"/></svg>', doc, error)
        call svg_render_reference(doc, 20, 10, 0, pixels, error)
        call check("preserveAspectRatio none", alpha(2, 5) == 255 .and. alpha(19, 5) == 255)
        call svg_render_reference(doc, 0, 10, 0, pixels, error)
        call check("Rastergröße null", len(error) > 0)
        call invalid('<svg viewBox="0 0 10 10"><filter/></svg>', "Filter")
        call invalid('<svg viewBox="0 0 10 10"><path d="M0 0L1 1" stroke-dasharray="2"/></svg>', "unbekannte Attribute")
        call invalid('<svg viewBox="0 0 10 10"><rect style="filter:blur(2px)"/></svg>', "unbekannte Stile")
        call invalid('<svg viewBox="0 0 10 10"><path d="L1 1"/></svg>', "fehlendes Move")
        call invalid('<svg viewBox="0 0 10 10"><path d="M0 0A1 1 0 2 0 1 1"/></svg>', "ungültiges Bogen-Flag")
        call invalid('<svg viewBox="0 0 10 10"><rect width="1e999"/></svg>', "Zahlenüberlauf")
        call invalid('<svg viewBox="0 0 10 10"><g></svg>', "Tag-Verschachtelung")
        call invalid('<svg viewBox="0 0 10 10" viewBox="0 0 1 1"/>', "doppelte Attribute")
        call invalid('<!DOCTYPE svg><svg viewBox="0 0 10 10"/>', "DTD")
        call invalid('<svg viewBox="0 0 0 10"/>', "leerer viewBox")
        xml = '<svg viewBox="0 0 10 10"><path d="M0 0H10V10Z"/></svg>'
        do i = 1, len(xml) - 1
            call svg_parse(xml(:i), doc, error)
            call check("abgeschnittenes XML", len(error) > 0 .and. .not. doc%ready)
        end do
    end subroutine reference_pictures

    ! --- Eine ganze Datei ---

    subroutine sample_file()
        integer :: x, y
        logical :: found

        call svg_load('assets/svg/test.svg', doc, error)
        call check("Prüfdatei laden", error == '' .and. doc%ready)
        call check("Prüfdatei: Größe und Einträge", near(doc%natural_size, [48.0_wp, 32.0_wp]) .and. doc%count == 10 .and. &
                   doc%items(1)%kind == SVG_GROUP_BEGIN .and. doc%items(10)%kind == SVG_GROUP_END)
        call svg_render_reference(doc, 48, 32, int(z'FF8800'), pixels, error)
        call check("Prüfdatei rastern", error == '')
        call check("Prüfdatei: Kreis blau", all(abs(rgba(13, 17) - [30, 90, 200, 255]) <= 1))
        call check("Prüfdatei: Ecke außerhalb des runden Rechtecks leer", alpha(1, 1) == 0)
        call check("Prüfdatei: Gruppe halb deckend über dem Hintergrund", all(abs(rgba(28, 10) - [255, 126, 115, 255]) <= 1))
        found = .false.
        do y = 20, 32
            do x = 1, 48
                if (all(rgba(x, y) == [255, 136, 0, 255])) found = .true.
            end do
        end do
        call check("Prüfdatei: Strich in der Farbe für currentColor", found)
    end subroutine sample_file

    ! --- Hilfen ---

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
        if (allocated(error)) then
            if (len(error) > 0) print '(2a)', "  Meldung: ", error
        end if
    end subroutine check

    ! Liest <svg viewBox="0 0 10 10">body</svg> in doc.
    subroutine parse(source)
        character(len=*), intent(in) :: source

        call svg_parse(source, doc, error)
    end subroutine parse

    subroutine parse_path(d)
        character(len=*), intent(in) :: d

        call svg_parse('<svg viewBox="0 0 10 10"><path d="' // d // '"/></svg>', doc, error)
    end subroutine parse_path

    subroutine invalid_path(d, label)
        character(len=*), intent(in) :: d, label

        call parse_path(d)
        call check("ungültig: " // label, len(error) > 0 .and. .not. doc%ready)
    end subroutine invalid_path

    ! Ein Rechteck mit den gegebenen Attributen.
    subroutine invalid_shape(attributes, label)
        character(len=*), intent(in) :: attributes, label

        call svg_parse('<svg viewBox="0 0 10 10"><rect width="1" height="1" ' // attributes // '/></svg>', doc, error)
        call check("ungültig: " // label, len(error) > 0 .and. .not. doc%ready)
    end subroutine invalid_shape

    ! Ein Element (ganzer Text) im Wurzelelement.
    subroutine invalid_shape_element(element, label)
        character(len=*), intent(in) :: element, label

        call svg_parse('<svg viewBox="0 0 10 10">' // element // '</svg>', doc, error)
        call check("ungültig: " // label, len(error) > 0 .and. .not. doc%ready)
    end subroutine invalid_shape_element

    subroutine invalid(source, label)
        character(len=*), intent(in) :: source, label

        call svg_parse(source, doc, error)
        call check("ungültig: " // label, len(error) > 0 .and. .not. doc%ready)
        call check("ungültige Meldung beginnt mit SVG", index(error, 'SVG') == 1)
    end subroutine invalid

    function item_matrix(attributes) result(m)
        character(len=*), intent(in) :: attributes
        real(wp) :: m(2, 3)

        call svg_parse('<svg viewBox="0 0 10 10"><rect width="1" height="1" ' // attributes // '/></svg>', doc, error)
        m = 0.0_wp
        call check("Transformation lesen: " // attributes, error == '')
        if (error == '') m = doc%items(2)%transform
    end function item_matrix

    function shape_style(attributes) result(style)
        character(len=*), intent(in) :: attributes
        type(svg_style) :: style

        call svg_parse('<svg viewBox="0 0 10 10"><rect width="1" height="1" ' // attributes // '/></svg>', doc, error)
        call check("Stil lesen: " // attributes, error == '')
        if (error == '') style = doc%items(2)%style
    end function shape_style

    subroutine render(body, width, height)
        character(len=*), intent(in) :: body
        integer, intent(in) :: width, height

        call svg_parse('<svg viewBox="0 0 10 10">' // body // '</svg>', doc, error)
        call check("Dokument lesen", error == '')
        call svg_render_reference(doc, width, height, int(z'123456'), pixels, error)
        call check("Dokument rastern", error == '')
    end subroutine render

    function rgba(x, y) result(value)
        integer, intent(in) :: x, y
        integer :: value(4)

        value = pixels(:, x, y)
    end function rgba

    integer function alpha(x, y)
        integer, intent(in) :: x, y

        alpha = pixels(4, x, y)
    end function alpha

    ! Vorzeichenbehaftete Fläche des Teilpfads k (Schnürsenkelformel).
    function polygon_area(poly, k) result(area)
        type(svg_polyline), intent(in) :: poly
        integer, intent(in) :: k
        real(wp) :: area
        integer :: i, j

        area = 0.0_wp
        j = poly%last(k)
        do i = poly%first(k), poly%last(k)
            area = area + (poly%p(1, j) * poly%p(2, i) - poly%p(1, i) * poly%p(2, j)) / 2.0_wp
            j = i
        end do
    end function polygon_area

    ! Größte Abweichung der Endpunkte aller Kurven der Form vom Kreis um center mit radius.
    function arc_on_circle(item, center, radius) result(deviation)
        type(svg_item), intent(in) :: item
        real(wp), intent(in) :: center(2), radius
        real(wp) :: deviation
        integer :: i

        deviation = 0.0_wp
        do i = 2, item%count
            deviation = max(deviation, abs(norm2(item%commands(i)%p(5:6) - center) - radius))
        end do
    end function arc_on_circle

    logical function near1(a, b) result(close)
        real(wp), intent(in) :: a, b

        close = abs(a - b) < 1.0e-9_wp
    end function near1

    logical function near(a, b) result(close)
        real(wp), intent(in) :: a(..), b(..)

        select rank (a)
        rank (1)
            select rank (b)
            rank (1)
                close = size(a) == size(b)
                if (close) close = all(abs(a - b) < 1.0e-9_wp)
            rank default
                close = .false.
            end select
        rank (2)
            select rank (b)
            rank (2)
                close = all(shape(a) == shape(b))
                if (close) close = all(abs(a - b) < 1.0e-9_wp)
            rank default
                close = .false.
            end select
        rank default
            close = .false.
        end select
    end function near

end program svg_check
