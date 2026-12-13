! Area: assets
! Modultest für obj_loader: Sonderfälle der OBJ- und MTL-Syntax an kleinen Texten.
program obj_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use :: meshes, only: mesh_data
    use :: model_source, only: source_part
    use :: obj_loader, only: obj_material, parse_mtl, parse_obj
    implicit none

    character(len=*), parameter :: NL = new_line("a")
    character(len=*), parameter :: SQUARE = &
        "v 0 0 0" // NL // "v 1 0 0" // NL // "v 1 1 0" // NL // "v 0 1 0" // NL

    type(mesh_data) :: mesh
    type(source_part), allocatable :: parts(:)
    type(obj_material), allocatable :: materials(:)
    character(len=:), allocatable :: library, error, problem
    integer :: failures

    failures = 0

    call parse_obj(SQUARE // "f 1 2 3" // NL, mesh, library, parts, error)
    call check("Dreieck: kein Fehler", len(error) == 0)
    call check("Dreieck: drei Vertices, drei Indizes", size(mesh%vertices, 2) == 3 .and. size(mesh%indices) == 3)
    call check("Dreieck: Indizes zählen ab 0", all(mesh%indices == [0_c_int32_t, 1_c_int32_t, 2_c_int32_t]))
    call check("fehlende Normalen werden berechnet (+z)", close_to(mesh%vertices(4:6, 1), [0.0, 0.0, 1.0]))

    call parse_obj(SQUARE // "f 1 2 3 4" // NL, mesh, library, parts, error)
    call check("Viereck: zwei Dreiecke", size(mesh%indices) == 6)
    call check("Viereck: gemeinsame Ecken nur einmal", size(mesh%vertices, 2) == 4)
    call check("Viereck: Fächer (1,2,3) und (1,3,4)", all(mesh%indices == int([0, 1, 2, 0, 2, 3], c_int32_t)))

    call parse_obj(SQUARE // "v 0.5 1.5 0" // NL // "f 1 2 3 5 4" // NL, mesh, library, parts, error)
    call check("Fünfeck: drei Dreiecke", size(mesh%indices) == 9)

    call parse_obj(SQUARE // "f -4 -3 -2" // NL, mesh, library, parts, error)
    call check("negative Indizes zählen vom Ende", len(error) == 0 .and. close_to(mesh%vertices(1:3, 3), [1.0, 1.0, 0.0]))

    call parse_obj(SQUARE // "vt 0.25 0.75" // NL // "vn 0 0 -1" // NL // "f 1/1/1 2/1/1 3/1/1" // NL, &
                   mesh, library, parts, error)
    call check("v/vt/vn: Normale übernommen", close_to(mesh%vertices(4:6, 1), [0.0, 0.0, -1.0]))
    call check("v/vt/vn: v wird gespiegelt (Ursprung oben)", close_to(mesh%vertices(7:8, 1), [0.25, 0.25]))

    call parse_obj(SQUARE // "vn 0 1 0" // NL // "f 1//1 2//1 3//1" // NL, mesh, library, parts, error)
    call check("v//vn: ohne Texturkoordinate", len(error) == 0 .and. close_to(mesh%vertices(7:8, 1), [0.0, 0.0]))

    call parse_obj(SQUARE // "vt 0 0" // NL // "vt 1 1" // NL // "f 1/1 2/1 3/1" // NL // "f 1/2 3/2 4/2" // NL, &
                   mesh, library, parts, error)
    call check("gleiche Position mit anderer Texturkoordinate ergibt eigenen Vertex", size(mesh%vertices, 2) == 6)

    call parse_obj("# Kommentar" // NL // NL // "  v 0 0 0   # am Zeilenende" // achar(13) // NL // &
                   achar(9) // "v 1 0 0" // achar(13) // NL // "v 0 1 0" // achar(13) // NL // &
                   "f 1 2 3" // achar(13) // NL, mesh, library, parts, error)
    call check("Kommentare, Leerzeilen, Tabulatoren und Windows-Zeilenenden", len(error) == 0 .and. size(mesh%indices) == 3)

    call parse_obj(SQUARE // "f 1 2 3", mesh, library, parts, error)
    call check("letzte Zeile ohne Zeilenende", len(error) == 0 .and. size(mesh%indices) == 3)

    call parse_obj("mtllib mein material.mtl" // NL // SQUARE // "usemtl Holz" // NL // "f 1 2 3" // NL // &
                   "usemtl Stein" // NL // "f 1 3 4" // NL // "usemtl Holz" // NL // "f 2 3 4" // NL // &
                   "usemtl Unbenutzt" // NL, mesh, library, parts, error)
    call check("mtllib mit Leerzeichen im Namen", library == "mein material.mtl")
    call check("zwei Materialien mit Flächen ergeben zwei Teile", size(parts) == 2)
    call check("Teile in der Reihenfolge des ersten Auftretens", parts(1)%material == "Holz" .and. parts(2)%material == "Stein")
    call check("Holz: zwei Dreiecke am Anfang", parts(1)%first_index == 0 .and. parts(1)%index_count == 6)
    call check("Stein: ein Dreieck dahinter", parts(2)%first_index == 6 .and. parts(2)%index_count == 3)
    call check("Dreiecke sind nach Material sortiert", all(mesh%indices == int([0, 1, 2, 1, 2, 3, 0, 2, 3], c_int32_t)))

    call parse_obj(SQUARE // "f 1 2 3" // NL // "usemtl Holz" // NL // "f 1 3 4" // NL, mesh, library, parts, error)
    call check("Flächen vor dem ersten usemtl bilden einen Teil ohne Namen", &
               size(parts) == 2 .and. len(parts(1)%material) == 0 .and. parts(2)%material == "Holz")

    call parse_obj(SQUARE // "f 1 2 9" // NL, mesh, library, parts, error)
    call check("Index außerhalb: Fehler mit Zeilennummer", index(error, "Zeile 5") == 1)
    call parse_obj(SQUARE // "f 1 2 0" // NL, mesh, library, parts, error)
    call check("Index 0: Fehler", len(error) > 0)
    call parse_obj(SQUARE // "f 1 2" // NL, mesh, library, parts, error)
    call check("Fläche mit zwei Ecken: Fehler", len(error) > 0)
    call parse_obj(SQUARE // "f 1 2 x" // NL, mesh, library, parts, error)
    call check("Buchstabe statt Index: Fehler", len(error) > 0)
    call parse_obj("v 1 2" // NL, mesh, library, parts, error)
    call check("Position mit zwei Zahlen: Fehler", index(error, "Zeile 1") == 1)
    call parse_obj("", mesh, library, parts, error)
    call check("leere Datei: Fehler", len(error) > 0)
    call parse_obj(SQUARE, mesh, library, parts, error)
    call check("Datei ohne Flächen: Fehler", len(error) > 0)

    call parse_mtl("newmtl Holz" // NL // "Kd 0.5 0.25 1" // NL // "map_Kd -s 1 1 1 holz.png" // NL // &
                   "newmtl Glas" // NL // "Kd 0 0 1" // NL // "d 0.25" // NL // &
                   "newmtl Folie" // NL // "Tr 0.25" // NL, materials)
    call check("MTL: drei Materialien", size(materials) == 3)
    call check("MTL: Namen in Dateireihenfolge", materials(1)%name == "Holz" .and. materials(3)%name == "Folie")
    call check("MTL: Textur ohne Optionen davor", materials(1)%texture == "holz.png")
    call check("MTL: Grundfarbe", close_to(materials(1)%base_color, [0.5, 0.25, 1.0]))
    call check("MTL: ohne d deckend", close_to([materials(1)%opacity], [1.0]))
    call check("MTL: d ist die Deckkraft", close_to([materials(2)%opacity], [0.25]) .and. len(materials(2)%texture) == 0)
    call check("MTL: Tr ist die Durchsichtigkeit", close_to([materials(3)%opacity], [0.75]))
    call parse_mtl("newmtl Glanz" // NL // "Ns 250" // NL // "newmtl Stumpf" // NL // "Ns 0" // NL // &
                   "newmtl Chrom" // NL // "Pr 0.2" // NL // "Pm 1.0" // NL // "Ns 900" // NL // &
                   "newmtl Lampe" // NL // "Ke 2 1 0.5" // NL // "map_Bump -bm 1.0 kacheln.png" // NL, materials)
    call check("MTL: Ns 250 entspricht Rauheit 0,5", close_to([materials(1)%roughness], [0.5]))
    call check("MTL: Ns 0 ist ganz stumpf", close_to([materials(2)%roughness], [1.0]))
    call check("MTL: Pr geht Ns vor, auch wenn Ns später kommt", close_to([materials(3)%roughness], [0.2]))
    call check("MTL: Pm ist der Metallanteil", close_to([materials(3)%metallic], [1.0]) .and. &
               close_to([materials(1)%metallic], [0.0]))
    call check("MTL: Ke ist das Eigenleuchten", close_to(materials(4)%emissive, [2.0, 1.0, 0.5]))
    call check("MTL: map_Bump nennt die Normalenkarte, Optionen davor zählen nicht", &
               materials(4)%normal_map == "kacheln.png" .and. len(materials(1)%normal_map) == 0)
    call parse_mtl("", materials)
    call check("MTL: leere Datei ergibt keine Materialien", size(materials) == 0)
    ! nan, inf und Überlauf (1e999) sind keine Werte; die Zeile wird übergangen, die Vorgabe bleibt.
    call parse_mtl("newmtl Kaputt" // NL // "Kd 0.5 nan 1" // NL // "Ke inf 0 0" // NL // "d 1e999" // NL // &
                   "Pr -inf" // NL // "Pm nan" // NL // "Ns nan" // NL // "Kd 0.25 0.5 0.75" // NL, materials, problem)
    call check("MTL: nicht endliche Zahlen übergangen", size(materials) == 1)
    call check("MTL: gültige Zeile nach der kaputten gilt", close_to(materials(1)%base_color, [0.25, 0.5, 0.75]))
    call check("MTL: Vorgaben bleiben", close_to(materials(1)%emissive, [0.0, 0.0, 0.0]) .and. &
               close_to([materials(1)%opacity, materials(1)%metallic], [1.0, 0.0]) .and. &
               ieee_is_finite(materials(1)%roughness))
    call check("MTL: Hinweis nennt die erste Zeile", problem == "2: Zahl ohne endlichen Wert, Zeile übergangen")
    call parse_mtl("newmtl Gut" // NL // "Kd 1 1 1" // NL, materials, problem)
    call check("MTL: gültige Datei ohne Hinweis", len(problem) == 0)

    if (failures > 0) then
        print '(a, i0, a)', "obj_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "obj_check: alle Prüfungen bestanden"

contains

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-5_c_float
    end function close_to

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

end program obj_check
