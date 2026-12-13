! Area: gui
! Modultest des Symbolatlas (src/assets/symbol_pages.f90): Symbole werden aus assets/icons/ gelesen und in eine
! Seite je Pixelgröße gerastert. Geprüft werden Lage und Maße der Einträge, Wiederverwendung je Pfad und Größe, dass
! sich Einträge nicht überlappen, das Budget (Seite voll, Zahl der Größen), einfarbige Deckung gegen mehrfarbige
! RGBA-Ablage, die Grenzen der Pixelgröße und die Schattenmaske je Größe (Schattenton).
program symbol_atlas_check
    use, intrinsic :: iso_c_binding, only: c_int8_t
    use :: symbol_pages, only: symbol_entry, symbol_page, symbol_atlas, MAX_SYMBOL_SIZES, SHADE_GREEN, SHADE_BLUE
    implicit none

    integer :: checks = 0, failures = 0
    character(len=*), parameter :: PLAY = "assets/icons/play.svg"
    character(len=*), parameter :: FOLDER = "assets/icons/folder.svg"
    character(len=*), parameter :: STAR = "assets/icons/star.svg"
    character(len=*), parameter :: COLORED = "assets/svg/test.svg"
    character(len=*), parameter :: MONO = "assets/svg/monochrome.svg"
    ! Drei Streifen: volle Stufe, 70 %, 40 % mit id small-mid.
    character(len=*), parameter :: STAGES = "assets/svg/stages.svg"
    ! Überlappende Formen für allgemeine einfarbige SVGs: Source-over bleibt Gesamtdeckung (0,82 und 0,91).
    character(len=*), parameter :: OVERLAP_MIXED = "assets/svg/stages-overlap-mixed.svg"
    character(len=*), parameter :: OVERLAP_SAME = "assets/svg/stages-overlap-same.svg"
    ! Schattenton: dieselben Streifen mit shade-mid und shade-small-mid (Schatten in beiden schwächeren Kanälen) und mit
    ! einem Nebenteil 70 % neben shade-small-mid (bis 20 Bildpunkte Schatten und Nebenteil in Grün).
    character(len=*), parameter :: STAGES_SHADE = "assets/svg/stages-shade.svg"
    character(len=*), parameter :: STAGES_SHADE_MIXED = "assets/svg/stages-shade-mixed.svg"

    call check_sizes()
    call check_reuse()
    call check_placement()
    call check_colored()
    call check_stages()
    call check_shade()
    call check_padding()
    call check_overlap()
    call check_budget()
    call check_size_limit()

    if (failures == 0) then
        write (*, '(a)') "symbol_atlas_check: alle Prüfungen bestanden"
        write (*, '(a,i0)') "  Prüfungen: ", checks
    else
        write (*, '(a,i0,a,i0)') "symbol_atlas_check: ", failures, " von ", checks, " Prüfungen gescheitert"
        error stop 1
    end if

contains

    subroutine expect(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (.not. condition) then
            failures = failures + 1
            write (*, '(2a)') "FEHLER: ", label
        end if
    end subroutine expect

    ! Dieselbe Datei in verschiedenen Größen: eigene Seite, Maße gleich der Pixelgröße, Ausschnitt gültig.
    subroutine check_sizes()
        type(symbol_page) :: page
        type(symbol_entry) :: entry
        character(len=:), allocatable :: error
        logical :: added
        integer :: pixels, i
        integer, parameter :: SIZES(4) = [8, 16, 24, 32]

        do i = 1, size(SIZES)
            pixels = SIZES(i)
            call page%init(pixels)
            call page%add(PLAY, pixels, entry, added, error)
            call expect("Symbol gelesen", len(error) == 0 .and. added)
            call expect("Maße sind die Pixelgröße", entry%width == pixels .and. entry%height == pixels)
            call expect("Ausschnitt innerhalb der Seite", all(entry%uv >= 0.0) .and. all(entry%uv <= 1.0))
            call expect("Ausschnitt hat Ausdehnung", entry%uv(3) > entry%uv(1) .and. entry%uv(4) > entry%uv(2))
            call expect("eigenes Symbol ist einfarbig (halbflacher Satz)", .not. entry%colored)
            call expect("Seite meldet einen geänderten Bereich", entry%width > 0)
        end do
    end subroutine check_sizes

    ! Derselbe Pfad in derselben Seite belegt keinen zweiten Platz.
    subroutine check_reuse()
        type(symbol_page) :: page
        type(symbol_entry) :: first, again
        character(len=:), allocatable :: error
        logical :: added
        integer :: count

        call page%init(24)
        call page%add(PLAY, 24, first, added, error)
        call expect("erstes Play neu", added)
        count = page%count
        call page%add(PLAY, 24, again, added, error)
        call expect("Play wird wiederverwendet", .not. added .and. len(error) == 0)
        call expect("Wiederverwendung ändert die Zahl nicht", page%count == count)
        call expect("Wiederverwendung liefert denselben Ausschnitt", all(first%uv == again%uv))
        call page%add(FOLDER, 24, again, added, error)
        call expect("anderes Symbol kommt hinzu", added .and. page%count == count + 1)
        call expect("anderer Ausschnitt", .not. all(first%uv == again%uv))
    end subroutine check_reuse

    ! Mehrere Symbole auf einer Seite: Rechtecke liegen im Bild und überlappen sich nicht.
    subroutine check_placement()
        type(symbol_page) :: page
        type(symbol_entry) :: entries(3)
        character(len=:), allocatable :: error
        logical :: added
        integer :: i, j, x0, y0, x1, y1, u0, v0, u1, v1

        call page%init(24)
        call page%add(PLAY, 24, entries(1), added, error)
        call page%add(FOLDER, 24, entries(2), added, error)
        call page%add(STAR, 24, entries(3), added, error)
        call expect("drei Symbole auf der Seite", page%count == 3 .and. len(error) == 0)
        do i = 1, 3
            x0 = nint(entries(i)%uv(1) * page%width)
            y0 = nint(entries(i)%uv(2) * page%height)
            x1 = nint(entries(i)%uv(3) * page%width)
            y1 = nint(entries(i)%uv(4) * page%height)
            call expect("Eintrag liegt im Bild", x0 >= 0 .and. y0 >= 0 .and. x1 <= page%width .and. y1 <= page%height)
            call expect("Eintrag hat die Maße", x1 - x0 == entries(i)%width .and. y1 - y0 == entries(i)%height)
            do j = i + 1, 3
                u0 = nint(entries(j)%uv(1) * page%width)
                v0 = nint(entries(j)%uv(2) * page%height)
                u1 = nint(entries(j)%uv(3) * page%width)
                v1 = nint(entries(j)%uv(4) * page%height)
                call expect("Einträge überlappen sich nicht", x1 <= u0 .or. u1 <= x0 .or. y1 <= v0 .or. v1 <= y0)
            end do
        end do
    end subroutine check_placement

    ! Feste Farben gehen als RGBA in die Seite; ein einfarbiges Symbol nur mit voller Stufe trägt seine Deckung in Rot
    ! und Alpha (einfarbige Fassung), Grün und Blau bleiben leer.
    subroutine check_colored()
        type(symbol_page) :: page
        type(symbol_entry) :: entry
        character(len=:), allocatable :: error
        logical :: added, colors
        integer :: x0, y0, x1, y1

        call page%init(32)
        call page%add(COLORED, 32, entry, added, error)
        call expect("mehrfarbiges Symbol gelesen", len(error) == 0 .and. added)
        call expect("mehrfarbig erkannt", entry%colored)
        colors = .false.
        if (allocated(page%pixels)) then
            colors = any(page%pixels(1, :, :) /= page%pixels(2, :, :)) .or. &
                     any(page%pixels(2, :, :) /= page%pixels(3, :, :))
        end if
        call expect("mehrfarbig liegt als RGB vor", colors)

        call page%init(24)
        call page%add(MONO, 24, entry, added, error)
        call expect("einfarbig erkannt", .not. entry%colored)
        call region(page, entry, x0, y0, x1, y1)
        call expect("einfarbig: Rot gleich Alpha", all(page%pixels(1, x0:x1, y0:y1) == page%pixels(4, x0:x1, y0:y1)))
        call expect("einfarbig: Grün und Blau leer", all(page%pixels(2:3, x0:x1, y0:y1) == 0_c_int8_t))
        call expect("einfarbig: Deckung vorhanden", any(page%pixels(4, x0:x1, y0:y1) /= 0_c_int8_t))
    end subroutine check_colored

    ! Stufen je Kanal: bei 32 Bildpunkten liegt der 40-%-Streifen (small-mid) in Blau, bei 16 in Grün; jeder Streifen
    ! ist in seinem Kanal voll gedeckt. Alpha (einfarbig) lässt zwischen den Stufen 3 Einheiten frei.
    subroutine check_stages()
        type(symbol_page) :: page
        type(symbol_entry) :: entry
        character(len=:), allocatable :: error
        logical :: added
        integer :: x0, y0, x1, y1, row

        call page%init(32)
        call page%add(STAGES, 32, entry, added, error, .true.)
        call expect("Stufen gelesen (32)", len(error) == 0 .and. added .and. .not. entry%colored)
        call region(page, entry, x0, y0, x1, y1)
        row = y0 + 15
        call expect("32: voller Streifen in Rot", page%pixels(1, x0 + 4, row) == -1_c_int8_t .and. &
                    page%pixels(2, x0 + 4, row) == 0_c_int8_t)
        call expect("32: 70-%-Streifen in Grün", page%pixels(2, x0 + 15, row) == -1_c_int8_t .and. &
                    page%pixels(1, x0 + 15, row) == 0_c_int8_t)
        call expect("32: small-mid in Blau", page%pixels(3, x0 + 28, row) == -1_c_int8_t .and. &
                    page%pixels(2, x0 + 28, row) == 0_c_int8_t)
        call expect("32: einfarbig voll in der vollen Stufe", page%pixels(4, x0 + 4, row) == -1_c_int8_t)
        call expect("32: einfarbig frei am Rand der 70-%-Stufe", page%pixels(4, x0 + 11, row) == 0_c_int8_t)
        call expect("32: einfarbig voll mitten in der 70-%-Stufe", page%pixels(4, x0 + 16, row) == -1_c_int8_t)
        call expect("32: einfarbig frei am Rand der 40-%-Stufe", page%pixels(4, x0 + 22, row) == 0_c_int8_t)

        call page%init(16)
        call page%add(STAGES, 16, entry, added, error, .true.)
        call expect("Stufen gelesen (16)", len(error) == 0 .and. added)
        call region(page, entry, x0, y0, x1, y1)
        call expect("16: small-mid in Grün", page%pixels(2, x0 + 13, y0 + 7) == -1_c_int8_t .and. &
                    page%pixels(3, x0 + 13, y0 + 7) == 0_c_int8_t)
    end subroutine check_stages

    ! Schattenton: Die Kennungen ändern keinen Bildpunkt (Kanäle bytegleich zu stages.svg); die Maske nennt die Kanäle
    ! mit Schatten und hängt an der Rastergröße. Ein Kanal mit Schatten und Nebenteil zugleich ergibt Maske 0, ein
    ! Pfad außerhalb des Satzes (ohne Zerlegung) ebenso; Symbole ohne Kennung behalten 0.
    subroutine check_shade()
        type(symbol_page) :: plain_page, shade_page
        type(symbol_entry) :: plain, shade
        character(len=:), allocatable :: error
        logical :: added
        integer :: x0, y0, x1, y1, p0, q0, p1, q1, raster

        do raster = 16, 32, 16
            call plain_page%init(raster)
            call plain_page%add(STAGES, raster, plain, added, error, .true.)
            call shade_page%init(raster)
            call shade_page%add(STAGES_SHADE, raster, shade, added, error, .true.)
            call expect("Schattenstufen gelesen", len(error) == 0 .and. added .and. .not. shade%colored)
            call region(plain_page, plain, p0, q0, p1, q1)
            call region(shade_page, shade, x0, y0, x1, y1)
            call expect("Kanäle mit Schattenkennung bytegleich", &
                        all(shade_page%pixels(:, x0:x1, y0:y1) == plain_page%pixels(:, p0:p1, q0:q1)))
            call expect("ohne Schattenkennung Maske 0", plain%shade_mask == 0)
            if (raster == 32) then
                call expect("32: Schatten in Grün und Blau", shade%shade_mask == ior(SHADE_GREEN, SHADE_BLUE))
            else
                call expect("16: shade-small-mid in Grün, Maske nur Grün", shade%shade_mask == SHADE_GREEN)
            end if
        end do

        call shade_page%init(32)
        call shade_page%add(STAGES_SHADE_MIXED, 32, shade, added, error, .true.)
        call expect("32: Nebenteil in Grün, Schatten in Blau", len(error) == 0 .and. shade%shade_mask == SHADE_BLUE)
        call shade_page%init(16)
        call shade_page%add(STAGES_SHADE_MIXED, 16, shade, added, error, .true.)
        call expect("16: Schatten und Nebenteil in Grün ergeben Maske 0", len(error) == 0 .and. added .and. &
                    shade%shade_mask == 0)
        call shade_page%init(32)
        call shade_page%add(STAGES_SHADE, 32, shade, added, error, .false.)
        call expect("Pfad außerhalb des Satzes: Maske 0", len(error) == 0 .and. added .and. shade%shade_mask == 0)
        call shade_page%init(24)
        call shade_page%add("assets/icons/cube.svg", 24, shade, added, error, .true.)
        call expect("cube: Würfelseite als Schatten in Blau", shade%shade_mask == SHADE_BLUE)
        call shade_page%add(FOLDER, 24, shade, added, error, .true.)
        call expect("folder: Reiter bleibt Nebenteil", shade%shade_mask == 0)
    end subroutine check_shade

    ! Unbenutzte Pixel und Schutzrand der Seite sind in allen vier Kanälen null. Ein bei 16 px gerastertes Symbol in
    ! einem 32-px-Rechteck mischt am linken oberen Rand sonst 25 % eines weißen Atlasrandes als Deckung (FILTER_SMOOTH).
    ! Geprüft wird der Rand und die bilineare Abtastung der ersten Bildpunktmitte.
    subroutine check_padding()
        type(symbol_page) :: page
        type(symbol_entry) :: entry
        character(len=:), allocatable :: error
        logical :: added
        integer :: x0, y0, x1, y1, channel
        real :: first

        call page%init(16)
        call page%add(MONO, 16, entry, added, error, .true.)
        call expect("Schutzrandprobe gelesen", len(error) == 0 .and. added)
        call region(page, entry, x0, y0, x1, y1)
        call expect("Schutzrand links in allen Kanälen null", all(page%pixels(:, x0 - 1, y0:y1) == 0_c_int8_t))
        call expect("Schutzrand rechts in allen Kanälen null", all(page%pixels(:, x1 + 1, y0:y1) == 0_c_int8_t))
        call expect("Schutzrand oben in allen Kanälen null", all(page%pixels(:, x0:x1, y0 - 1) == 0_c_int8_t))
        call expect("Schutzrand unten in allen Kanälen null", all(page%pixels(:, x0:x1, y1 + 1) == 0_c_int8_t))
        ! Ecke der Seite und Regalrand bleiben ebenfalls ohne Weiß.
        call expect("Seitenecke in allen Kanälen null", all(page%pixels(:, 1, 1) == 0_c_int8_t))
        call expect("Regalrand in allen Kanälen null", all(page%pixels(:, 1, 512) == 0_c_int8_t))
        do channel = 1, 4
            first = sample(page, entry, 0.5 / 32.0, 0.5 / 32.0, channel)
            call expect("erste Bildpunktmitte des vergrößerten Symbols bleibt frei", first <= 1.0 / 255.0)
        end do
    end subroutine check_padding

    ! Ein allgemeines einfarbiges SVG (ohne Kennzeichnung als Engine-Satz) behält die Gesamtdeckung in Rot und Alpha.
    ! Zwei überlappende Formen ergeben 0,82 beziehungsweise 0,91; eine Zerlegung nach Stufen machte daraus 1
    ! beziehungsweise 0,7.
    subroutine check_overlap()
        type(symbol_page) :: page
        type(symbol_entry) :: entry
        character(len=:), allocatable :: error
        logical :: added
        integer :: x0, y0, x1, y1, x, y, mixed, same

        call page%init(32)
        call page%add(OVERLAP_MIXED, 32, entry, added, error, .false.)
        call expect("überlappende Stufen gelesen (0,7 über 0,4)", len(error) == 0 .and. added)
        call region(page, entry, x0, y0, x1, y1)
        x = x0 + entry%width / 2
        y = y0 + entry%height / 2
        mixed = level(page%pixels(1, x, y))
        call expect("0,7 über 0,4 ergibt 0,82", abs(mixed - 209) <= 1)
        call expect("Gesamtdeckung in Rot und Alpha", mixed == level(page%pixels(4, x, y)))
        call expect("keine Zerlegung in Grün und Blau", page%pixels(2, x, y) == 0_c_int8_t .and. &
                                                        page%pixels(3, x, y) == 0_c_int8_t)

        call page%init(32)
        call page%add(OVERLAP_SAME, 32, entry, added, error, .false.)
        call expect("überlappende Stufen gelesen (0,7 über 0,7)", len(error) == 0 .and. added)
        call region(page, entry, x0, y0, x1, y1)
        x = x0 + entry%width / 2
        y = y0 + entry%height / 2
        same = level(page%pixels(1, x, y))
        call expect("0,7 über 0,7 ergibt 0,91", abs(same - 232) <= 1)
        call expect("gleiche Gesamtdeckung in Alpha", same == level(page%pixels(4, x, y)))
    end subroutine check_overlap

    ! Bilineare Abtastung eines Kanals an der Stelle (u, v) innerhalb des Eintrags (0 bis 1), wie FILTER_SMOOTH.
    function sample(page, entry, u, v, channel) result(value)
        type(symbol_page), intent(in) :: page
        type(symbol_entry), intent(in) :: entry
        real, intent(in) :: u, v
        integer, intent(in) :: channel
        real :: value

        real :: px, py, tx, ty
        integer :: i0, i1, j0, j1

        px = real(nint(entry%uv(1) * page%width)) + u * entry%width - 0.5
        py = real(nint(entry%uv(2) * page%height)) + v * entry%height - 0.5
        i0 = floor(px)
        j0 = floor(py)
        i1 = i0 + 1
        j1 = j0 + 1
        tx = px - i0
        ty = py - j0
        value = (1.0 - tx) * (1.0 - ty) * texel(page, channel, i0, j0) + tx * (1.0 - ty) * texel(page, channel, i1, j0) + &
                (1.0 - tx) * ty * texel(page, channel, i0, j1) + tx * ty * texel(page, channel, i1, j1)
    end function sample

    function texel(page, channel, x, y) result(value)
        type(symbol_page), intent(in) :: page
        integer, intent(in) :: channel, x, y
        real :: value

        value = real(level(page%pixels(channel, x + 1, y + 1))) / 255.0
    end function texel

    integer function level(byte) result(value)
        integer(c_int8_t), intent(in) :: byte

        value = modulo(int(byte), 256)
    end function level

    ! Bildpunkte eines Eintrags in der Seite (1-basiert, einschließlich).
    subroutine region(page, entry, x0, y0, x1, y1)
        type(symbol_page), intent(in) :: page
        type(symbol_entry), intent(in) :: entry
        integer, intent(out) :: x0, y0, x1, y1

        x0 = nint(entry%uv(1) * page%width) + 1
        y0 = nint(entry%uv(2) * page%height) + 1
        x1 = nint(entry%uv(3) * page%width)
        y1 = nint(entry%uv(4) * page%height)
    end subroutine region

    ! Eine kleine Seite füllt sich; das nächste Symbol wird mit Meldung abgewiesen, ohne den Bestand zu ändern.
    subroutine check_budget()
        type(symbol_page) :: page
        type(symbol_entry) :: entry
        character(len=:), allocatable :: error
        logical :: added
        integer :: count, guard
        character(len=*), parameter :: PATHS(4) = [character(len=24) :: PLAY, FOLDER, STAR, COLORED]

        call page%init(32, 64, 64)
        count = 0
        guard = 0
        do while (.not. page%full .and. guard < size(PATHS))
            guard = guard + 1
            call page%add(PATHS(guard), 32, entry, added, error)
            if (added) then
                count = count + 1
                cycle
            end if
            exit
        end do
        call expect("kleine Seite füllt sich", count >= 1 .and. page%full)
        call page%add(COLORED, 32, entry, added, error)
        call expect("volle Seite weist ab", .not. added .and. len(error) > 0)
        call expect("Bestand bleibt unverändert", page%count == count)
    end subroutine check_budget

    ! Höchstens MAX_SYMBOL_SIZES Pixelgrößen; die nächste liefert keine Seite.
    subroutine check_size_limit()
        type(symbol_atlas) :: atlas
        logical :: created
        integer :: i, index, rejected

        rejected = 0
        do i = 1, MAX_SYMBOL_SIZES + 1
            index = atlas%page_for(8 + i, created)
            if (index == 0) rejected = i
        end do
        call expect("Zahl der Größen begrenzt", rejected == MAX_SYMBOL_SIZES + 1)
        index = atlas%page_for(8 + 1, created)
        call expect("vorhandene Größe bleibt erreichbar", index == 1 .and. .not. created)
    end subroutine check_size_limit

end program symbol_atlas_check
