! Text als echter Körper: Aus den vereinigten Konturen einer TrueType-Schrift (sdf_glyphs%glyph_contours) entsteht ein
! gewöhnliches geschlossenes Modell. Je äußere Kontur samt ihrer Löcher wird die Vorder- und Rückseite trianguliert
! (convert_polygon%triangulate_polygon), die Ränder werden zu Seitenwänden gezogen. Vorne zeigt die Normale nach +z.
! Eine Fase (Breite, Stufen) fasst die Kanten ab: eine Stufe ist eine gerade Schräge, mehrere bilden einen Viertelkreis.
!
! Das Netz geht durch finish_mesh und damit denselben Weg wie die parametrischen Netze: Nahtteilung, Normalen nach
! Kantenwinkel, Volumen und geschlossene Topologie. Vorder-/Rückseite und Seitenwände stehen in getrennten Teilen, damit
! die Kante zwischen ihnen auch bei geglätteten Bögen hart bleibt; innerhalb der Seitenwände glättet finish_mesh nach
! dem Winkel, an flachen Bögen also weich. Die Texturkoordinaten sind Geviert-Einheiten (1 = eine Gevierthöhe) auf
! Vorder-/Rückseite, Bogenlänge und z auf den Seitenwänden; v wächst nach unten wie überall in der Engine.
!
! Schritte: glyph_mesh baut ein Zeichen in Geviert-Einheiten (Grundlinie im Ursprung); build_text_mesh legt die Zeichen
! mit Vorschub und Unterschneidung der Schrift nebeneinander, bricht an Zeilenwechseln, richtet die Zeilen aus, skaliert
! auf die Gevierthöhe des Modells und fasst alles zu einem Netz zusammen. Ein Zeichen, dessen Konturen sich nicht
! triangulieren lassen (etwa eine Acht: zwei Konturen, die sich in einem Punkt berühren), wird ausgelassen und gezählt;
! ein Überschreiten des Netzbudgets ist dagegen ein Fehler des ganzen Aufrufs.
module text_mesh
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use :: truetype, only: font_file
    use :: type_faces, only: utf8_to_codes, REPLACEMENT_CHARACTER, QUESTION_MARK, LINE_FEED
    use :: sdf_glyphs, only: glyph_contours
    use :: convert_polygon, only: triangulate_polygon
    use :: parametric_mesh, only: mesh_builder, finish_mesh, MAX_SHAPE_TRIANGLES, MAX_SHAPE_VERTICES
    implicit none
    private

    public :: text_parameters, build_text_mesh, glyph_mesh, MAX_TEXT_BYTES

    ! Längster Text (UTF-8-Bytes) je Modell; darüber lehnt die Skript-API ab. Der Netzbudget-Deckel greift ohnehin
    ! früher, aber eine Grenze vor dem Zerlegen hält den Speicher klein.
    integer, parameter :: MAX_TEXT_BYTES = 8192
    ! Abweichung der abgeflachten Bögen in Geviert (0,05 % der Gevierthöhe): bei 20 Bildpunkten je Geviert sind das
    ! 0,01 Bildpunkte, dieselbe Abflachung, mit der das Abstandsfeld rechnet (sdf_glyphs%SDF_FLATNESS).
    real(real64), parameter :: FLATNESS_EM = 5.0e-4_real64
    real(real64), parameter :: HALF_PI = 1.57079632679489661923132169163975144_real64
    ! Flacher als dieser Kosinus darf die Gehrung einer Fase nicht werden; sonst wird sie gekappt (Faktor höchstens 4).
    real(real64), parameter :: MITER_MIN = 0.25_real64
    real(real64), parameter :: TINY_LENGTH = 1.0e-12_real64
    integer, parameter :: SPACE = 32

    ! Maße des Modells. em_size ist die Gevierthöhe in Welteinheiten (1 = Schriftgröße), depth die Tiefe, bevel die
    ! Breite der Fase in Welteinheiten, bevel_steps ihre Stufen (1 gerade Schräge, mehr Viertelkreis), align 0 links,
    ! 1 Mitte, 2 rechts, smooth_angle der Winkel, bis zu dem Seitenwände geglättet werden.
    type :: text_parameters
        real(c_float) :: em_size = 1.0_c_float
        real(c_float) :: depth = 0.2_c_float
        real(c_float) :: bevel = 0.0_c_float
        real(c_float) :: smooth_angle = 30.0_c_float
        integer :: bevel_steps = 1
        integer :: align = 0
    end type text_parameters

    ! Triangulierte Vorderseite einer äußeren Kontur samt ihrer Löcher: triangles zeigt in points (Konturpunkte).
    type :: face_group
        integer, allocatable :: triangles(:, :)
        integer, allocatable :: points(:)
    end type face_group

contains

    ! Ein Zeichen aus seinen Konturen als geschlossenes Netz. points/starts/hole/parent wie glyph_contours sie liefert
    ! (Geviert, y nach oben); scale ist die Gevierthöhe in Welteinheiten, offset der Ort der Schreibstelle.
    ! ok falsch und fatal falsch heißt: dieses Zeichen lässt sich nicht triangulieren (auslassen, melden); fatal heißt:
    ! die Maße oder das Netzbudget stimmen nicht (der ganze Aufruf scheitert).
    subroutine glyph_mesh(points, starts, hole, parent, p, scale, offset, raw, ok, error, fatal)
        real(real64), intent(in) :: points(:, :)
        integer, intent(in) :: starts(:), parent(:)
        logical, intent(in) :: hole(:)
        type(text_parameters), intent(in) :: p
        real(real64), intent(in) :: scale, offset(2)
        type(mesh_builder), intent(out) :: raw
        logical, intent(out) :: ok, fatal
        character(len=:), allocatable, intent(out) :: error

        type(face_group), allocatable :: groups(:)
        real(real64), allocatable :: orig(:, :), inward(:, :), inset(:, :), ring_z(:), ring_t(:)
        real(c_float), allocatable :: ring_pos(:, :, :)
        real(real64), allocatable :: ring_points(:, :)
        integer, allocatable :: ring_starts(:), ring_map(:), triangles(:, :)
        real(c_float) :: pa(3), pb(3), pc(3), uv(2, 3)
        real(real64) :: depth_em, bevel_em, phi, arc, edge
        real(real64) :: d1(2), d2(2), n1(2), n2(2), out(2), denom, len1, len2
        character(len=:), allocatable :: tri_error
        integer :: loops, np, steps, nrings, r, k, c, i, j, at, outer, rings, group_points, tri_count, total
        logical :: group_ok

        ok = .false.
        fatal = .false.
        error = ''
        loops = size(starts) - 1
        np = size(points, 2)
        if (size(points, 1) /= 2 .or. loops < 1) then
            fatal = .true.
            error = 'Text: ungültige Konturen'
            return
        end if
        if (starts(1) /= 1) then
            fatal = .true.
            error = 'Text: ungültige Konturen'
            return
        end if
        if (starts(loops + 1) /= np + 1) then
            fatal = .true.
            error = 'Text: ungültige Konturen'
            return
        end if
        if (size(hole) /= loops .or. size(parent) /= loops) then
            fatal = .true.
            error = 'Text: ungültige Konturen'
            return
        end if
        if (.not. (real(p%em_size, real64) > 0.0_real64)) then
            fatal = .true.
            error = 'Text: Größe muss positiv sein'
            return
        end if
        if (.not. (real(p%depth, real64) > 0.0_real64)) then
            fatal = .true.
            error = 'Text: Tiefe muss positiv sein'
            return
        end if
        if (.not. (real(p%bevel, real64) >= 0.0_real64)) then
            fatal = .true.
            error = 'Text: Fase darf nicht negativ sein'
            return
        end if
        if (p%bevel_steps < 1 .or. p%bevel_steps > 32) then
            fatal = .true.
            error = 'Text: Fasenstufen müssen zwischen 1 und 32 liegen'
            return
        end if
        depth_em = real(p%depth, real64) / scale
        bevel_em = real(p%bevel, real64) / scale
        if (2.0_real64 * bevel_em >= depth_em) then
            fatal = .true.
            error = 'Text: Fase muss kleiner als die halbe Tiefe sein'
            return
        end if

        ! Gehrung je Konturpunkt: die Richtung, in die eine Fase die Kontur nach innen rückt, mit dem Faktor für die
        ! Ecken (1/cos des halben Winkels, gekappt). Tinte liegt links, die äußere Richtung ist die rechte Normale.
        allocate (orig(2, np), inward(2, np))
        orig = points
        inward = 0.0_real64
        do c = 1, loops
            do i = starts(c), starts(c + 1) - 1
                j = i - 1
                if (j < starts(c)) j = starts(c + 1) - 1
                at = i + 1
                if (at > starts(c + 1) - 1) at = starts(c)
                d1 = orig(:, i) - orig(:, j)
                d2 = orig(:, at) - orig(:, i)
                len1 = norm2(d1)
                len2 = norm2(d2)
                if (len1 <= TINY_LENGTH .and. len2 <= TINY_LENGTH) cycle
                if (len1 <= TINY_LENGTH) then
                    n1 = right_normal(d2)
                else
                    n1 = right_normal(d1)
                end if
                if (len2 <= TINY_LENGTH) then
                    n2 = n1
                else
                    n2 = right_normal(d2)
                end if
                out = n1 + n2
                if (norm2(out) <= 1.0e-9_real64) then
                    inward(:, i) = -n1
                else
                    out = out / norm2(out)
                    denom = dot_product(out, n1)
                    if (denom < MITER_MIN) denom = MITER_MIN
                    inward(:, i) = -out / denom
                end if
            end do
        end do

        ! Ringe von der Vorderseite (z = +Tiefe/2) zur Rückseite (z = -Tiefe/2). Ohne Fase sind es zwei; mit Fase
        ! kommt je Seite ein Viertelkreis aus bevel_steps Stufen hinzu. Die Ringe rücken nach innen, je weiter vorn
        ! beziehungsweise hinten sie liegen.
        steps = 0
        if (bevel_em > 0.0_real64) steps = p%bevel_steps
        nrings = 2 * steps + 2
        allocate (ring_z(nrings), ring_t(nrings))
        ring_t(1) = bevel_em
        ring_z(1) = 0.5_real64 * depth_em
        if (steps == 0) then
            ring_t(2) = 0.0_real64
            ring_z(2) = -0.5_real64 * depth_em
        else
            do r = 2, steps + 1
                k = steps + 1 - r
                phi = real(k, real64) * HALF_PI / real(steps, real64)
                ring_t(r) = bevel_em * (1.0_real64 - cos(phi))
                ring_z(r) = 0.5_real64 * depth_em - bevel_em + bevel_em * sin(phi)
            end do
            do r = steps + 2, nrings
                k = r - (steps + 2)
                phi = real(k, real64) * HALF_PI / real(steps, real64)
                ring_t(r) = bevel_em * (1.0_real64 - cos(phi))
                ring_z(r) = -0.5_real64 * depth_em + bevel_em - bevel_em * sin(phi)
            end do
        end if

        allocate (ring_pos(3, np, nrings))
        do concurrent(r=1:nrings)
            do concurrent(i=1:np)
                ring_pos(1, i, r) = real(orig(1, i) * scale + offset(1) + ring_t(r) * inward(1, i) * scale, c_float)
                ring_pos(2, i, r) = real(orig(2, i) * scale + offset(2) + ring_t(r) * inward(2, i) * scale, c_float)
                ring_pos(3, i, r) = real(ring_z(r) * scale, c_float)
            end do
        end do

        ! Vorder- und Rückseite je äußerer Kontur samt ihrer Löcher triangulieren. Die Punkte dafür sind der vordere
        ! Ring in Geviert; die Rückseite benutzt dieselbe Form, nur umgekehrt gedreht.
        allocate (inset(2, np))
        inset = orig + ring_t(1) * inward
        ! Jedes Loch gehört zu einer äußeren Kontur; sonst bliebe sein Rand ohne Fläche und das Netz offen.
        do c = 1, loops
            if (.not. hole(c)) cycle
            if (parent(c) < 1 .or. parent(c) > loops) then
                ok = .false.
                fatal = .false.
                error = 'Zeichen: Loch ohne äußere Kontur'
                return
            end if
            if (hole(parent(c))) then
                ok = .false.
                fatal = .false.
                error = 'Zeichen: Loch ohne äußere Kontur'
                return
            end if
        end do
        allocate (groups(loops))
        tri_count = 0
        do outer = 1, loops
            if (hole(outer)) cycle
            group_points = starts(outer + 1) - starts(outer)
            do c = 1, loops
                if (hole(c) .and. parent(c) == outer) group_points = group_points + starts(c + 1) - starts(c)
            end do
            if (group_points < 3) then
                ok = .false.
                fatal = .false.
                error = 'Zeichen: zu wenige Konturpunkte'
                return
            end if
            allocate (ring_points(2, group_points), ring_starts(1 + 1 + loops), ring_map(group_points))
            at = 0
            rings = 0
            call copy_ring(outer)
            do c = 1, loops
                if (.not. hole(c)) cycle
                if (parent(c) /= outer) cycle
                call copy_ring(c)
            end do
            call triangulate_polygon(ring_points, ring_starts(:rings + 1), triangles, group_ok, tri_error)
            if (.not. group_ok) then
                ok = .false.
                fatal = .false.
                error = 'Zeichen: '//tri_error
                return
            end if
            call move_alloc(triangles, groups(outer)%triangles)
            groups(outer)%points = ring_map
            tri_count = tri_count + size(groups(outer)%triangles, 2)
            deallocate (ring_points, ring_starts, ring_map)
        end do

        ! Vorder-/Rückseite und je Ringpaar zwei Dreiecke pro Konturkante (Seitenwand und Fasen).
        total = 2 * tri_count + 2 * np * (2 * steps + 1)
        if (total > MAX_SHAPE_TRIANGLES .or. 3 * total > MAX_SHAPE_VERTICES) then
            fatal = .true.
            error = 'Text: Netzbudget überschritten (Grenze gilt je Modell)'
            return
        end if
        call raw%init(total)

        do outer = 1, loops
            if (.not. allocated(groups(outer)%triangles)) cycle
            do j = 1, size(groups(outer)%triangles, 2)
                i = groups(outer)%points(groups(outer)%triangles(1, j))
                at = groups(outer)%points(groups(outer)%triangles(2, j))
                c = groups(outer)%points(groups(outer)%triangles(3, j))
                call face_uv(i, 1)
                call face_uv(at, 2)
                call face_uv(c, 3)
                call raw%triangle(ring_pos(:, i, 1), ring_pos(:, at, 1), ring_pos(:, c, 1), uv, 1)
                ! Rückseite: dieselbe Form, umgekehrt gedreht (Normale -z).
                pa = ring_pos(:, i, nrings)
                pb = ring_pos(:, c, nrings)
                pc = ring_pos(:, at, nrings)
                call face_uv(i, 1)
                call face_uv(c, 2)
                call face_uv(at, 3)
                call raw%triangle(pa, pb, pc, uv, 1)
            end do
        end do

        do r = 1, nrings - 1
            do c = 1, loops
                arc = 0.0_real64
                do i = starts(c), starts(c + 1) - 1
                    j = i + 1
                    if (j > starts(c + 1) - 1) j = starts(c)
                    edge = norm2(orig(:, j) - orig(:, i))
                    pa = ring_pos(:, i, r)
                    pb = ring_pos(:, i, r + 1)
                    uv(:, 1) = [real(arc, c_float), -real(ring_z(r), c_float)]
                    uv(:, 2) = [real(arc + edge, c_float), -real(ring_z(r + 1), c_float)]
                    uv(:, 3) = [real(arc + edge, c_float), -real(ring_z(r), c_float)]
                    call raw%triangle(pa, ring_pos(:, j, r + 1), ring_pos(:, j, r), uv, 2)
                    uv(:, 1) = [real(arc, c_float), -real(ring_z(r), c_float)]
                    uv(:, 2) = [real(arc, c_float), -real(ring_z(r + 1), c_float)]
                    uv(:, 3) = [real(arc + edge, c_float), -real(ring_z(r + 1), c_float)]
                    call raw%triangle(pa, pb, ring_pos(:, j, r + 1), uv, 2)
                    arc = arc + edge
                end do
            end do
        end do

        ok = .true.

    contains

        ! Kopiert die Kontur which (in Geviert, gefast) als nächsten Ring für die Triangulierung.
        subroutine copy_ring(which)
            integer, intent(in) :: which

            integer :: point

            do point = starts(which), starts(which + 1) - 1
                at = at + 1
                ring_points(:, at) = inset(:, point)
                ring_map(at) = point
            end do
            rings = rings + 1
            ring_starts(rings) = at - (starts(which + 1) - starts(which)) + 1
            ring_starts(rings + 1) = at + 1
        end subroutine copy_ring

        ! Texturkoordinate eines Flächenecks in Geviert; v wächst nach unten (y nach oben).
        subroutine face_uv(point, column)
            integer, intent(in) :: point, column

            uv(1, column) = real(inset(1, point), c_float)
            uv(2, column) = -real(inset(2, point), c_float)
        end subroutine face_uv

    end subroutine glyph_mesh

    ! Voller Text als Modell: Zeichen aus der Schrift font_path, Vorschub und Unterschneidung wie die Textschicht,
    ! Zeilen an LINE_FEED, Ausrichtung je Zeile, Gevierthöhe p%em_size. Liefert das Netzvolumen in Welteinheiten³.
    ! Eine Fase, die an einer engen Stelle eines Zeichens die eingezogene Kontur überschlägt, wird für den ganzen Text
    ! halbiert, bis alle Zeichen entstehen (bevel_used nennt den wirksamen Wert); erst wenn ein Zeichen auch ohne Fase
    ! nicht triangulierbar ist, wird es ausgelassen.
    subroutine build_text_mesh(font_path, text, p, vertices, indices, volume, skipped, skipped_codes, ok, error, &
                               bevel_used)
        character(len=*), intent(in) :: font_path, text
        type(text_parameters), intent(in) :: p
        real(c_float), allocatable, intent(out) :: vertices(:, :)
        integer(c_int32_t), allocatable, intent(out) :: indices(:)
        real(real64), intent(out) :: volume
        integer, intent(out) :: skipped
        integer, allocatable, intent(out) :: skipped_codes(:)
        logical, intent(out) :: ok
        character(len=:), allocatable, intent(out) :: error
        real(c_float), intent(out) :: bevel_used

        type(font_file) :: source
        type(mesh_builder) :: combined, probe
        type(mesh_builder), allocatable :: pieces(:)
        type(text_parameters) :: trial, plain
        integer, allocatable :: codes(:), shown(:), skips(:), parts(:), unique_codes(:)
        real(real64), allocatable :: pen_x(:), line_width(:), points(:, :)
        integer, allocatable :: starts(:), contour_parent(:)
        logical, allocatable :: contour_hole(:)
        character(len=:), allocatable :: load_error, piece_error, probe_error, finish_error
        real(real64) :: scale, unit, line_height, baseline, pen, width, offset_em, kern, factor, requested
        integer :: i, b, line_start, n, g, prev, piece_count, total, at, k, unique_count, attempt
        logical :: contours_ok, piece_ok, probe_ok, probe_fatal, fatal, seen, tight

        ok = .false.
        volume = 0.0_real64
        skipped = 0
        bevel_used = 0.0_c_float
        error = ''
        if (.not. (real(p%em_size, real64) > 0.0_real64)) then
            error = 'Text: Größe muss positiv sein'
            return
        end if
        if (.not. (real(p%depth, real64) > 0.0_real64)) then
            error = 'Text: Tiefe muss positiv sein'
            return
        end if
        if (.not. (real(p%bevel, real64) >= 0.0_real64)) then
            error = 'Text: Fase darf nicht negativ sein'
            return
        end if
        if (2.0_real64 * real(p%bevel, real64) >= real(p%depth, real64)) then
            error = 'Text: Fase muss kleiner als die halbe Tiefe sein'
            return
        end if
        if (real(p%bevel, real64) > 0.25_real64 * real(p%em_size, real64)) then
            error = 'Text: Fase darf höchstens ein Viertel der Größe sein'
            return
        end if
        if (p%bevel_steps < 1 .or. p%bevel_steps > 32) then
            error = 'Text: Fasenstufen müssen zwischen 1 und 32 liegen'
            return
        end if
        if (p%align < 0 .or. p%align > 2) then
            error = 'Text: Ausrichtung muss 0 (links), 1 (Mitte) oder 2 (rechts) sein'
            return
        end if
        if (.not. (real(p%smooth_angle, real64) >= 0.0_real64)) then
            error = 'Text: Glättungswinkel muss zwischen 0 und 180 Grad liegen'
            return
        end if
        if (real(p%smooth_angle, real64) > 180.0_real64) then
            error = 'Text: Glättungswinkel muss zwischen 0 und 180 Grad liegen'
            return
        end if

        call source%load(font_path, load_error)
        if (.not. source%ready) then
            error = 'Text: Schrift nicht lesbar ('//load_error//')'
            return
        end if
        codes = utf8_to_codes(text)
        if (size(codes) == 0) then
            error = 'Text: leer'
            return
        end if
        allocate (shown(size(codes)), pen_x(size(codes)), line_width(size(codes)), skips(size(codes)), &
                  pieces(size(codes)), unique_codes(size(codes)))
        scale = real(p%em_size, real64)
        unit = 1.0_real64 / real(source%units_per_em, real64)
        line_height = real(source%ascent - source%descent + max(source%line_gap, 0), real64) * unit

        ! Erster Durchgang: Vorschübe und Unterschneidung für alle Zeilen, wie face_width in type_faces sie rechnet.
        shown = 0
        pen_x = 0.0_real64
        line_width = 0.0_real64
        line_start = 1
        do while (line_start <= size(codes))
            b = line_start - 1
            do i = line_start, size(codes)
                if (codes(i) == LINE_FEED) exit
                b = i
            end do
            pen = 0.0_real64
            prev = 0
            do i = line_start, b
                call shown_glyph(source, codes(i), g)
                shown(i) = g
                if (g <= 0) then
                    pen_x(i) = pen
                    cycle
                end if
                if (prev > 0) then
                    kern = real(source%kerning(prev, g), real64) * unit
                    pen = pen + kern
                end if
                pen_x(i) = pen
                pen = pen + real(source%advance_of(g), real64) * unit
                prev = g
            end do
            line_width(line_start) = pen
            line_start = b + 2
        end do

        ! Zweiter Durchgang: die Zeichen bauen. Überschlägt eine Fase an einer engen Stelle die eingezogene Kontur,
        ! wird sie für den ganzen Text halbiert; erst ein Zeichen, das auch ohne Fase scheitert, wird ausgelassen.
        requested = real(p%bevel, real64)
        factor = 1.0_real64
        attempt = 0
        do
            attempt = attempt + 1
            trial = p
            trial%bevel = real(requested * factor, c_float)
            piece_count = 0
            skipped = 0
            tight = .false.
            baseline = 0.0_real64
            line_start = 1
            do while (line_start <= size(codes))
                b = line_start - 1
                do i = line_start, size(codes)
                    if (codes(i) == LINE_FEED) exit
                    b = i
                end do
                width = line_width(line_start)
                offset_em = 0.0_real64
                if (p%align == 1) offset_em = -0.5_real64 * width
                if (p%align == 2) offset_em = -width
                do i = line_start, b
                    g = shown(i)
                    if (g <= 0) cycle
                    call glyph_contours(source, g, FLATNESS_EM, points, starts, contour_hole, contour_parent, &
                                        contours_ok)
                    if (.not. contours_ok) then
                        call note_skip(codes(i))
                        cycle
                    end if
                    if (size(starts) <= 1) cycle
                    piece_count = piece_count + 1
                    call glyph_mesh(points, starts, contour_hole, contour_parent, trial, scale, &
                                    [(offset_em + pen_x(i)) * scale, baseline], pieces(piece_count), piece_ok, &
                                    piece_error, fatal)
                    if (.not. piece_ok) then
                        piece_count = piece_count - 1
                        if (fatal) then
                            error = piece_error
                            return
                        end if
                        if (factor > 0.0_real64 .and. requested > 0.0_real64) then
                            plain = trial
                            plain%bevel = 0.0_c_float
                            call glyph_mesh(points, starts, contour_hole, contour_parent, plain, scale, &
                                            [0.0_real64, 0.0_real64], probe, probe_ok, probe_error, probe_fatal)
                            if (probe_fatal) then
                                error = probe_error
                                return
                            end if
                            if (probe_ok) then
                                tight = .true.
                                exit
                            end if
                        end if
                        call note_skip(codes(i))
                    end if
                end do
                if (tight) exit
                baseline = baseline - line_height * scale
                line_start = b + 2
            end do
            if (.not. tight) exit
            if (factor > 1.0e-3_real64) then
                factor = 0.5_real64 * factor
            else
                factor = 0.0_real64
            end if
            if (attempt > 12) then
                factor = 0.0_real64
            end if
        end do
        bevel_used = real(requested * factor, c_float)

        total = 0
        do k = 1, piece_count
            total = total + pieces(k)%count
        end do
        if (total <= 0) then
            error = 'Text enthält keine darstellbaren Zeichen'
            return
        end if
        if (total > MAX_SHAPE_TRIANGLES .or. 3 * total > MAX_SHAPE_VERTICES) then
            error = 'Text: Netzbudget überschritten (Grenze gilt je Modell)'
            return
        end if
        call combined%init(total)
        at = 0
        do k = 1, piece_count
            n = 3 * pieces(k)%count
            combined%points(:, at + 1:at + n) = pieces(k)%points(:, :n)
            combined%uv(:, at + 1:at + n) = pieces(k)%uv(:, :n)
            combined%parts(at / 3 + 1:(at + n) / 3) = pieces(k)%parts(:pieces(k)%count)
            at = at + n
        end do
        combined%count = total
        call finish_mesh(combined, p%smooth_angle, vertices, indices, parts, volume, ok, finish_error)
        if (.not. ok) then
            error = 'Text: '//finish_error
            return
        end if
        ! Gemeldet wird jedes Vorkommen, die Liste nennt jedes Zeichen einmal.
        unique_count = 0
        do i = 1, skipped
            seen = .false.
            do k = 1, unique_count
                if (unique_codes(k) == skips(i)) then
                    seen = .true.
                    exit
                end if
            end do
            if (seen) cycle
            unique_count = unique_count + 1
            unique_codes(unique_count) = skips(i)
        end do
        allocate (skipped_codes(unique_count))
        if (unique_count > 0) skipped_codes = unique_codes(:unique_count)

    contains

        ! Merkt ein ausgelassenes Zeichen (jedes Vorkommen).
        subroutine note_skip(code)
            integer, intent(in) :: code

            skipped = skipped + 1
            skips(skipped) = code
        end subroutine note_skip

    end subroutine build_text_mesh

    ! Rechte Normale einer Konturkante: Tinte liegt links, das ist die Richtung aus der Tinte heraus.
    pure function right_normal(d) result(n)
        real(real64), intent(in) :: d(2)
        real(real64) :: n(2)

        n = [d(2), -d(1)] / norm2(d)
    end function right_normal

    ! Zeichennummer, die für einen Code gezeichnet wird: das Zeichen selbst, sonst das Ersatzzeichen der Schrift,
    ! sonst das Fragezeichen, sonst 0 (nichts). Steuerzeichen außer dem Zeilenwechsel zeichnen nichts.
    pure subroutine shown_glyph(source, code, glyph)
        type(font_file), intent(in) :: source
        integer, intent(in) :: code
        integer, intent(out) :: glyph

        integer :: fallback

        glyph = 0
        if (code < SPACE) return
        if (code >= 127 .and. code < 160) return
        glyph = source%glyph_of(code)
        if (glyph > 0) return
        fallback = 0
        if (source%glyph_of(REPLACEMENT_CHARACTER) > 0) then
            fallback = REPLACEMENT_CHARACTER
        else if (source%glyph_of(QUESTION_MARK) > 0) then
            fallback = QUESTION_MARK
        end if
        if (fallback > 0) glyph = source%glyph_of(fallback)
    end subroutine shown_glyph

end module text_mesh
