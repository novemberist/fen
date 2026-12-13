! Area: world
! 3D-Text (text_mesh.f90): Aus Konturen wird ein geschlossenes Netz mit Tiefe. Geprüft werden ein Quadrat als Prisma
! (Topologie, Orientierung, Fläche, Volumen = Fläche mal Tiefe), Zeichen mit Löchern (o, A, B, 8, @) gegen die Tinte von
! truetype%render, eine Fase mit einer und drei Stufen, Leerzeichen und Unterschneidung, die Ausrichtungen
! links/Mitte/rechts und die Acht: ein Zeichen, dessen Ring sich selbst berührt, wird abgelehnt und gemeldet, statt
! abzustürzen.
program text_mesh_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64, int64
    use :: truetype, only: font_file
    use :: text_mesh, only: text_parameters, build_text_mesh, glyph_mesh
    use :: sdf_glyphs, only: glyph_contours
    use :: parametric_mesh, only: mesh_builder, finish_mesh, unique_columns, validate_mesh
    use :: type_faces, only: utf8_to_codes
    implicit none

    character(len=*), parameter :: SANS = "assets/fonts/AdwaitaSans-Regular.ttf", &
                                   LIBERATION = "assets/fonts/LiberationSans-Regular.ttf"
    ! Zeichen mit Löchern und überlappenden Konturen (Adwaita Sans setzt viele Zeichen aus mehreren Konturen zusammen).
    character(len=*), parameter :: PROBE = "oAB8@"
    integer :: checks = 0, failures = 0

    call square_prism()
    call square_bevel(1)
    call square_bevel(3)
    call glyphs()
    call beveled_word()
    call spaces()
    call kerning()
    call alignment()
    call eight()

    if (failures == 0) then
        write (*, '(a)') "text_mesh_check: alle Prüfungen bestanden"
        write (*, '(a,i0)') "  Prüfungen: ", checks
    else
        write (*, '(a,i0,a,i0,a)') "text_mesh_check: ", failures, " von ", checks, " Prüfungen gescheitert"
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

    ! Ein Quadrat (0,0)..(1,1) als eine äußere Kontur.
    subroutine square_contour(points, starts, hole, parent)
        real(real64), allocatable, intent(out) :: points(:, :)
        integer, allocatable, intent(out) :: starts(:), parent(:)
        logical, allocatable, intent(out) :: hole(:)

        points = reshape([0.0_real64, 0.0_real64, 1.0_real64, 0.0_real64, 1.0_real64, 1.0_real64, &
                          0.0_real64, 1.0_real64], [2, 4])
        starts = [1, 5]
        hole = [.false.]
        parent = [0]
    end subroutine square_contour

    ! Prisma ohne Fase: 12 Dreiecke, geschlossen, nach außen orientiert, Vorderseite +z, Fläche 1, Volumen = Fläche mal
    ! Tiefe.
    subroutine square_prism()
        real(real64), allocatable :: points(:, :)
        integer, allocatable :: starts(:), parent(:)
        logical, allocatable :: hole(:)
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        type(text_parameters) :: p
        real(real64) :: volume, area
        character(len=:), allocatable :: error
        logical :: ok, fatal

        call square_contour(points, starts, hole, parent)
        p%em_size = 1.0_c_float
        p%depth = 0.2_c_float
        p%bevel = 0.0_c_float
        p%bevel_steps = 1
        call build_from_contours(points, starts, hole, parent, p, vertices, indices, volume, error, ok, fatal)
        call expect("Quadrat: Netz gebaut", ok)
        if (.not. ok) return
        call expect("Quadrat: 12 Dreiecke", size(indices) == 36)
        call expect("Quadrat: Volumen = Fläche mal Tiefe", abs(volume - 0.2_real64) < 1e-6_real64)
        call closed_mesh(vertices, indices, "Quadrat", ok)
        call expect("Quadrat: geschlossen und nach außen orientiert", ok)
        area = face_area(vertices, indices, 0.1_real64)
        call expect("Quadrat: Fläche der Vorderseite 1", abs(area - 1.0_real64) < 1e-6_real64)
        call facing(vertices, indices, 0.1_real64, 1.0_c_float, ok)
        call expect("Quadrat: Vorderseite +z", ok)
        call facing(vertices, indices, -0.1_real64, -1.0_c_float, ok)
        call expect("Quadrat: Rückseite -z", ok)
        call uv_down(vertices, indices, ok)
        call expect("Quadrat: v wächst nach unten", ok)
    end subroutine square_prism

    ! Fase: Vorderseite um die Fasenbreite eingerückt (Fläche (1 - 2 b)^2), Netz geschlossen, Volumen kleiner als das
    ! Prisma.
    subroutine square_bevel(steps)
        integer, intent(in) :: steps
        real(real64), allocatable :: points(:, :)
        integer, allocatable :: starts(:), parent(:)
        logical, allocatable :: hole(:)
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        type(text_parameters) :: p
        real(real64) :: volume, area
        character(len=:), allocatable :: error
        logical :: ok, fatal
        character(len=40) :: label

        call square_contour(points, starts, hole, parent)
        p%depth = 0.2_c_float
        p%bevel = 0.05_c_float
        p%bevel_steps = steps
        call build_from_contours(points, starts, hole, parent, p, vertices, indices, volume, error, ok, fatal)
        write (label, '(a,i0)') "Fase mit ", steps
        call expect(trim(label)//" Stufen: Netz gebaut", ok)
        if (.not. ok) return
        call closed_mesh(vertices, indices, trim(label), ok)
        call expect(trim(label)//": geschlossen und nach außen orientiert", ok)
        area = face_area(vertices, indices, 0.1_real64)
        call expect(trim(label)//": Fläche der Vorderseite (1 - 2 b)^2", abs(area - 0.81_real64) < 1e-5_real64)
        call expect(trim(label)//": Volumen kleiner als das Prisma", volume > 0.0_real64 .and. volume < 0.2_real64)
        call facing(vertices, indices, 0.1_real64, 1.0_c_float, ok)
        call expect(trim(label)//": Vorderseite +z", ok)
    end subroutine square_bevel

    ! Zeichen mit Löchern: geschlossen, Vorderseite gleich der Tinte auf 1 %, Volumen = Fläche mal Tiefe.
    subroutine glyphs()
        type(font_file) :: font
        type(text_parameters) :: p
        character(len=:), allocatable :: error
        integer :: c
        logical :: ok

        call font%load(SANS, error)
        call expect("Adwaita Sans lesbar", font%ready)
        if (.not. font%ready) return
        p%em_size = 1.0_c_float
        p%depth = 0.2_c_float
        p%bevel = 0.0_c_float
        p%bevel_steps = 1
        do c = 1, len(PROBE)
            call glyph_case(font, iachar(PROBE(c:c)), p, ok)
            call expect("Zeichen "//PROBE(c:c)//": geschlossen, Fläche gleich der Tinte, Volumen", ok)
        end do
    end subroutine glyphs

    subroutine glyph_case(font, code, p, passed)
        type(font_file), intent(in) :: font
        integer, intent(in) :: code
        type(text_parameters), intent(in) :: p
        logical, intent(out) :: passed

        real(real64), allocatable :: points(:, :)
        integer, allocatable :: starts(:), parent(:)
        logical, allocatable :: hole(:)
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        real(c_float), allocatable :: coverage(:, :)
        real(real64) :: volume, area, ink
        character(len=:), allocatable :: error
        integer :: glyph, left, top
        logical :: ok, fatal

        passed = .false.
        glyph = font%glyph_of(code)
        call glyph_contours(font, glyph, 5.0e-4_real64, points, starts, hole, parent, ok)
        if (.not. ok .or. size(starts) <= 1) return
        call build_from_contours(points, starts, hole, parent, p, vertices, indices, volume, error, ok, fatal)
        if (.not. ok) return
        call closed_mesh(vertices, indices, "Zeichen", ok)
        if (.not. ok) return
        area = face_area(vertices, indices, 0.5_real64 * real(p%depth, real64))
        call font%render(glyph, 256.0_c_float / real(font%units_per_em, c_float), coverage, left, top)
        ink = sum(real(coverage, real64)) / 256.0_real64**2
        if (abs(area - ink) > 0.01_real64 * ink) then
            write (*, '(a,i0,a,f0.5,a,f0.5)') "  Fläche U+", code, ": ", area, " gegen Tinte ", ink
            return
        end if
        if (abs(volume - area * real(p%depth, real64)) > 1e-5_real64) return
        passed = .true.
    end subroutine glyph_case

    ! Ein ganzes Wort mit Fase: alle Zeichen entstehen (keine ausgelassen), geschlossen und nach außen orientiert.
    subroutine beveled_word()
        type(text_parameters) :: p
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        integer, allocatable :: skipped_code(:)
        real(c_float) :: bevel_used
        character(len=:), allocatable :: error
        real(real64) :: volume
        integer :: skipped
        logical :: ok

        p%em_size = 1.4_c_float
        p%depth = 0.28_c_float
        p%bevel = 0.03_c_float
        p%bevel_steps = 3
        p%align = 1
        call build_text_mesh(SANS, "Engine", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Wort mit Fase: gebaut", ok)
        if (.not. ok) then
            write (*, '(2a)') "  Grund: ", error
            return
        end if
        if (skipped > 0) then
            write (*, '(a,i0,2a)') "  Wort mit Fase: ", skipped, " ausgelassen, erster Grund: ", error
        end if
        call expect("Wort mit Fase: kein Zeichen ausgelassen", skipped == 0)
        call expect("Wort mit Fase: Fase bleibt wirksam", bevel_used > 0.0_c_float)
        call closed_mesh(vertices, indices, "Wort mit Fase", ok)
        call expect("Wort mit Fase: geschlossen und nach außen orientiert", ok)
        call expect("Wort mit Fase: Volumen positiv", volume > 0.0_real64)
    end subroutine beveled_word

    ! Leerzeichen: nur Vorschub, kein Netz; ein Text aus Leerzeichen hat nichts Darstellbares.
    subroutine spaces()
        type(font_file) :: font
        type(text_parameters) :: p
        real(real64) :: with_space(2), without_space(2)
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        character(len=:), allocatable :: error
        real(real64) :: volume, advance
        integer, allocatable :: skipped_code(:)
        real(c_float) :: bevel_used
        integer :: skipped
        logical :: ok

        call font%load(SANS, error)
        if (.not. font%ready) return
        p%depth = 0.2_c_float
        call build_text_mesh(SANS, "A A", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Leerzeichen: Text mit Leerzeichen baut", ok)
        if (.not. ok) then
            write (*, '(2a)') "  Grund: ", error
            return
        end if
        call expect("Leerzeichen: keines ausgelassen", skipped == 0)
        call bounds(vertices, with_space)
        call build_text_mesh(SANS, "AA", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call bounds(vertices, without_space)
        ! Mit der Unterschneidung aus GPOS kerned Adwaita auch „AA“ (+30); sie fällt mit dem Leerzeichen weg, die Paare
        ! mit dem Leerzeichen kommen dazu.
        advance = real(font%advance_of(font%glyph_of(32)) + font%kerning(font%glyph_of(65), font%glyph_of(32)) + &
                       font%kerning(font%glyph_of(32), font%glyph_of(65)) - &
                       font%kerning(font%glyph_of(65), font%glyph_of(65)), real64) / real(font%units_per_em, real64)
        call expect("Leerzeichen: rückt um seinen Vorschub vor", &
                    abs((with_space(2) - without_space(2)) - advance) < 1e-4_real64)
        call build_text_mesh(SANS, " ", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Leerzeichen: nur Leerzeichen ergibt kein Modell", .not. ok)
        call expect("Leerzeichen: Grund genannt", len(error) > 0)
    end subroutine spaces

    ! Unterschneidung: Bei einem Paar mit Kernwert rückt das zweite Zeichen um den Kernwert näher; das Netz zeigt es.
    subroutine kerning()
        type(font_file) :: font
        type(text_parameters) :: p
        character(len=*), parameter :: PAIRS = "AVAWATVAYoToF."
        character(len=:), allocatable :: error, pair, font_path
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        real(real64), allocatable :: points(:, :)
        integer, allocatable :: starts(:), parent(:), skipped_code(:)
        logical, allocatable :: hole(:)
        real(real64) :: volume, kern, advance, right_edge
        real(real64) :: expected_with, expected_without, extent(2)
        real(c_float) :: bevel_used
        integer :: left_glyph, right_glyph, skipped
        logical :: ok, found

        font_path = SANS
        call font%load(font_path, error)
        if (.not. font%ready) then
            call expect("Adwaita Sans lesbar", .false.)
            return
        end if
        call find_kerned(font, PAIRS, pair, found)
        if (.not. found) then
            font_path = LIBERATION
            call font%load(font_path, error)
            call expect("Liberation Sans lesbar", font%ready)
            if (.not. font%ready) return
            call find_kerned(font, PAIRS, pair, found)
        end if
        call expect("Unterschneidung: Paar mit Kernwert gefunden", found)
        if (.not. found) return
        left_glyph = font%glyph_of(iachar(pair(1:1)))
        right_glyph = font%glyph_of(iachar(pair(2:2)))
        kern = real(font%kerning(left_glyph, right_glyph), real64) / real(font%units_per_em, real64)
        advance = real(font%advance_of(left_glyph), real64) / real(font%units_per_em, real64)
        call glyph_contours(font, right_glyph, 5.0e-4_real64, points, starts, hole, parent, ok)
        call expect("Unterschneidung: rechtes Zeichen hat Konturen", ok .and. size(starts) > 1)
        if (.not. ok .or. size(starts) <= 1) return
        right_edge = maxval(points(1, :))
        p%depth = 0.2_c_float
        p%align = 0
        call build_text_mesh(font_path, pair, p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Unterschneidung: Paar baut", ok)
        if (.not. ok) then
            write (*, '(2a)') "  Grund: ", error
            return
        end if
        call bounds(vertices, extent)
        expected_with = advance + kern + right_edge
        expected_without = advance + right_edge
        call expect("Unterschneidung: zweites Zeichen um den Kernwert verschoben", &
                    abs(extent(2) - expected_with) < 2e-4_real64)
        call expect("Unterschneidung: Verschiebung ist nicht null", abs(extent(2) - expected_without) > 1e-3_real64)
    end subroutine kerning

    ! Ausrichtung: Mitte und rechts verschieben alle Punkte um die halbe beziehungsweise ganze Zeilenbreite.
    subroutine alignment()
        type(font_file) :: font
        type(text_parameters) :: p
        real(c_float), allocatable :: vertices(:, :)
        integer(c_int32_t), allocatable :: indices(:)
        character(len=:), allocatable :: error
        real(real64) :: volume, width, left_bounds(2), center_bounds(2), right_bounds(2)
        integer, allocatable :: skipped_code(:)
        real(c_float) :: bevel_used
        integer :: skipped
        logical :: ok

        call font%load(SANS, error)
        if (.not. font%ready) return
        p%depth = 0.2_c_float
        width = advance_width(font, "Engine")
        p%align = 0
        call build_text_mesh(SANS, "Engine", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Ausrichtung: links baut", ok)
        if (.not. ok) then
            write (*, '(2a)') "  Grund: ", error
            return
        end if
        call bounds(vertices, left_bounds)
        p%align = 1
        call build_text_mesh(SANS, "Engine", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Ausrichtung: Mitte baut", ok)
        if (.not. ok) return
        call bounds(vertices, center_bounds)
        p%align = 2
        call build_text_mesh(SANS, "Engine", p, vertices, indices, volume, skipped, skipped_code, ok, error, bevel_used)
        call expect("Ausrichtung: rechts baut", ok)
        if (.not. ok) return
        call bounds(vertices, right_bounds)
        call expect("Ausrichtung: Mitte um die halbe Breite verschoben", &
                    abs((left_bounds(1) - center_bounds(1)) - 0.5_real64 * width) < 2e-4_real64)
        call expect("Ausrichtung: rechts um die ganze Breite verschoben", &
                    abs((left_bounds(1) - right_bounds(1)) - width) < 2e-4_real64)
    end subroutine alignment

    ! Eine Acht (Ring berührt sich in einem Punkt): glyph_mesh lehnt ab, ohne fatal zu sein; der Aufrufer lässt das
    ! Zeichen aus und meldet es.
    subroutine eight()
        real(real64), allocatable :: points(:, :)
        integer, allocatable :: starts(:), parent(:)
        logical, allocatable :: hole(:)
        type(text_parameters) :: p
        type(mesh_builder) :: raw
        character(len=:), allocatable :: error
        logical :: ok, fatal

        ! Zwei Quadrate, die sich in (0,1) berühren, als ein Ring; der Punkt (0,1) kommt zweimal vor.
        points = reshape([0.0_real64, 0.0_real64, 1.0_real64, 0.0_real64, 1.0_real64, 1.0_real64, &
                          0.0_real64, 1.0_real64, -1.0_real64, 1.0_real64, -1.0_real64, 2.0_real64, &
                          0.0_real64, 2.0_real64, 0.0_real64, 1.0_real64], [2, 8])
        starts = [1, 9]
        hole = [.false.]
        parent = [0]
        p%depth = 0.2_c_float
        call glyph_mesh(points, starts, hole, parent, p, 1.0_real64, [0.0_real64, 0.0_real64], raw, ok, error, fatal)
        call expect("Acht: abgelehnt statt abgestürzt", .not. ok)
        call expect("Acht: nicht als Maßfehler gemeldet", .not. fatal)
        call expect("Acht: Grund genannt", len(error) > 0)
    end subroutine eight

    ! Baut ein Zeichen mit glyph_mesh und finish_mesh; beides gehört zusammen, weil glyph_mesh rohe Dreiecke liefert.
    subroutine build_from_contours(points, starts, hole, parent, p, vertices, indices, volume, error, ok, fatal)
        real(real64), intent(in) :: points(:, :)
        integer, intent(in) :: starts(:), parent(:)
        logical, intent(in) :: hole(:)
        type(text_parameters), intent(in) :: p
        real(c_float), allocatable, intent(out) :: vertices(:, :)
        integer(c_int32_t), allocatable, intent(out) :: indices(:)
        real(real64), intent(out) :: volume
        character(len=:), allocatable, intent(out) :: error
        logical, intent(out) :: ok, fatal

        type(mesh_builder) :: raw
        integer, allocatable :: parts(:)

        call glyph_mesh(points, starts, hole, parent, p, real(p%em_size, real64), [0.0_real64, 0.0_real64], &
                        raw, ok, error, fatal)
        if (.not. ok) return
        call finish_mesh(raw, p%smooth_angle, vertices, indices, parts, volume, ok, error)
    end subroutine build_from_contours

    ! Geschlossen (jede Kante genau zweimal, entgegengesetzt) und nach außen orientiert (validate_mesh: positives
    ! Volumen je Komponente). Die Naht zwischen Vorder-/Rückseite und Seitenwand teilt Eckpunkte nur in der Normale,
    ! nicht im Ort; verglichen wird deshalb über die Orte.
    subroutine closed_mesh(vertices, indices, label, ok)
        real(c_float), intent(in) :: vertices(:, :)
        integer(c_int32_t), intent(in) :: indices(:)
        character(len=*), intent(in) :: label
        logical, intent(out) :: ok

        integer, allocatable :: map(:), unique(:), dirs(:)
        integer(int64), allocatable :: keys(:)
        real(real64) :: volume
        character(len=:), allocatable :: error
        integer :: i, j, e, at, a, b, n, swap_dir
        integer(int64) :: swap_key
        logical :: valid

        ok = .false.
        call unique_columns(vertices(1:3, :), map, unique)
        n = size(unique)
        allocate (keys(3 * size(indices) / 3), dirs(3 * size(indices) / 3))
        e = 0
        do i = 1, size(indices) / 3
            do j = 1, 3
                at = 3 * (i - 1) + j
                a = map(int(indices(at)) + 1)
                b = map(int(indices(3 * (i - 1) + mod(j, 3) + 1)) + 1)
                e = e + 1
                keys(e) = int(min(a, b), int64) * int(n + 1, int64) + int(max(a, b), int64)
                dirs(e) = merge(1, -1, a < b)
            end do
        end do
        ! Einfache Einfügesortierung; die Prüfnetze sind klein.
        do i = 2, e
            swap_key = keys(i)
            swap_dir = dirs(i)
            j = i - 1
            do while (j >= 1)
                if (keys(j) <= swap_key) exit
                keys(j + 1) = keys(j)
                dirs(j + 1) = dirs(j)
                j = j - 1
            end do
            keys(j + 1) = swap_key
            dirs(j + 1) = swap_dir
        end do
        if (mod(e, 2) /= 0) then
            write (*, '(2a)') "  ungerade Kantenzahl: ", label
            return
        end if
        do i = 1, e, 2
            if (keys(i) /= keys(i + 1)) then
                write (*, '(2a)') "  Kante nicht genau zweimal: ", label
                return
            end if
            if (dirs(i) + dirs(i + 1) /= 0) then
                write (*, '(2a)') "  Kante gleichgerichtet: ", label
                return
            end if
            if (i + 2 <= e) then
                if (keys(i) == keys(i + 2)) then
                    write (*, '(2a)') "  Kante mehrfach belegt: ", label
                    return
                end if
            end if
        end do
        call validate_mesh(vertices, indices, valid, volume, error)
        if (.not. valid) then
            write (*, '(4a)') "  Orientierung/Volumen (", label, "): ", error
            return
        end if
        ok = .true.
    end subroutine closed_mesh

    ! Fläche der Dreiecke, deren drei Eckpunkte auf der Ebene z liegen (Vorder- oder Rückseite).
    real(real64) function face_area(vertices, indices, z) result(area)
        real(c_float), intent(in) :: vertices(:, :)
        integer(c_int32_t), intent(in) :: indices(:)
        real(real64), intent(in) :: z

        real(real64) :: a(3), b(3), c(3)
        integer :: t, i1, i2, i3

        area = 0.0_real64
        do t = 1, size(indices) / 3
            i1 = int(indices(3 * (t - 1) + 1)) + 1
            i2 = int(indices(3 * (t - 1) + 2)) + 1
            i3 = int(indices(3 * (t - 1) + 3)) + 1
            if (abs(real(vertices(3, i1), real64) - z) > 1e-5_real64) cycle
            if (abs(real(vertices(3, i2), real64) - z) > 1e-5_real64) cycle
            if (abs(real(vertices(3, i3), real64) - z) > 1e-5_real64) cycle
            a = real(vertices(1:3, i1), real64)
            b = real(vertices(1:3, i2), real64)
            c = real(vertices(1:3, i3), real64)
            area = area + 0.5_real64 * norm2(cross3(b - a, c - a))
        end do
    end function face_area

    ! Alle Dreiecke auf der Ebene z zeigen in Richtung sign z.
    subroutine facing(vertices, indices, z, sign, ok)
        real(c_float), intent(in) :: vertices(:, :)
        integer(c_int32_t), intent(in) :: indices(:)
        real(real64), intent(in) :: z
        real(c_float), intent(in) :: sign
        logical, intent(out) :: ok

        real(real64) :: a(3), b(3), c(3), normal(3)
        integer :: t, i1, i2, i3, tested

        ok = .false.
        tested = 0
        do t = 1, size(indices) / 3
            i1 = int(indices(3 * (t - 1) + 1)) + 1
            i2 = int(indices(3 * (t - 1) + 2)) + 1
            i3 = int(indices(3 * (t - 1) + 3)) + 1
            if (abs(real(vertices(3, i1), real64) - z) > 1e-5_real64) cycle
            if (abs(real(vertices(3, i2), real64) - z) > 1e-5_real64) cycle
            if (abs(real(vertices(3, i3), real64) - z) > 1e-5_real64) cycle
            a = real(vertices(1:3, i1), real64)
            b = real(vertices(1:3, i2), real64)
            c = real(vertices(1:3, i3), real64)
            normal = cross3(b - a, c - a)
            tested = tested + 1
            if (normal(3) * real(sign, real64) <= 0.0_real64) return
        end do
        ok = tested > 0
    end subroutine facing

    ! Auf der Vorderseite hat der obere Rand (größtes y) das kleinere v; so zeigt eine Textur aufrecht.
    subroutine uv_down(vertices, indices, ok)
        real(c_float), intent(in) :: vertices(:, :)
        integer(c_int32_t), intent(in) :: indices(:)
        logical, intent(out) :: ok

        real(real64) :: zfront, y, v, high_y, low_y, high_v, low_v
        integer :: t, k, idx

        ok = .false.
        if (size(vertices, 1) < 8) return
        zfront = real(maxval(vertices(3, :)), real64)
        high_y = -huge(1.0_real64)
        low_y = huge(1.0_real64)
        high_v = 0.0_real64
        low_v = 0.0_real64
        do t = 1, size(indices) / 3
            idx = int(indices(3 * (t - 1) + 1)) + 1
            if (abs(real(vertices(3, idx), real64) - zfront) > 1e-5_real64) cycle
            idx = int(indices(3 * (t - 1) + 2)) + 1
            if (abs(real(vertices(3, idx), real64) - zfront) > 1e-5_real64) cycle
            idx = int(indices(3 * (t - 1) + 3)) + 1
            if (abs(real(vertices(3, idx), real64) - zfront) > 1e-5_real64) cycle
            do k = 1, 3
                idx = int(indices(3 * (t - 1) + k)) + 1
                y = real(vertices(2, idx), real64)
                v = real(vertices(8, idx), real64)
                if (y > high_y) then
                    high_y = y
                    high_v = v
                end if
                if (y < low_y) then
                    low_y = y
                    low_v = v
                end if
            end do
        end do
        if (high_y <= low_y) return
        ok = high_v < low_v
    end subroutine uv_down

    pure function cross3(a, b) result(c)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross3

    ! Kleinster und größter x-Wert des Netzes.
    subroutine bounds(vertices, extent)
        real(c_float), intent(in) :: vertices(:, :)
        real(real64), intent(out) :: extent(2)

        extent = [minval(real(vertices(1, :), real64)), maxval(real(vertices(1, :), real64))]
    end subroutine bounds

    ! Sucht ein Zeichenpaar, für das die Schrift eine Unterschneidung führt.
    subroutine find_kerned(font, pairs, pair, found)
        type(font_file), intent(in) :: font
        character(len=*), intent(in) :: pairs
        character(len=:), allocatable, intent(out) :: pair
        logical, intent(out) :: found

        integer :: i, left_glyph, right_glyph

        found = .false.
        pair = ""
        do i = 1, len(pairs) - 1
            left_glyph = font%glyph_of(iachar(pairs(i:i)))
            right_glyph = font%glyph_of(iachar(pairs(i + 1:i + 1)))
            if (left_glyph <= 0 .or. right_glyph <= 0) cycle
            if (font%kerning(left_glyph, right_glyph) == 0) cycle
            pair = pairs(i:i + 1)
            found = .true.
            return
        end do
    end subroutine find_kerned

    ! Zeilenbreite wie build_text_mesh sie rechnet (Vorschub und Unterschneidung in Geviert).
    real(real64) function advance_width(font, text) result(width)
        type(font_file), intent(in) :: font
        character(len=*), intent(in) :: text

        integer, allocatable :: codes(:)
        integer :: i, g, prev

        codes = utf8_to_codes(text)
        width = 0.0_real64
        prev = 0
        do i = 1, size(codes)
            g = font%glyph_of(codes(i))
            if (g <= 0) cycle
            if (prev > 0) width = width + real(font%kerning(prev, g), real64) / real(font%units_per_em, real64)
            width = width + real(font%advance_of(g), real64) / real(font%units_per_em, real64)
            prev = g
        end do
    end function advance_width

end program text_mesh_check
