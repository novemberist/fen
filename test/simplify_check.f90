! Area: assets
! Modultest für simplify: Netze, deren Ergebnis sich von Hand nachrechnen lässt, und (über model_detail) eingecheckte
! Testmodelle mit doppelseitigen Teilen, Lichtkarte, Teilen an Knoten, Verformungen und Haut über Knochen.
program simplify_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64, real64
    use :: model_detail, only: build_model_lods, lods_from_levels, model_simplify_input
    use :: model_reader, only: load_model_file
    use :: model_source, only: source_lod, source_model
    use :: simplify
    implicit none

    real(real64), parameter :: PI = 3.14159265358979323846_real64

    integer :: failures

    failures = 0
    call flat_grids()
    call cube()
    call sphere()
    call two_parts()
    call cylinder()
    call repeatable()
    call odd_inputs()
    call morph_bump()
    call joint_rule()
    call models()

    if (failures > 0) then
        print '(a, i0, a)', "simplify_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "simplify_check: alle Prüfungen bestanden"

contains

    ! Ebenes Gitter aus 10 mal 10 Feldern (200 Dreiecke, 121 Eckpunkte).
    subroutine flat_grids()
        type(simplify_mesh) :: mesh
        type(simplify_level) :: level
        type(simplify_report) :: report
        integer :: i, used_corners
        logical :: border_kept
        logical, allocatable :: used(:)

        ! Fester Rand: Die 81 inneren Eckpunkte fallen alle weg, jeder nimmt zwei Dreiecke mit. Die 40 Eckpunkte des
        ! Rands tragen als Vieleck 38 Dreiecke; weniger lässt der Rand nicht zu.
        call grid(mesh, 10, 10)
        allocate (mesh%fixed(121))
        do i = 1, 121
            mesh%fixed(i) = modulo(i - 1, 11) == 0 .or. modulo(i - 1, 11) == 10 .or. i <= 11 .or. i > 110
        end do
        call simplify_once(mesh, 0, -1.0_real64, level, report)
        call check("Gitter mit festem Rand: 81 innen, 40 fest", report%kinds(KIND_INNER) == 81 &
                   .and. report%kinds(KIND_FIXED) == 40 .and. report%triangles == 200)
        call check("Gitter mit festem Rand: 38 Dreiecke", level%triangles == 38 .and. size(level%indices) == 114)
        call check("Gitter mit festem Rand: 81 Kollapse", report%collapses == 81)
        call check("Gitter mit festem Rand: Fehler 0", level%error <= 1.0e-12_real64)
        call used_vertices(level, 121, used)
        border_kept = .true.
        do i = 1, 121
            if (mesh%fixed(i) .neqv. used(i)) border_kept = .false.
        end do
        call check("Gitter mit festem Rand: genau der Rand bleibt", border_kept)
        call check("Gitter mit festem Rand: Fläche bleibt 100", abs(area_of(mesh, level) - 100.0_real64) < 1.0e-9_real64)
        if (level%triangles /= 38) print '(a, i0, a, i0)', "  Dreiecke ", level%triangles, ", Kollapse ", report%collapses

        ! Ohne festen Rand: Entlang der geraden Seiten kostet ein Kollaps nichts, an den Ecken hält die Ebene der
        ! zweiten Seite dagegen. Es bleiben die vier Ecken und zwei Dreiecke.
        deallocate (mesh%fixed)
        call simplify_once(mesh, 2, -1.0_real64, level, report)
        call check("Gitter mit freiem Rand: 81 innen, 40 Rand", report%kinds(KIND_INNER) == 81 &
                   .and. report%kinds(KIND_BORDER) == 40)
        call check("Gitter mit freiem Rand: 2 Dreiecke", level%triangles == 2)
        call check("Gitter mit freiem Rand: Fehler 0", level%error <= 1.0e-12_real64)
        call used_vertices(level, 121, used)
        used_corners = count([used(1), used(11), used(111), used(121)])
        call check("Gitter mit freiem Rand: die vier Ecken bleiben", used_corners == 4 .and. count(used) == 4)
        call check("Gitter mit freiem Rand: Fläche bleibt 100", abs(area_of(mesh, level) - 100.0_real64) < 1.0e-9_real64)
        if (level%triangles /= 2) print '(a, i0, a, es10.3)', "  Dreiecke ", level%triangles, ", Fehler ", level%error

        ! Mit einer Fehlergrenze von 0 bleibt dasselbe stehen, auch wenn das Ziel 0 Dreiecke verlangt: Eine Ecke
        ! aufzugeben kostet ihren Abstand zur anderen Seite.
        call simplify_once(mesh, 0, 0.0_real64, level, report)
        call check("Gitter mit freiem Rand und Fehlergrenze 0: 2 Dreiecke", level%triangles == 2)
        call simplify_once(mesh, 0, -1.0_real64, level, report)
        call check("ohne Grenze kostet die erste Ecke Fehler", level%triangles < 2 .and. level%error > 0.1_real64)
    end subroutine flat_grids

    ! Würfel mit eigenen Normalen je Seite: An jeder Ecke liegen drei Eckpunkte, alles ist verwickelt.
    subroutine cube()
        type(simplify_mesh) :: mesh
        type(simplify_level) :: level
        type(simplify_level), allocatable :: levels(:)
        type(simplify_report) :: report
        real(c_float) :: corners(3, 4), normal(3)
        integer :: side, axis, k, sign_of, base
        integer, parameter :: QUAD(6) = [0, 1, 2, 0, 2, 3]

        allocate (mesh%positions(3, 24), mesh%attributes(3, 24), mesh%indices(36), mesh%part_first(1), mesh%part_count(1))
        mesh%normal_row = 1
        do side = 1, 6
            axis = (side + 1) / 2
            sign_of = merge(1, -1, modulo(side, 2) == 1)
            normal = 0.0_c_float
            normal(axis) = real(sign_of, c_float)
            do k = 1, 4
                corners(axis, k) = real(sign_of, c_float)
                corners(modulo(axis, 3) + 1, k) = merge(1.0_c_float, -1.0_c_float, k == 2 .or. k == 3)
                corners(modulo(axis + 1, 3) + 1, k) = merge(1.0_c_float, -1.0_c_float, k >= 3) * real(sign_of, c_float)
            end do
            base = 4 * (side - 1)
            mesh%positions(:, base + 1:base + 4) = corners
            mesh%attributes(:, base + 1:base + 4) = spread(normal, 2, 4)
            mesh%indices(6 * (side - 1) + 1:6 * side) = int(base + QUAD, c_int32_t)
        end do
        mesh%part_first = 0
        mesh%part_count = 36
        call simplify_once(mesh, 0, -1.0_real64, level, report)
        call check("Würfel: 24 Eckpunkte, alle verwickelt", report%kinds(KIND_TANGLED) == 24)
        call check("Würfel bleibt 12 Dreiecke", level%triangles == 12 .and. report%collapses == 0)
        call check("Würfel: Indizes unverändert", all(level%indices == mesh%indices))
        call simplify_chain(mesh, levels, report)
        call check("Würfel: keine Stufe (unter 64 Dreiecken)", size(levels) == 0 .and. report%valid)
    end subroutine cube

    ! Kugel aus einem Ikosaeder, viermal unterteilt (5120 Dreiecke). Die Dreiecke bringen ihre Eckpunkte einzeln
    ! mit: Dass gleiche Eckpunkte als einer gelten, ist damit mitgeprüft.
    subroutine sphere()
        type(simplify_mesh) :: mesh
        type(simplify_level) :: level
        type(simplify_level), allocatable :: levels(:)
        type(simplify_report) :: report
        real(real64) :: patch, edge, around, depth, deepest
        integer :: i

        call icosphere(mesh, 4)
        call simplify_once(mesh, 1280, -1.0_real64, level, report)
        call check("Kugel: 2562 Eckpunkte, alle innen", report%kinds(KIND_INNER) == 2562 .and. sum(report%kinds) == 2562 &
                   .and. report%triangles == 5120)
        call check("Kugel erreicht das Ziel von 1280 Dreiecken", level%triangles == 1280)
        ! Abstand von Sehne und Bogen: 1280 gleichseitige Dreiecke auf der Einheitskugel haben je die Fläche
        ! 4 pi / 1280, daraus Kante und Umkreis; die Mitte eines solchen Dreiecks liegt um 1 - Wurzel(1 - Umkreis²)
        ! unter der Kugel.
        patch = 4.0_real64 * PI / 1280.0_real64
        edge = sqrt(4.0_real64 * patch / sqrt(3.0_real64))
        around = edge / sqrt(3.0_real64)
        depth = 1.0_real64 - sqrt(1.0_real64 - around**2)
        ! Die tiefste Stelle der Stufe selbst: der Abstand von Sehne und Bogen an ihrem größten Dreieck. Der gemeldete
        ! Fehler ist ein Mittel über Ebenen und liegt darunter, aber in derselben Größe.
        deepest = dent(mesh, level)
        call check("Kugel: Fehler unter dem Abstand von Sehne und Bogen der Stufe, über einem Viertel davon", &
                   level%error < deepest .and. level%error > 0.25_real64 * deepest)
        ! Das unregelmäßige Ergebnis schneidet tiefer ein als das gleichmäßige, aber nicht beliebig.
        call check("Kugel: tiefste Stelle unter dem Vierfachen des gleichmäßigen Netzes", deepest > depth &
                   .and. deepest < 4.0_real64 * depth)
        call check("Kugel: kein Dreieck klappt um", outward(mesh, level))
        call check("Kugel: geschlossen", closed(level, size(mesh%positions, 2)))
        print '(a, f8.5, a, f8.5, a, f8.5)', "  Kugel, 1280 Dreiecke: Fehler ", level%error, ", tiefste Stelle ", deepest, &
            ", gleichmäßig wären es ", depth

        call simplify_chain(mesh, levels, report)
        call check("Kugel: Kette mit drei Stufen", size(levels) == 3)
        do i = 1, size(levels)
            ! Die ersten beiden Stufen erreichen ihr Ziel; die dritte hält die Fehlergrenze vorher auf.
            if (i < 3) call check("Kugel: Stufe hat ein Viertel der vorigen", 4**i * levels(i)%triangles == 5120)
            if (i == 3) call check("Kugel: dritte Stufe spart mindestens 30 %", 10 * levels(i)%triangles <= 7 * 320)
            call check("Kugel: Fehler wächst mit der Stufe und bleibt unter 5 % des Radius", &
                       levels(i)%error <= 0.05_real64 .and. levels(i)%error > merge(0.0_real64, levels(max(i - 1, 1))%error, i == 1))
            call check("Kugel: Fehler der Stufe unter ihrer tiefsten Stelle, über einem Viertel davon", &
                       levels(i)%error < dent(mesh, levels(i)) .and. levels(i)%error > 0.25_real64 * dent(mesh, levels(i)))
            call check("Kugel: Stufe geschlossen, nichts umgeklappt", closed(levels(i), size(mesh%positions, 2)) &
                       .and. outward(mesh, levels(i)))
            print '(a, i0, a, i0, a, f8.5, a, f8.5)', "  Kugel, Stufe ", i, ": ", levels(i)%triangles, " Dreiecke, Fehler ", &
                levels(i)%error, ", tiefste Stelle ", dent(mesh, levels(i))
        end do
    end subroutine sphere

    ! Zwei Gitter nebeneinander als zwei Teile; an der gemeinsamen Kante liegen je zwei Eckpunkte am selben Ort.
    subroutine two_parts()
        type(simplify_mesh) :: left, mesh
        type(simplify_level) :: level
        type(simplify_report) :: report
        logical, allocatable :: used(:)
        integer :: i, n, edge_kept

        call grid(left, 6, 6)
        n = size(left%positions, 2)
        allocate (mesh%positions(3, 2 * n), mesh%indices(2 * size(left%indices)), mesh%part_first(2), mesh%part_count(2))
        mesh%positions(:, :n) = left%positions
        mesh%positions(:, n + 1:) = left%positions
        mesh%positions(1, n + 1:) = left%positions(1, :) + 6.0_c_float
        mesh%indices(:size(left%indices)) = left%indices
        mesh%indices(size(left%indices) + 1:) = left%indices + int(n, c_int32_t)
        mesh%part_first = [0, size(left%indices)]
        mesh%part_count = size(left%indices)
        call simplify_once(mesh, 0, 0.0_real64, level, report)
        call check("zwei Teile: 14 Eckpunkte an der Teilgrenze", report%kinds(KIND_PART_EDGE) == 14)
        call used_vertices(level, 2 * n, used)
        edge_kept = 0
        do i = 1, 2 * n
            if (mesh%positions(1, i) == 6.0_c_float .and. used(i)) edge_kept = edge_kept + 1
        end do
        call check("zwei Teile: alle Eckpunkte der Teilgrenze bleiben", edge_kept == 14)
        call check("zwei Teile: jeder Teil behält seine Eckpunkte", &
                   all(level%indices(level%part_first(1) + 1:level%part_first(1) + level%part_count(1)) < n) .and. &
                   all(level%indices(level%part_first(2) + 1:level%part_first(2) + level%part_count(2)) >= n))
        ! Je Teil bleiben die sieben Eckpunkte der Grenze und die zwei Ecken gegenüber: ein Vieleck aus neun Ecken.
        call check("zwei Teile: je Teil 7 Dreiecke", all(level%part_count == 21) .and. level%triangles == 14)
        call check("zwei Teile: Fläche bleibt, keine Spalte", abs(area_of(mesh, level) - 72.0_real64) < 1.0e-9_real64)
        if (any(level%part_count /= 21)) print '(a, 2(1x, i0))', "  Indizes je Teil", level%part_count
    end subroutine two_parts

    ! Zylindermantel mit offenen Enden und einer Naht in den Texturkoordinaten: 16 Abschnitte im Umfang, 9 Ringe.
    subroutine cylinder()
        integer, parameter :: SEGMENTS = 16, RINGS = 9
        type(simplify_mesh) :: mesh
        type(simplify_level) :: level
        type(simplify_report) :: report
        real(real64) :: angle
        integer :: ring, segment, v, i, a, b, base, joined
        logical :: together, straddles
        real(c_float) :: u(3)

        allocate (mesh%positions(3, RINGS * (SEGMENTS + 1)), mesh%attributes(5, RINGS * (SEGMENTS + 1)))
        allocate (mesh%indices(6 * SEGMENTS * (RINGS - 1)), mesh%part_first(1), mesh%part_count(1))
        mesh%normal_row = 1
        do ring = 0, RINGS - 1
            do segment = 0, SEGMENTS
                v = ring * (SEGMENTS + 1) + segment + 1
                angle = 2.0_real64 * PI * real(modulo(segment, SEGMENTS), real64) / real(SEGMENTS, real64)
                mesh%positions(:, v) = real([cos(angle), real(ring, real64), sin(angle)], c_float)
                mesh%attributes(1:3, v) = real([cos(angle), 0.0_real64, sin(angle)], c_float)
                mesh%attributes(4:5, v) = [real(segment, c_float) / real(SEGMENTS, c_float), real(ring, c_float)]
            end do
        end do
        i = 0
        do ring = 0, RINGS - 2
            do segment = 0, SEGMENTS - 1
                base = ring * (SEGMENTS + 1) + segment
                mesh%indices(i + 1:i + 6) = int([base, base + SEGMENTS + 1, base + 1, &
                                                 base + 1, base + SEGMENTS + 1, base + SEGMENTS + 2], c_int32_t)
                i = i + 6
            end do
        end do
        mesh%part_first = 0
        mesh%part_count = size(mesh%indices)

        ! Entlang der Achse kostet nichts: Mit Fehlergrenze 0 fallen die sieben inneren Ringe weg, es bleiben die
        ! beiden Ränder mit 16 Vierecken.
        call simplify_once(mesh, 0, 1.0e-6_real64, level, report)
        call check("Zylinder: 14 Eckpunkte an der Naht, 30 am Rand, 4 verwickelt", report%kinds(KIND_SEAM) == 14 &
                   .and. report%kinds(KIND_BORDER) == 30 .and. report%kinds(KIND_TANGLED) == 4 &
                   .and. report%kinds(KIND_INNER) == 105)
        call check("Zylinder: 32 Dreiecke", level%triangles == 32)
        call check("Zylinder: Fehler 0", level%error <= 1.0e-6_real64)
        ! Beide Seiten der Naht gehen gemeinsam: Die Eckpunkte bei u = 0 und u = 1 eines Rings enden am selben Ort.
        together = .true.
        joined = 0
        do ring = 1, RINGS - 2
            a = ring * (SEGMENTS + 1) + 1
            b = a + SEGMENTS
            if ((report%follows(a) == a) .neqv. (report%follows(b) == b)) together = .false.
            if (any(mesh%positions(:, report%follows(a)) /= mesh%positions(:, report%follows(b)))) together = .false.
            if (report%follows(a) /= a) joined = joined + 1
            ! Jede Seite bleibt auf ihrer Seite.
            if (mesh%attributes(4, report%follows(a)) /= 0.0_c_float) together = .false.
            if (mesh%attributes(4, report%follows(b)) /= 1.0_c_float) together = .false.
        end do
        call check("Zylinder: beide Seiten der Naht kollabieren gemeinsam", together .and. joined == 7)
        straddles = .false.
        do i = 1, size(level%indices), 3
            u = mesh%attributes(4, level%indices(i:i + 2) + 1)
            if (maxval(u) - minval(u) > 0.5_c_float) straddles = .true.
        end do
        call check("Zylinder: kein Dreieck mit Texturkoordinaten über die Naht", .not. straddles)
        call check("Zylinder: kein Dreieck klappt um", outward(mesh, level, 2))
        call check("Zylinder: Mantelfläche bleibt", abs(area_of(mesh, level) - area_of_fine(mesh)) < 1.0e-5_real64)
        if (level%triangles /= 32) print '(a, i0, a, 6(1x, i0))', "  Dreiecke ", level%triangles, ", Arten", report%kinds

        ! Mit Fehler darf auch der Umfang gröber werden; die Naht bleibt dicht und auf ihrer Seite.
        call simplify_once(mesh, 16, 0.2_real64, level, report)
        straddles = .false.
        do i = 1, size(level%indices), 3
            u = mesh%attributes(4, level%indices(i:i + 2) + 1)
            if (maxval(u) - minval(u) > 0.5_c_float) straddles = .true.
        end do
        call check("Zylinder mit Fehler: weniger Dreiecke, keines über die Naht, keines umgeklappt", level%triangles < 32 &
                   .and. .not. straddles .and. outward(mesh, level, 2))
        i = single_edges(level, size(mesh%positions, 2), .true., mesh, joined)
        call check("Zylinder mit Fehler: nur die beiden Ränder sind offen", i > 0 .and. joined == 0)
    end subroutine cylinder

    ! Zweimal gerechnet ergibt bitgleich dasselbe, auch aus mehreren Threads zugleich.
    subroutine repeatable()
        type(simplify_mesh) :: mesh
        type(simplify_level), allocatable :: first(:), again(:), threaded(:, :)
        type(simplify_report) :: report
        type(simplify_level), allocatable :: mine(:)
        type(simplify_report) :: my_report
        integer :: i, k
        logical :: same

        call icosphere(mesh, 3)
        ! Ein wenig verbeult, damit Kosten nicht reihenweise gleich sind.
        do i = 1, size(mesh%positions, 2)
            mesh%positions(:, i) = mesh%positions(:, i) * (1.0_c_float + 0.05_c_float * sin(7.0_c_float * mesh%positions(1, i)) &
                                                           * cos(5.0_c_float * mesh%positions(2, i)))
        end do
        call simplify_chain(mesh, first, report)
        call simplify_chain(mesh, again, report)
        call check("zweimal gerechnet: gleich viele Stufen", size(first) == size(again) .and. size(first) >= 2)
        same = size(first) == size(again)
        if (same) then
            do i = 1, size(first)
                if (.not. equal_levels(first(i), again(i))) same = .false.
            end do
        end if
        call check("zweimal gerechnet: bitgleich", same)

        allocate (threaded(3, 4))
        same = .true.
        !$omp parallel do num_threads(4) private(mine, my_report, i) schedule(static, 1)
        do k = 1, 4
            call simplify_chain(mesh, mine, my_report)
            do i = 1, min(size(mine), 3)
                threaded(i, k) = mine(i)
            end do
            if (size(mine) /= size(first)) then
                !$omp critical
                same = .false.
                !$omp end critical
            end if
        end do
        !$omp end parallel do
        if (same) then
            do k = 1, 4
                do i = 1, size(first)
                    if (.not. equal_levels(first(i), threaded(i, k))) same = .false.
                end do
            end do
        end if
        call check("aus vier Threads zugleich gerechnet: bitgleich", same)
    end subroutine repeatable

    ! Leere Teile, Eingaben, die nicht zusammenpassen, Dreiecke ohne Fläche.
    subroutine odd_inputs()
        type(simplify_mesh) :: mesh, broken
        type(simplify_level) :: level
        type(simplify_level), allocatable :: levels(:)
        type(simplify_report) :: report

        call grid(mesh, 8, 8)
        ! Ein Teil mit 0 Dreiecken vor und einer hinter dem Gitter.
        deallocate (mesh%part_first, mesh%part_count)
        mesh%part_first = [0, 0, size(mesh%indices)]
        mesh%part_count = [0, size(mesh%indices), 0]
        call simplify_once(mesh, 2, 0.0_real64, level, report)
        call check("Teil mit 0 Dreiecken: gerechnet", report%valid .and. level%triangles == 2)
        call check("Teil mit 0 Dreiecken: bleibt leer", size(level%part_count) == 3 .and. level%part_count(1) == 0 &
                   .and. level%part_count(3) == 0 .and. level%part_count(2) == 6)
        call simplify_chain(mesh, levels, report)
        call check("Teil mit 0 Dreiecken: Kette entsteht", size(levels) >= 1)

        ! Der mittlere Teil bleibt fein: nichts ändert sich.
        mesh%part_kept = [.false., .true., .false.]
        call simplify_once(mesh, 0, -1.0_real64, level, report)
        call check("Teil, der fein bleibt: alle Eckpunkte fest, alle Dreiecke da", report%kinds(KIND_FIXED) == 81 &
                   .and. level%triangles == 128 .and. all(level%indices == mesh%indices))
        deallocate (mesh%part_kept)

        ! Doppelseitig zählt doppelt.
        mesh%part_sides = [1, 2, 1]
        call simplify_once(mesh, 4, 0.0_real64, level, report)
        call check("doppelseitiger Teil: Dreiecke zählen doppelt", report%triangles == 256 .and. level%triangles == 4 &
                   .and. level%part_count(2) == 6)
        deallocate (mesh%part_sides)

        ! Gar kein Dreieck.
        broken = mesh
        broken%part_count = 0
        call simplify_chain(broken, levels, report)
        call check("ohne Dreiecke: gültig, keine Stufe", report%valid .and. size(levels) == 0)

        broken = mesh
        broken%indices(5) = 81_c_int32_t
        call simplify_chain(broken, levels, report)
        call check("Index außerhalb der Eckpunkte: abgelehnt", .not. report%valid .and. size(levels) == 0)
        broken = mesh
        broken%part_count(2) = size(mesh%indices) + 3
        call simplify_chain(broken, levels, report)
        call check("Teil über die Indizes hinaus: abgelehnt", .not. report%valid .and. size(levels) == 0)
        broken = mesh
        broken%part_first(3) = 3
        broken%part_count(3) = 3
        call simplify_chain(broken, levels, report)
        call check("Teile, die sich überschneiden: abgelehnt", .not. report%valid)
        broken = mesh
        broken%normal_row = 1
        call simplify_chain(broken, levels, report)
        call check("Zeile der Normalen ohne Attribute: abgelehnt", .not. report%valid)

        ! Ein Eckpunkt ohne brauchbaren Ort bleibt fest, der Rest wird vereinfacht.
        broken = mesh
        broken%positions(2, 41) = huge(1.0_c_float)
        broken%positions(2, 41) = broken%positions(2, 41) * 2.0_c_float
        call simplify_once(broken, 0, 0.0_real64, level, report)
        call check("unendlicher Ort: Eckpunkt fest, kein Abbruch", report%valid .and. report%kinds(KIND_FIXED) == 1 &
                   .and. level%triangles < 128 .and. any(level%indices == 40))
    end subroutine odd_inputs

    ! ---------------------------------------------------------------------------------------------------------
    ! Attribute und Sonderfälle
    ! ---------------------------------------------------------------------------------------------------------

    ! Eine Verformung hebt den mittleren Eckpunkt eines ebenen Gitters um 1. In der Ruhelage kostet dort jeder
    ! Kollaps nichts; in der verformten Lage steht eine Pyramide aus sechs Dreiecken.
    subroutine morph_bump()
        type(simplify_mesh) :: mesh
        type(simplify_level) :: level
        type(simplify_report) :: report
        logical, allocatable :: used(:)
        integer, parameter :: MIDDLE = 41, AROUND(6) = [40, 42, 32, 50, 33, 49]

        call grid(mesh, 8, 8)
        allocate (mesh%attributes(6, 81))
        mesh%attributes = 0.0_c_float
        mesh%attributes(2, MIDDLE) = 1.0_c_float
        mesh%morph_row = 1
        mesh%morph_count = 1
        call simplify_once(mesh, 2, 1.0e-6_real64, level, report)
        call used_vertices(level, 81, used)
        call check("Verformung: die Spitze und ihre sechs Nachbarn bleiben", used(MIDDLE) .and. all(used(AROUND)))
        call check("Verformung: sonst bleiben nur die vier Ecken", count(used) == 11 .and. level%triangles == 16)
        call check("Verformung: Rauminhalt unter der verformten Fläche bleibt 1", &
                   abs(swell(mesh, level) - 1.0_real64) < 1.0e-9_real64)
        call check("Verformung: Fehler 0", level%error <= 1.0e-6_real64)
        if (count(used) /= 11) print '(a, i0, a, i0)', "  Eckpunkte ", count(used), ", Dreiecke ", level%triangles

        ! Ohne Fehlergrenze fällt die Beule, und der Fehler der Stufe nennt es.
        call simplify_once(mesh, 2, -1.0_real64, level, report)
        call check("Verformung ohne Fehlergrenze: 2 Dreiecke, Fehler nennt die verlorene Beule", level%triangles == 2 &
                   .and. level%error > 0.1_real64)
        ! Zur Gegenprobe: Ohne die Verformung ist dasselbe Gitter frei.
        mesh%morph_count = 0
        mesh%morph_row = 0
        call simplify_once(mesh, 2, 1.0e-6_real64, level, report)
        call check("ohne Verformung: 2 Dreiecke, Fehler 0", level%triangles == 2 .and. level%error <= 1.0e-6_real64)
    end subroutine morph_bump

    ! Rauminhalt zwischen Ruhelage und verformter Fläche eines ebenen Netzes: Grundfläche mal mittlere Hebung.
    function swell(mesh, level) result(volume)
        type(simplify_mesh), intent(in) :: mesh
        type(simplify_level), intent(in) :: level
        real(real64) :: volume

        real(real64) :: p(3, 3)
        integer :: i

        volume = 0.0_real64
        do i = 1, size(level%indices), 3
            p = real(mesh%positions(:, level%indices(i:i + 2) + 1), real64)
            volume = volume + 0.5_real64 * sqrt(sum(cross(p(:, 2) - p(:, 1), p(:, 3) - p(:, 1))**2)) &
                     * real(sum(mesh%attributes(mesh%morph_row + 1, level%indices(i:i + 2) + 1)), real64) / 3.0_real64
        end do
    end function swell

    ! Ebenes Gitter 12 mal 4, links an Gelenk 0, rechts an Gelenk 1, die mittlere Spalte an beiden zur Hälfte. Alle
    ! Kollapse kosten in der Ruhelage nichts; die Reihenfolge bestimmen allein die Gelenke.
    subroutine joint_rule()
        type(simplify_mesh) :: mesh
        type(simplify_level) :: level
        type(simplify_report) :: report
        integer :: v, x
        logical :: stayed

        call grid(mesh, 12, 4)
        allocate (mesh%attributes(8, 65))
        mesh%attributes = 0.0_c_float
        mesh%joint_row = 1
        do v = 1, 65
            x = modulo(v - 1, 13)
            if (x < 6) then
                mesh%attributes(5, v) = 1.0_c_float
            else if (x == 6) then
                mesh%attributes(2, v) = 1.0_c_float
                mesh%attributes(5:6, v) = 0.5_c_float
            else
                mesh%attributes(1, v) = 1.0_c_float
                mesh%attributes(5, v) = 1.0_c_float
            end if
        end do
        ! Ohne Gelenkgrenzen zu überschreiten, bleiben die vier Ecken und die beiden Enden der mittleren Spalte: ein
        ! Sechseck aus vier Dreiecken.
        call simplify_once(mesh, 4, 0.0_real64, level, report)
        call check("Gelenke: 4 Dreiecke ohne einen Kollaps über Gelenkgrenzen", level%triangles == 4 .and. report%crossed == 0)
        stayed = .true.
        do v = 1, 65
            if (any(mesh%attributes(:, report%follows(v)) /= mesh%attributes(:, v))) stayed = .false.
        end do
        call check("Gelenke: jeder Eckpunkt endet an einem mit denselben Gelenken und Gewichten", stayed)
        if (level%triangles /= 4) print '(a, i0, a, i0)', "  Dreiecke ", level%triangles, ", über Grenzen ", report%crossed
        ! Weiter geht es nur über die Grenzen; das kommt zuletzt und wird gezählt.
        call simplify_once(mesh, 2, 0.0_real64, level, report)
        call check("Gelenke: 2 Dreiecke nur über Gelenkgrenzen, gezählt", level%triangles == 2 .and. report%crossed == 2)
        if (report%crossed /= 2) print '(a, i0)', "  über Grenzen ", report%crossed
    end subroutine joint_rule

    ! Eingecheckte Testmodelle über den Lader; die kleinen werden hier feiner unterteilt (refine), damit Stufen
    ! entstehen können.
    subroutine models()
        type(source_model) :: model
        type(simplify_mesh) :: mesh
        type(simplify_level), allocatable :: levels(:)
        type(simplify_level) :: levels_one(2)
        type(source_lod), allocatable :: lods(:)
        type(simplify_report) :: report, plain_report
        integer, allocatable :: mirror(:)
        character(len=:), allocatable :: error
        real(real64) :: fine_area, fine_patch, plain_error
        integer :: i, p, crossed, plain_crossed
        logical :: fine

        ! Doppelseitige Tafel: zwei Hälften, die vordere die umgekehrte Fassung der hinteren.
        if (.not. load_model_file("assets/models/banner.gltf", model, error)) then
            call check("banner.gltf ist ladbar", .false.)
        else
            call check("banner.gltf: der Lader merkt sich die beiden Seiten", size(model%parts) == 2 &
                       .and. model%parts(1)%sides == 2 .and. model%parts(2)%sides == 1)
            call refine(model, 4)
            call check("banner.gltf, viermal unterteilt: 1024 und 512 Dreiecke", model%parts(1)%index_count == 3072 &
                       .and. model%parts(2)%index_count == 1536 .and. mirrored(model, model%mesh%indices, 0, 3072))
            fine_area = surface(model, model%mesh%indices)
            call build_model_lods(model, report)
            call check("banner.gltf: drei Stufen", size(model%lods) == 3)
            do i = 1, size(model%lods)
                associate (lod => model%lods(i))
                    call check("banner.gltf: Stufe in sich stimmig", sound(model, lod))
                    call check("banner.gltf: Paare spiegelgleicher Dreiecke in jeder Stufe", lod%index_count(1) > 0 &
                               .and. mirrored(model, lod%indices, lod%first_index(1), lod%index_count(1)))
                    call check("banner.gltf: Fläche bleibt, Fehler 0", abs(surface(model, lod%indices) - fine_area) < 1.0e-4_real64 &
                               .and. lod%error <= 1.0e-6_c_float)
                    call check("banner.gltf: höchstens ein Viertel der vorigen Stufe", 4**i * lod%triangles <= 1536)
                    print '(a, i0, a, i0, a, 2(1x, i0))', "  banner.gltf, Stufe ", i, ": ", lod%triangles, " Dreiecke, Indizes je Teil", &
                        lod%index_count
                end associate
            end do
            ! So weit es ohne Fehler geht: Es bleibt die Tafel aus der Datei, zwei Dreiecke je Seite.
            call model_simplify_input(model, mesh, mirror)
            allocate (levels(1))
            call simplify_once(mesh, 0, 1.0e-6_real64, levels(1), report)
            call lods_from_levels(model, mesh, mirror, levels, lods)
            call check("banner.gltf: ohne Fehler bis auf die Tafel aus der Datei", all(lods(1)%index_count == [12, 6]) &
                       .and. mirrored(model, lods(1)%indices, 0, 12) .and. lods(1)%triangles == 6)
            if (any(lods(1)%index_count /= [12, 6])) print '(a, 2(1x, i0), a, es9.2)', "  Indizes je Teil", lods(1)%index_count, &
                ", Fehler ", lods(1)%error
            deallocate (levels)
        end if

        ! Raum mit Lichtkarte: Die zweite Texturkoordinate hat eigene Inseln je Wand; ihre Ränder sind Nähte.
        if (.not. load_model_file("assets/models/lit_room.gltf", model, error)) then
            call check("lit_room.gltf ist ladbar", .false.)
        else
            call check("lit_room.gltf hat eine zweite Texturkoordinate", allocated(model%mesh%second_uv))
            call refine(model, 3)
            fine_area = surface(model, model%mesh%indices)
            fine_patch = patches(model, model%mesh%indices)
            call build_model_lods(model, report)
            call check("lit_room.gltf, dreimal unterteilt: Stufen entstehen", size(model%lods) >= 2 .and. report%triangles == 1024)
            do i = 1, size(model%lods)
                associate (lod => model%lods(i))
                    call check("lit_room.gltf: Stufe in sich stimmig", sound(model, lod))
                    call check("lit_room.gltf: Fläche der Wände bleibt", abs(surface(model, lod%indices) - fine_area) < 1.0e-3_real64)
                    call check("lit_room.gltf: die Inseln der Lichtkarte behalten ihre Ränder", &
                               abs(patches(model, lod%indices) - fine_patch) < 1.0e-5_real64 .and. islands_kept(model, lod%indices))
                    print '(a, i0, a, i0, a, es9.2, a, f8.5, a, f8.5)', "  lit_room.gltf, Stufe ", i, ": ", lod%triangles, &
                        " Dreiecke, Fehler ", lod%error, ", Fläche in der Lichtkarte ", patches(model, lod%indices), " von ", fine_patch
                end associate
            end do
            print '(a, 6(1x, i0))', "  lit_room.gltf, Eckpunkte je Art:", report%kinds
        end if

        ! Figur aus starren Teilen an Knoten: Jeder Teil liegt im Raum seines Knotens.
        if (.not. load_model_file("assets/models/walker.glb", model, error)) then
            call check("walker.glb ist ladbar", .false.)
        else
            call check("walker.glb: sechs Teile an Knoten, keine Haut", size(model%parts) == 6 .and. all(model%parts%node > 0) &
                       .and. all(model%parts%skin == 0))
            call refine(model, 3)
            call build_model_lods(model, report)
            call check("walker.glb, dreimal unterteilt: Stufen entstehen", size(model%lods) >= 2 .and. report%triangles == 4608)
            call check("walker.glb: kein Teil hält einen anderen fest (jeder in seinem Raum)", report%kinds(KIND_PART_EDGE) == 0)
            do i = 1, size(model%lods)
                associate (lod => model%lods(i))
                    call check("walker.glb: Stufe in sich stimmig, Teile bleiben getrennt", sound(model, lod) &
                               .and. size(lod%index_count) == 6 .and. all(lod%index_count >= 36))
                    print '(a, i0, a, i0, a, es9.2, a, 6(1x, i0))', "  walker.glb, Stufe ", i, ": ", lod%triangles, &
                        " Dreiecke, Fehler ", lod%error, ", Indizes je Teil", lod%index_count
                end associate
            end do
            call model_simplify_input(model, mesh, mirror)
            allocate (levels(1))
            call simplify_once(mesh, 0, 1.0e-6_real64, levels(1), report)
            call lods_from_levels(model, mesh, mirror, levels, lods)
            call check("walker.glb: ohne Fehler bis auf die Quader der Datei, 12 Dreiecke je Teil", all(lods(1)%index_count == 36))
            if (any(lods(1)%index_count /= 36)) print '(a, 6(1x, i0))', "  Indizes je Teil", lods(1)%index_count
            deallocate (levels)
        end if

        ! Kugel mit drei Verformungen.
        if (.not. load_model_file("assets/models/morphs.gltf", model, error)) then
            call check("morphs.gltf ist ladbar", .false.)
        else
            call build_model_lods(model, report)
            call check("morphs.gltf: Stufen entstehen", size(model%lods) >= 1 .and. report%triangles > 1000)
            do i = 1, size(model%lods)
                call check("morphs.gltf: Stufe in sich stimmig", sound(model, model%lods(i)))
                print '(a, i0, a, i0, a, es9.2)', "  morphs.gltf, Stufe ", i, ": ", model%lods(i)%triangles, " Dreiecke, Fehler ", &
                    model%lods(i)%error
            end do
            ! Dieselbe Kugel ohne ihre Verformungen: Mit ihnen ist jeder Kollaps mindestens so teuer.
            call model_simplify_input(model, mesh, mirror)
            call simplify_once(mesh, report%triangles / 4, -1.0_real64, levels_one(1), report)
            mesh%morph_count = 0
            call simplify_once(mesh, report%triangles / 4, -1.0_real64, levels_one(2), plain_report)
            plain_error = levels_one(2)%error
            call check("morphs.gltf: mit Verformungen ist der Fehler derselben Stufe größer als ohne", &
                       levels_one(1)%triangles == levels_one(2)%triangles .and. levels_one(1)%error > plain_error)
            print '(a, es9.2, a, es9.2)', "  morphs.gltf, ein Viertel: Fehler mit Verformungen ", levels_one(1)%error, ", ohne ", plain_error
        end if

        ! Stiel mit Haut über Knochen (dazu eine starre Kugel an einem Knoten).
        if (.not. load_model_file("assets/models/stalk.glb", model, error)) then
            call check("stalk.glb ist ladbar", .false.)
        else
            call check("stalk.glb hat Haut", allocated(model%mesh%skin) .and. any(model%parts%skin > 0))
            call build_model_lods(model, report)
            call check("stalk.glb: Stufen entstehen", size(model%lods) >= 1)
            fine = .true.
            do i = 1, size(model%lods)
                if (.not. sound(model, model%lods(i))) fine = .false.
                print '(a, i0, a, i0, a, es9.2, a, 4(1x, i0))', "  stalk.glb, Stufe ", i, ": ", model%lods(i)%triangles, &
                    " Dreiecke, Fehler ", model%lods(i)%error, ", Indizes je Teil", model%lods(i)%index_count
            end do
            call check("stalk.glb: Stufen in sich stimmig", fine)
            do p = 1, size(model%parts)
                if (model%parts(p)%skin > 0 .and. size(model%lods) > 0) &
                    call check("stalk.glb: der Teil mit Haut wird vereinfacht", &
                               model%lods(size(model%lods))%index_count(p) < model%parts(p)%index_count / 2)
            end do
            ! Die Gelenkregel: Mit den Gelenken enden weniger Eckpunkte an einem mit anderen Gelenken als ohne.
            call model_simplify_input(model, mesh, mirror)
            call simplify_chain(mesh, levels, report)
            crossed = strangers(mesh, report)
            i = mesh%joint_row
            mesh%joint_row = 0
            call simplify_chain(mesh, levels, plain_report)
            mesh%joint_row = i
            plain_crossed = strangers(mesh, plain_report)
            call check("stalk.glb: die Gelenkregel hält Eckpunkte bei ihren Gelenken", crossed < plain_crossed)
            print '(a, i0, a, i0, a, i0, a, i0, a)', "  stalk.glb: ", report%collapses, " Kollapse, ", report%crossed, &
                " über Gelenkgrenzen; an fremden Gelenken enden ", crossed, " Eckpunkte, ohne die Regel ", plain_crossed, ""
        end if
    end subroutine models

    ! Wie viele Eckpunkte am Ende an einem mit anderen Gelenken stehen.
    function strangers(mesh, report) result(count_of)
        type(simplify_mesh), intent(in) :: mesh
        type(simplify_report), intent(in) :: report
        integer :: count_of

        real(c_float) :: mine(4), theirs(4)
        integer :: v, k, row

        row = mesh%joint_row
        count_of = 0
        do v = 1, size(report%follows)
            if (report%follows(v) == v) cycle
            ! Gelenke mit Gewicht, als Menge verglichen: jedes der einen Seite kommt auf der anderen vor.
            mine = merge(mesh%attributes(row:row + 3, v), -1.0_c_float, mesh%attributes(row + 4:row + 7, v) > 0.0_c_float)
            theirs = merge(mesh%attributes(row:row + 3, report%follows(v)), -1.0_c_float, &
                           mesh%attributes(row + 4:row + 7, report%follows(v)) > 0.0_c_float)
            do k = 1, 4
                if (.not. any(theirs == mine(k)) .or. .not. any(mine == theirs(k))) then
                    count_of = count_of + 1
                    exit
                end if
            end do
        end do
    end function strangers

    ! Ob eine Stufe zum Modell passt: Teile lückenlos, ganze Dreiecke, Indizes innerhalb der Eckpunkte und nur
    ! solche, die der Teil in der feinen Fassung benutzt.
    function sound(model, lod) result(fine)
        type(source_model), intent(in) :: model
        type(source_lod), intent(in) :: lod
        logical :: fine

        logical, allocatable :: uses(:)
        integer :: p, at, i, n

        fine = .false.
        n = size(model%mesh%vertices, 2)
        if (size(lod%first_index) /= size(model%parts) .or. size(lod%index_count) /= size(model%parts)) return
        if (any(lod%indices < 0 .or. lod%indices >= n)) return
        if (3 * lod%triangles /= size(lod%indices)) return
        allocate (uses(n))
        at = 0
        do p = 1, size(model%parts)
            if (lod%first_index(p) /= at .or. modulo(lod%index_count(p), 3) /= 0) return
            if (lod%index_count(p) > model%parts(p)%index_count) return
            uses = .false.
            do i = model%parts(p)%first_index + 1, model%parts(p)%first_index + model%parts(p)%index_count
                uses(model%mesh%indices(i) + 1) = .true.
            end do
            do i = at + 1, at + lod%index_count(p)
                if (.not. uses(lod%indices(i) + 1)) return
            end do
            at = at + lod%index_count(p)
        end do
        fine = at == size(lod%indices)
    end function sound

    ! Ob die count Indizes ab first aus zwei Hälften bestehen, deren vordere Dreieck für Dreieck die umgekehrte
    ! Fassung der hinteren ist: dieselben Orte mit umgekehrtem Umlauf, umgekehrte Normalen, sonst alles gleich.
    function mirrored(model, indices, first, count) result(fine)
        type(source_model), intent(in) :: model
        integer(c_int32_t), intent(in) :: indices(:)
        integer, intent(in) :: first, count
        logical :: fine

        integer, parameter :: PARTNER(3) = [1, 3, 2]
        integer :: half, i, k, front, back

        fine = .false.
        if (modulo(count, 6) /= 0) return
        half = count / 2
        do i = 0, half - 3, 3
            do k = 1, 3
                front = indices(first + i + PARTNER(k)) + 1
                back = indices(first + half + i + k) + 1
                if (front == back) return
                if (any(model%mesh%vertices(1:3, front) /= model%mesh%vertices(1:3, back))) return
                if (any(model%mesh%vertices(4:6, front) /= -model%mesh%vertices(4:6, back))) return
                if (any(model%mesh%vertices(7:8, front) /= model%mesh%vertices(7:8, back))) return
            end do
        end do
        fine = .true.
    end function mirrored

    ! Fläche aller Dreiecke.
    function surface(model, indices) result(area)
        type(source_model), intent(in) :: model
        integer(c_int32_t), intent(in) :: indices(:)
        real(real64) :: area

        real(real64) :: p(3, 3)
        integer :: i

        area = 0.0_real64
        do i = 1, size(indices), 3
            p = real(model%mesh%vertices(1:3, indices(i:i + 2) + 1), real64)
            area = area + 0.5_real64 * sqrt(sum(cross(p(:, 2) - p(:, 1), p(:, 3) - p(:, 1))**2))
        end do
    end function surface

    ! Fläche aller Dreiecke in der zweiten Texturkoordinate (der Lichtkarte), ohne Vorzeichen.
    function patches(model, indices) result(area)
        type(source_model), intent(in) :: model
        integer(c_int32_t), intent(in) :: indices(:)
        real(real64) :: area

        real(real64) :: q(2, 3)
        integer :: i

        area = 0.0_real64
        do i = 1, size(indices), 3
            q = real(model%mesh%second_uv(:, indices(i:i + 2) + 1), real64)
            area = area + 0.5_real64 * abs((q(1, 2) - q(1, 1)) * (q(2, 3) - q(2, 1)) - (q(2, 2) - q(2, 1)) * (q(1, 3) - q(1, 1)))
        end do
    end function patches

    ! Ob jedes Dreieck in der Lichtkarte dieselbe Form hat wie im Raum: Das Verhältnis beider Flächen ist in einer
    ! Insel überall gleich; ein Dreieck, das über den Rand einer Insel reichte, fiele heraus. Geprüft gegen die
    ! Verhältnisse der feinen Fassung (deren größtes und kleinstes).
    function islands_kept(model, indices) result(fine)
        type(source_model), intent(in) :: model
        integer(c_int32_t), intent(in) :: indices(:)
        logical :: fine

        real(real64) :: low, high, ratio
        integer :: i

        low = huge(1.0_real64)
        high = 0.0_real64
        do i = 1, size(model%mesh%indices), 3
            ratio = patches(model, model%mesh%indices(i:i + 2)) / surface(model, model%mesh%indices(i:i + 2))
            low = min(low, ratio)
            high = max(high, ratio)
        end do
        fine = .true.
        do i = 1, size(indices), 3
            ratio = patches(model, indices(i:i + 2)) / surface(model, indices(i:i + 2))
            if (ratio < low * (1.0_real64 - 1.0e-4_real64) .or. ratio > high * (1.0_real64 + 1.0e-4_real64)) fine = .false.
        end do
    end function islands_kept

    ! Unterteilt jedes Dreieck des Modells rounds Mal in vier. Mitten von Kanten teilen sich die Dreiecke eines
    ! Teils; alle Daten der Eckpunkte werden gemittelt (Gelenke: die des ersten Endes). Doppelseitige Teile behalten
    ! ihren Aufbau: Unterteilt wird die hintere Hälfte, die vordere entsteht daraus wie im Lader.
    subroutine refine(model, rounds)
        type(source_model), intent(inout) :: model
        integer, intent(in) :: rounds

        real(c_float), allocatable :: vertices(:, :), colors(:, :), seconds(:, :), skin(:, :), morphs(:, :, :)
        integer(c_int32_t), allocatable :: indices(:)
        integer, allocatable :: edge_a(:), edge_b(:), edge_middle(:), twin(:)
        integer :: round, room, n, at, p, first, count, half, i, k, edges, start, corner(3), middle(3), back
        integer :: emitted(3, 4), e, piece, a, b, v
        real(c_float) :: length

        do round = 1, rounds
            n = size(model%mesh%vertices, 2)
            room = 2 * (n + 2 * size(model%mesh%indices))
            allocate (vertices(8, room), indices(4 * size(model%mesh%indices)), twin(room))
            allocate (edge_a(size(model%mesh%indices)), edge_b(size(model%mesh%indices)), edge_middle(size(model%mesh%indices)))
            vertices(:, :n) = model%mesh%vertices
            if (allocated(model%mesh%colors)) then
                allocate (colors(4, room))
                colors(:, :n) = model%mesh%colors
            end if
            if (allocated(model%mesh%second_uv)) then
                allocate (seconds(2, room))
                seconds(:, :n) = model%mesh%second_uv
            end if
            if (allocated(model%mesh%skin)) then
                allocate (skin(8, room))
                skin(:, :n) = model%mesh%skin
            end if
            if (allocated(model%mesh%morphs)) then
                allocate (morphs(6, room, size(model%mesh%morphs, 3)))
                morphs(:, :n, :) = model%mesh%morphs
            end if
            twin = 0
            at = 0
            do p = 1, size(model%parts)
                first = model%parts(p)%first_index
                count = model%parts(p)%index_count
                half = 0
                if (model%parts(p)%sides == 2) half = count / 2
                edges = 0
                start = at
                ! Platz für die vordere Hälfte, die am Ende entsteht.
                at = at + 4 * half
                do i = first + half, first + count - 3, 3
                    corner = model%mesh%indices(i + 1:i + 3) + 1
                    do k = 1, 3
                        ! Der Eckpunkt in der Mitte der Kante; im selben Teil nur einmal angelegt.
                        a = min(corner(k), corner(modulo(k, 3) + 1))
                        b = max(corner(k), corner(modulo(k, 3) + 1))
                        middle(k) = 0
                        do e = 1, edges
                            if (edge_a(e) == a .and. edge_b(e) == b) middle(k) = edge_middle(e)
                        end do
                        if (middle(k) /= 0) cycle
                        n = n + 1
                        middle(k) = n
                        edges = edges + 1
                        edge_a(edges) = a
                        edge_b(edges) = b
                        edge_middle(edges) = n
                        vertices(:, n) = 0.5_c_float * (vertices(:, a) + vertices(:, b))
                        length = sqrt(sum(vertices(4:6, n)**2))
                        if (length > 0.0_c_float) vertices(4:6, n) = vertices(4:6, n) / length
                        if (allocated(colors)) colors(:, n) = 0.5_c_float * (colors(:, a) + colors(:, b))
                        if (allocated(seconds)) seconds(:, n) = 0.5_c_float * (seconds(:, a) + seconds(:, b))
                        if (allocated(skin)) skin(:, n) = skin(:, a)
                        if (allocated(morphs)) morphs(:, n, :) = 0.5_c_float * (morphs(:, a, :) + morphs(:, b, :))
                    end do
                    emitted = reshape([corner(1), middle(1), middle(3), middle(1), corner(2), middle(2), &
                                       middle(3), middle(2), corner(3), middle(1), middle(2), middle(3)], [3, 4])
                    do piece = 1, 4
                        indices(at + 1:at + 3) = int(emitted(:, piece) - 1, c_int32_t)
                        at = at + 3
                    end do
                end do
                if (half > 0) then
                    ! Je Eckpunkt der hinteren Hälfte eine Kopie mit umgekehrter Normale.
                    do i = start + 4 * half + 1, at
                        v = indices(i) + 1
                        if (twin(v) /= 0) cycle
                        n = n + 1
                        twin(v) = n
                        vertices(:, n) = vertices(:, v)
                        vertices(4:6, n) = -vertices(4:6, v)
                        if (allocated(colors)) colors(:, n) = colors(:, v)
                        if (allocated(seconds)) seconds(:, n) = seconds(:, v)
                        if (allocated(skin)) skin(:, n) = skin(:, v)
                        if (allocated(morphs)) then
                            morphs(1:3, n, :) = morphs(1:3, v, :)
                            morphs(4:6, n, :) = -morphs(4:6, v, :)
                        end if
                    end do
                    do i = 0, 4 * half - 3, 3
                        back = start + 4 * half + i
                        indices(start + i + 1) = int(twin(indices(back + 1) + 1) - 1, c_int32_t)
                        indices(start + i + 2) = int(twin(indices(back + 3) + 1) - 1, c_int32_t)
                        indices(start + i + 3) = int(twin(indices(back + 2) + 1) - 1, c_int32_t)
                    end do
                end if
                model%parts(p)%first_index = start
                model%parts(p)%index_count = at - start
            end do
            model%mesh%vertices = vertices(:, :n)
            model%mesh%indices = indices(:at)
            if (allocated(colors)) model%mesh%colors = colors(:, :n)
            if (allocated(seconds)) model%mesh%second_uv = seconds(:, :n)
            if (allocated(skin)) model%mesh%skin = skin(:, :n)
            if (allocated(morphs)) model%mesh%morphs = morphs(:, :n, :)
            deallocate (vertices, indices, twin, edge_a, edge_b, edge_middle)
            if (allocated(colors)) deallocate (colors)
            if (allocated(seconds)) deallocate (seconds)
            if (allocated(skin)) deallocate (skin)
            if (allocated(morphs)) deallocate (morphs)
        end do
    end subroutine refine

    ! ---------------------------------------------------------------------------------------------------------

    ! Ebenes Gitter in der Ebene y = 0 mit Feldern der Größe 1, je Feld zwei Dreiecke, Normale nach +y.
    subroutine grid(mesh, columns, rows)
        type(simplify_mesh), intent(out) :: mesh
        integer, intent(in) :: columns, rows

        integer :: x, z, base, i

        allocate (mesh%positions(3, (columns + 1) * (rows + 1)), mesh%indices(6 * columns * rows))
        do z = 0, rows
            do x = 0, columns
                mesh%positions(:, z * (columns + 1) + x + 1) = [real(x, c_float), 0.0_c_float, real(z, c_float)]
            end do
        end do
        i = 0
        do z = 0, rows - 1
            do x = 0, columns - 1
                base = z * (columns + 1) + x
                mesh%indices(i + 1:i + 6) = int([base, base + columns + 1, base + 1, &
                                                 base + 1, base + columns + 1, base + columns + 2], c_int32_t)
                i = i + 6
            end do
        end do
        mesh%part_first = [0]
        mesh%part_count = [size(mesh%indices)]
    end subroutine grid

    ! Einheitskugel aus einem Ikosaeder; jedes Dreieck hat eigene Eckpunkte, die Normale ist der Ort.
    subroutine icosphere(mesh, rounds)
        type(simplify_mesh), intent(out) :: mesh
        integer, intent(in) :: rounds

        real(real64), parameter :: GOLDEN = 1.6180339887498949_real64
        integer, parameter :: FACES(3, 20) = reshape([ &
            1, 12, 6, 1, 6, 2, 1, 2, 8, 1, 8, 11, 1, 11, 12, 2, 6, 10, 6, 12, 5, 12, 11, 3, 11, 8, 7, 8, 2, 9, &
            4, 10, 5, 4, 5, 3, 4, 3, 7, 4, 7, 9, 4, 9, 10, 5, 10, 6, 3, 5, 12, 7, 3, 11, 9, 7, 8, 10, 9, 2], [3, 20])
        real(real64) :: base(3, 12)
        real(real64), allocatable :: triangles(:, :, :), finer(:, :, :)
        real(real64) :: a(3), b(3), c(3), ab(3), bc(3), ca(3)
        integer :: round, t, count, k

        base = reshape([-1.0_real64, GOLDEN, 0.0_real64, 1.0_real64, GOLDEN, 0.0_real64, -1.0_real64, -GOLDEN, 0.0_real64, &
                        1.0_real64, -GOLDEN, 0.0_real64, 0.0_real64, -1.0_real64, GOLDEN, 0.0_real64, 1.0_real64, GOLDEN, &
                        0.0_real64, -1.0_real64, -GOLDEN, 0.0_real64, 1.0_real64, -GOLDEN, GOLDEN, 0.0_real64, -1.0_real64, &
                        GOLDEN, 0.0_real64, 1.0_real64, -GOLDEN, 0.0_real64, -1.0_real64, -GOLDEN, 0.0_real64, 1.0_real64], &
                       [3, 12])
        allocate (triangles(3, 3, 20))
        do t = 1, 20
            do k = 1, 3
                triangles(:, k, t) = unit(base(:, FACES(k, t)))
            end do
        end do
        count = 20
        do round = 1, rounds
            allocate (finer(3, 3, 4 * count))
            do t = 1, count
                a = triangles(:, 1, t)
                b = triangles(:, 2, t)
                c = triangles(:, 3, t)
                ab = unit(midpoint(a, b))
                bc = unit(midpoint(b, c))
                ca = unit(midpoint(c, a))
                finer(:, :, 4 * t - 3) = reshape([a, ab, ca], [3, 3])
                finer(:, :, 4 * t - 2) = reshape([ab, b, bc], [3, 3])
                finer(:, :, 4 * t - 1) = reshape([ca, bc, c], [3, 3])
                finer(:, :, 4 * t) = reshape([ab, bc, ca], [3, 3])
            end do
            call move_alloc(finer, triangles)
            count = 4 * count
        end do
        allocate (mesh%positions(3, 3 * count), mesh%attributes(3, 3 * count), mesh%indices(3 * count))
        do t = 1, count
            do k = 1, 3
                mesh%positions(:, 3 * (t - 1) + k) = real(triangles(:, k, t), c_float)
                mesh%indices(3 * (t - 1) + k) = int(3 * (t - 1) + k - 1, c_int32_t)
            end do
        end do
        mesh%attributes = mesh%positions
        mesh%normal_row = 1
        mesh%part_first = [0]
        mesh%part_count = [3 * count]
    end subroutine icosphere

    ! Die Mitte zweier Punkte, gleich von welcher Seite der Kante aus gerechnet.
    pure function midpoint(a, b) result(m)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: m(3)

        m = 0.5_real64 * (min(a, b) + max(a, b))
    end function midpoint

    pure function unit(a) result(b)
        real(real64), intent(in) :: a(3)
        real(real64) :: b(3)

        b = a / sqrt(sum(a**2))
    end function unit

    pure function cross(a, b) result(c)
        real(real64), intent(in) :: a(3), b(3)
        real(real64) :: c(3)

        c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
    end function cross

    ! Welche Eckpunkte (ab 1) die Stufe benutzt.
    subroutine used_vertices(level, n, used)
        type(simplify_level), intent(in) :: level
        integer, intent(in) :: n
        logical, allocatable, intent(out) :: used(:)

        integer :: i

        allocate (used(n))
        used = .false.
        do i = 1, size(level%indices)
            used(level%indices(i) + 1) = .true.
        end do
    end subroutine used_vertices

    ! Fläche aller Dreiecke der Stufe.
    function area_of(mesh, level) result(area)
        type(simplify_mesh), intent(in) :: mesh
        type(simplify_level), intent(in) :: level
        real(real64) :: area

        real(real64) :: p(3, 3)
        integer :: i

        area = 0.0_real64
        do i = 1, size(level%indices), 3
            p = real(mesh%positions(:, level%indices(i:i + 2) + 1), real64)
            area = area + 0.5_real64 * sqrt(sum(cross(p(:, 2) - p(:, 1), p(:, 3) - p(:, 1))**2))
        end do
    end function area_of

    function area_of_fine(mesh) result(area)
        type(simplify_mesh), intent(in) :: mesh
        real(real64) :: area

        type(simplify_level) :: all_of_it

        all_of_it%indices = mesh%indices
        area = area_of(mesh, all_of_it)
    end function area_of_fine

    ! Ob jedes Dreieck nach außen zeigt: weg vom Ursprung, mit axis weg von dieser Achse.
    function outward(mesh, level, axis) result(fine)
        type(simplify_mesh), intent(in) :: mesh
        type(simplify_level), intent(in) :: level
        integer, intent(in), optional :: axis
        logical :: fine

        real(real64) :: p(3, 3), middle(3)
        integer :: i

        fine = .true.
        do i = 1, size(level%indices), 3
            p = real(mesh%positions(:, level%indices(i:i + 2) + 1), real64)
            middle = (p(:, 1) + p(:, 2) + p(:, 3)) / 3.0_real64
            if (present(axis)) middle(axis) = 0.0_real64
            if (.not. dot_product(cross(p(:, 2) - p(:, 1), p(:, 3) - p(:, 1)), middle) > 0.0_real64) fine = .false.
        end do
    end function outward

    ! Wie tief die Stufe höchstens unter der Einheitskugel liegt: 1 minus der kleinste Abstand eines Punkts ihrer
    ! Dreiecke vom Ursprung (der Fußpunkt des Lots auf die Ebene, wenn er im Dreieck liegt, sonst ein Punkt einer
    ! Kante).
    function dent(mesh, level) result(deepest)
        type(simplify_mesh), intent(in) :: mesh
        type(simplify_level), intent(in) :: level
        real(real64) :: deepest

        real(real64) :: p(3, 3), normal(3), foot(3), edge(3), along, nearest
        integer :: i, k
        logical :: inside

        deepest = 0.0_real64
        do i = 1, size(level%indices), 3
            p = real(mesh%positions(:, level%indices(i:i + 2) + 1), real64)
            normal = unit(cross(p(:, 2) - p(:, 1), p(:, 3) - p(:, 1)))
            foot = normal * dot_product(normal, p(:, 1))
            inside = .true.
            nearest = huge(1.0_real64)
            do k = 1, 3
                edge = p(:, modulo(k, 3) + 1) - p(:, k)
                if (dot_product(cross(edge, foot - p(:, k)), normal) < 0.0_real64) inside = .false.
                along = min(max(-dot_product(p(:, k), edge) / sum(edge**2), 0.0_real64), 1.0_real64)
                nearest = min(nearest, sqrt(sum((p(:, k) + along * edge)**2)))
            end do
            if (inside) nearest = sqrt(sum(foot**2))
            deepest = max(deepest, 1.0_real64 - nearest)
        end do
    end function dent

    ! Zahl der Kanten (nach Nummern der Eckpunkte), an denen nur ein Dreieck liegt.
    ! Mit by_place gelten Eckpunkte am selben Ort als einer; stray zählt dann die offenen Kanten, deren Enden nicht
    ! auf derselben Höhe liegen (am Zylinder: die nicht zu einem der beiden Ränder gehören).
    function single_edges(level, n, by_place, mesh, stray) result(opens)
        type(simplify_level), intent(in) :: level
        integer, intent(in) :: n
        logical, intent(in) :: by_place
        type(simplify_mesh), intent(in), optional :: mesh
        integer, intent(out), optional :: stray
        integer :: opens

        integer(int64), allocatable :: keys(:)
        integer, allocatable :: place(:)
        integer :: i, k, a, b, edges, run, v, w

        allocate (place(n))
        do v = 1, n
            place(v) = v
        end do
        if (by_place .and. present(mesh)) then
            ! Eckpunkte am selben Ort gelten als einer (quadratisch, die Netze hier sind klein).
            do v = 2, n
                do w = 1, v - 1
                    if (all(mesh%positions(:, w) == mesh%positions(:, v))) then
                        place(v) = place(w)
                        exit
                    end if
                end do
            end do
        end if
        edges = size(level%indices)
        allocate (keys(edges))
        do i = 1, size(level%indices), 3
            do k = 0, 2
                a = place(level%indices(i + k) + 1)
                b = place(level%indices(i + modulo(k + 1, 3)) + 1)
                keys(i + k) = int(min(a, b), int64) * int(n + 1, int64) + int(max(a, b), int64)
            end do
        end do
        call sort(keys)
        opens = 0
        if (present(stray)) stray = 0
        i = 1
        do while (i <= edges)
            run = 1
            do while (i + run <= edges)
                if (keys(i + run) /= keys(i)) exit
                run = run + 1
            end do
            if (run == 1) then
                opens = opens + 1
                if (present(stray) .and. present(mesh)) then
                    a = int(keys(i) / int(n + 1, int64))
                    b = int(modulo(keys(i), int(n + 1, int64)))
                    if (mesh%positions(2, a) /= mesh%positions(2, b)) stray = stray + 1
                end if
            end if
            i = i + run
        end do
    end function single_edges

    function closed(level, n) result(fine)
        type(simplify_level), intent(in) :: level
        integer, intent(in) :: n
        logical :: fine

        fine = single_edges(level, n, .false.) == 0
    end function closed

    subroutine sort(keys)
        integer(int64), intent(inout) :: keys(:)

        integer(int64) :: key
        integer :: i, j, gap

        gap = size(keys) / 2
        do while (gap > 0)
            do i = gap + 1, size(keys)
                key = keys(i)
                j = i
                do while (j > gap)
                    if (keys(j - gap) <= key) exit
                    keys(j) = keys(j - gap)
                    j = j - gap
                end do
                keys(j) = key
            end do
            gap = gap / 2
        end do
    end subroutine sort

    function equal_levels(a, b) result(same)
        type(simplify_level), intent(in) :: a, b
        logical :: same

        same = .false.
        if (.not. allocated(a%indices) .or. .not. allocated(b%indices)) return
        if (size(a%indices) /= size(b%indices) .or. size(a%part_count) /= size(b%part_count)) return
        if (any(a%indices /= b%indices) .or. any(a%part_count /= b%part_count) .or. any(a%part_first /= b%part_first)) return
        same = a%triangles == b%triangles .and. transfer(a%error, 0_int64) == transfer(b%error, 0_int64)
    end function equal_levels

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program simplify_check
