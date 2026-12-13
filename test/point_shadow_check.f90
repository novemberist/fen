! Area: light
! Modultest des Rechenkerns der Punktlichtschatten (src/scene/point_shadow.f90): Lage im Feld und Tiefe je Würfelfläche
! gegen die Matrix, Rand von drei Texeln, Felder ohne Überlappung, Auswahl mit Rang, Gleichstand, Hysterese und Rampe,
! Fehlzähler, Kodierung, Rang an Rand- und Ausnahmewerten, eine zu kleine Sichtliste. Der Kern läuft in einem Thread;
! sein Ergebnis hängt also nicht von der Zahl der Threads ab.
program point_shadow_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan
    use :: entities, only: entity_store
    use :: point_shadow
    implicit none

    integer :: failures = 0

    call check_faces(512)
    call check_faces(1024)
    call check_fields()
    call check_choice()
    call check_hysteresis()
    call check_rank()
    call check_code()
    call check_list_overflow()

    if (failures == 0) then
        print '(a)', "point_shadow_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "point_shadow_check: ", failures, " Fehler"
        error stop 1
    end if

contains

    subroutine require(condition, text)
        logical, intent(in) :: condition
        character(len=*), intent(in) :: text

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", text
        end if
    end subroutine require

    ! Für viele Richtungen: Die Matrix der gewählten Fläche bildet den Punkt auf dieselbe Stelle im Feld und dieselbe
    ! Tiefe ab, die point_face_texel und point_depth (wie der Shader) rechnen; die Hauptachse am Rand liegt drei Texel
    ! innen.
    subroutine check_faces(size)
        integer, intent(in) :: size

        real(c_float) :: light(3), d(3), clip(4), m(4, 4), texel(2), major, ndc(2), at(2), worst_texel, worst_depth
        real(c_float) :: range
        integer :: i, face, k
        real :: r(3)

        light = [1.5_c_float, -2.0_c_float, 0.25_c_float]
        range = 20.0_c_float
        worst_texel = 0.0_c_float
        worst_depth = 0.0_c_float
        call random_seed(put=[(17 + k, k = 1, 64)])
        do i = 1, 4000
            call random_number(r)
            d = real(2.0 * r - 1.0, c_float) * 9.0_c_float
            if (maxval(abs(d)) < 0.2_c_float) cycle
            call point_face_texel(d, size, face, texel, major)
            m = point_face_matrix(light, range, face, size)
            clip = matmul(m, [light + d, 1.0_c_float])
            ndc = clip(1:2) / clip(4)
            at = [(0.5_c_float + 0.5_c_float * ndc(1)) * size, (0.5_c_float - 0.5_c_float * ndc(2)) * size]
            worst_texel = max(worst_texel, maxval(abs(at - texel)))
            worst_depth = max(worst_depth, abs(clip(3) / clip(4) - point_depth(major, range)))
            call require(abs(clip(4) - major) < 1.0e-4_c_float * max(1.0_c_float, major), "w ist die Hauptachse")
            call require(all(texel >= POINT_MARGIN_TEXELS - 1.0e-3_c_float) .and. &
                         all(texel <= size - POINT_MARGIN_TEXELS + 1.0e-3_c_float), "Punkt innerhalb des Rands")
        end do
        call require(worst_texel < 2.0e-3_c_float, "Lage im Feld gleich der Matrix")
        call require(worst_depth < 1.0e-5_c_float, "Tiefe gleich der Matrix")
        ! Auf der Kante zweier Flächen (|x| = |y|) liegt der Punkt in beiden drei Texel vor dem Rand.
        d = [2.0_c_float, 2.0_c_float, 0.5_c_float]
        call point_face_texel(d, size, face, texel, major)
        call require(face == 1, "Gleichstand: x vor y")
        call require(abs(texel(1) - (0.5_c_float + 0.5_c_float * (size - 6.0_c_float) / size * 0.25_c_float) * size) < 1.0e-3, &
                     "Kante: Lage quer")
        call require(abs(texel(2) - POINT_MARGIN_TEXELS) < 1.0e-3_c_float, "Kante: drei Texel Rand")
        call require(abs(point_depth(POINT_NEAR, range)) < 1.0e-6_c_float, "Tiefe 0 an der Nah-Ebene")
        call require(abs(point_depth(range, range) - 1.0_c_float) < 1.0e-6_c_float, "Tiefe 1 an der Reichweite")
    end subroutine check_faces

    ! Felder: keine zwei überlappen, alle liegen in der Breite und unter den Strahlern, die Höhe stimmt.
    subroutine check_fields()
        integer :: size, slots, slot, face, other, x, y, ox, oy, height, s2, f2
        logical :: apart

        do size = 512, 1024, 512
            slots = merge(POINT_SHADOW_LIGHTS, POINT_BIG_LIGHTS, size == 512)
            height = point_atlas_rows(slots, size)
            apart = .true.
            do slot = 1, slots
                do face = 1, POINT_FACES
                    call point_field_origin(slot, face, size, x, y)
                    call require(x >= 0 .and. x + size <= POINT_ATLAS_WIDTH, "Feld in der Breite")
                    call require(y >= POINT_ATLAS_TOP .and. y + size <= POINT_ATLAS_TOP + height, "Feld in der Höhe")
                    do other = (slot - 1) * POINT_FACES + face + 1, slots * POINT_FACES
                        s2 = (other - 1) / POINT_FACES + 1
                        f2 = mod(other - 1, POINT_FACES) + 1
                        call point_field_origin(s2, f2, size, ox, oy)
                        if (abs(ox - x) < size .and. abs(oy - y) < size) apart = .false.
                    end do
                end do
            end do
            call require(apart, "Felder überlappen nicht")
        end do
        call require(point_atlas_rows(8, 512) == 3072, "acht Lichter mit 512²: 3072 Texel Höhe")
        call require(point_atlas_rows(4, 1024) == 6144, "vier Lichter mit 1024²: 6144 Texel Höhe")
        call require(point_atlas_rows(2, 512) == 1024, "zwei Lichter mit 512²: 1024 Texel Höhe")
        call require(point_atlas_rows(0, 512) == 0, "keine Lichter: keine Höhe")
    end subroutine check_fields

    ! Rang, Gleichstand, Rampe, Ausblenden nicht erlaubter Lichter, weniger Plätze, Fehlzähler.
    subroutine check_choice()
        type(point_choice) :: choice
        logical :: allowed(5)
        real(c_float) :: rank(5)
        integer :: missed, step

        allowed = [.true., .true., .true., .false., .true.]
        rank = [1.0_c_float, 3.0_c_float, 2.0_c_float, 9.0_c_float, 3.0_c_float]
        call point_choose(choice, allowed, rank, 2, missed)
        call require(all(choice%light(:2) == [2, 5]), "die stärksten, bei Gleichstand die kleinere Nummer zuerst")
        call require(all(choice%level(:2) == 0) .and. all(choice%light(3:) == 0), "neu gewählt mit Stufe 0")
        call require(missed == 2, "zwei erlaubte Lichter ohne Platz")
        do step = 1, 20
            call point_choose(choice, allowed, rank, 2, missed)
            call require(all(choice%level(:2) == min(step, POINT_RAMP_STEPS)), "Rampe eine Stufe je Schritt")
        end do
        ! Lichter 1 und 3 sind schwächer als die gewählten: keine Änderung (auch ohne Hysterese nicht).
        call require(all(choice%light(:2) == [2, 5]), "Wahl bleibt stehen")
        allowed(5) = .false.
        call point_choose(choice, allowed, rank, 2, missed)
        call require(choice%light(2) == 3 .and. choice%level(2) == 0, "nicht mehr erlaubt: sofort ersetzt")
        call point_choose(choice, allowed, rank, 1, missed)
        call require(choice%light(1) == 2 .and. choice%light(2) == 0, "weniger Plätze: der hintere fällt heraus")
        call point_choose(choice, allowed, rank, 0, missed)
        call require(all(choice%light == 0), "ohne Plätze keine Wahl")
        call require(missed == 3, "Fehlzähler ohne Plätze")
    end subroutine check_choice

    ! Hysterese 1,25: unter der Schwelle bleibt das gewählte Licht; darüber blendet es über 15 Schritte aus, dann das
    ! neue über 15 ein. Kein Schritt ändert eine Stufe um mehr als eins.
    subroutine check_hysteresis()
        type(point_choice) :: choice, before
        logical :: allowed(2)
        real(c_float) :: rank(2)
        integer :: missed, step, shown_a, shown_b, last_a, last_b

        allowed = .true.
        rank = [1.0_c_float, 0.5_c_float]
        do step = 1, 20
            call point_choose(choice, allowed, rank, 1, missed)
        end do
        call require(choice%light(1) == 1 .and. choice%level(1) == POINT_RAMP_STEPS, "erstes Licht voll gewählt")
        rank(2) = 1.24_c_float
        do step = 1, 30
            call point_choose(choice, allowed, rank, 1, missed)
        end do
        call require(choice%light(1) == 1 .and. .not. choice%leaving(1), "unter 1,25-fach bleibt die Wahl")
        rank(2) = 1.26_c_float
        last_a = POINT_RAMP_STEPS
        last_b = 0
        do step = 1, 2 * POINT_RAMP_STEPS + 2
            before = choice
            call point_choose(choice, allowed, rank, 1, missed)
            shown_a = merge(choice%level(1), 0, choice%light(1) == 1)
            shown_b = merge(choice%level(1), 0, choice%light(1) == 2)
            call require(abs(shown_a - last_a) <= 1 .and. abs(shown_b - last_b) <= 1, "kein Sprung beim Tausch")
            call require(.not. (shown_a > 0 .and. shown_b > 0), "nie zwei Lichter in einem Platz")
            last_a = shown_a
            last_b = shown_b
        end do
        call require(choice%light(1) == 2 .and. choice%level(1) == POINT_RAMP_STEPS, "Tausch nach 2 * 15 + 1 Schritten fertig")
    end subroutine check_hysteresis

    subroutine check_rank()
        real(c_float) :: nan, far, near

        nan = ieee_value(nan, ieee_quiet_nan)
        call require(point_rank([0.0, 0.0, 0.0], [5.0, 0.0, 0.0], [1.0, 1.0, 1.0], 4.0_c_float, .false.) == 0.0, &
                     "außerhalb der Reichweite Rang 0")
        call require(point_rank([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [1.0, 1.0, 1.0], 0.0_c_float, .false.) == 0.0, &
                     "Reichweite 0: Rang 0")
        call require(point_rank([0.0, 0.0, 0.0], [nan, 0.0, 0.0], [1.0, 1.0, 1.0], 4.0_c_float, .false.) == 0.0, &
                     "NaN: Rang 0")
        call require(point_rank([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [1.0, 1.0, 1.0], 1.0e30_c_float, .false.) == 0.0, &
                     "riesige Reichweite: Rang 0")
        near = point_rank([0.0, 0.0, 0.0], [1.0, 0.0, 0.0], [1.0, 2.0, 1.0], 10.0_c_float, .false.)
        far = point_rank([0.0, 0.0, 0.0], [3.0, 0.0, 0.0], [1.0, 2.0, 1.0], 10.0_c_float, .false.)
        call require(near > far .and. far > 0.0, "näher ist stärker")
        ! 1/(1+d²) mit Fenster (1 - q²)², q = d²/r², mal stärkster Farbe 2.
        call require(abs(near - 2.0 * (1.0 - 0.01**2)**2 / 2.0) < 1.0e-6, "Abfall und Farbgewicht")
        call require(abs(point_rank([0.0, 0.0, 0.0], [5.0, 0.0, 0.0], [1.0, 1.0, 1.0], 10.0_c_float, .true.) - 0.5) < 1.0e-6, &
                     "smooth: 1 - 3s² + 2s³ bei s = 0,5")
    end subroutine check_rank

    subroutine check_code()
        integer :: code, c

        call require(point_code(1, 512, 0) == 0, "Stufe 0: kein Schatten")
        code = point_code(3, 1024, 15)
        c = code - 4 - 1
        call require(code > 4, "über den Strahlerfeldern")
        call require(mod(c, 8) == 2 .and. mod(c / 8, 2) == 1 .and. c / 16 == 15, "Platz, Größe und Stufe lesbar")
        call require(point_code(8, 512, 15) == 4 + 8 + 16 * 15, "größter Wert")
        call require(point_code(9, 512, 1) == 0, "Platz außerhalb: 0")
    end subroutine check_code

    ! Eine Liste der Sichtbaren, die nicht in order passt (viele Entities, 48 Würfelflächen neben der Sonne und den
    ! Strahlern), bleibt leer und meldet das Fehlende, statt hinter order zu schreiben.
    subroutine check_list_overflow()
        type(entity_store) :: world
        integer(c_int32_t) :: small(3), enough(8)
        real(c_float) :: planes(4, 6), bounds(1), centers(3, 1), placed(4, 4, 8)
        integer :: first(1), count(1), total, missing, k, id

        call world%init(8)
        do k = 1, 5
            id = world%spawn(1)
            call world%set_transform(id, [real(k, c_float), 0.0_c_float, -5.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                     [1.0_c_float, 1.0_c_float, 1.0_c_float])
        end do
        planes = 0.0_c_float
        planes(4, :) = 1.0_c_float
        bounds = 1.0_c_float
        centers = 0.0_c_float
        call world%compute_matrices(placed, 1.0_c_float)
        call world%find_visible(planes, bounds, centers, placed, enough, first, count, total, [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                [0], [0.0_c_float], [0.0_c_float], for_shadow=.true., missing=missing)
        call require(total == 5 .and. missing == 0, "Liste, die passt: alle fünf, nichts fehlt")
        small = -7
        call world%find_visible(planes, bounds, centers, placed, small, first, count, total, [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                [0], [0.0_c_float], [0.0_c_float], for_shadow=.true., missing=missing)
        call require(total == 0 .and. count(1) == 0 .and. missing == 2, "zu kleine Liste: leer, zwei fehlen")
        call require(all(small == -7), "zu kleine Liste: order bleibt unberührt")
    end subroutine check_list_overflow
end program point_shadow_check
