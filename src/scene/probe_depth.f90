! Tiefenfeld je Messpunkt (wie DDGI, ohne Oktader des Lichts): je Richtung einer Oktaderkarte der mittlere Abstand
! der nächsten Fläche und das Mittel seines Quadrats, dazu das Kennzeichen, ob der Messpunkt steckt. Daraus kann die
! Abfrage im Bild mit Chebyshev ablesen, ob eine Stelle vom Messpunkt aus hinter einer Wand liegt.
! Hier stehen die Abbildung, das Sammeln und die Strahlen durch Voxel, ohne Grafik. Die Strahlen sind fest (dieselben vier
! Sätze wie relight_probes in light_field.f90, ohne Jitter, gedreht nach dem Weltindex des Messpunkts); das Ergebnis hängt
! nur von der Geometrie ab, also weder von Licht noch von Zeit: Es wird einmal gerechnet und steht dann still. Der
! Vorberechner sammelt ebenso aus seinen Pfaden.
module probe_depth
    use, intrinsic :: iso_c_binding, only: c_float
    use :: light_field, only: RAYS_PER_PROBE, RAY_SETS, ray_rotation_at, voxel_field
    implicit none
    private

    public :: depth_directions, depth_texel, depth_add, depth_finish, depth_reach, voxel_depth

    ! Oktaderkarte je Messpunkt: Seite, Texel, Werte je Texel (Mittel, Mittel des Quadrats).
    integer, parameter, public :: DEPTH_SIDE = 16
    integer, parameter, public :: DEPTH_TEXELS = DEPTH_SIDE * DEPTH_SIDE
    integer, parameter, public :: DEPTH_VALUES = 2
    ! So viele Abstände der Messpunkte weit zählt eine Fläche; was weiter weg ist oder nichts trifft, steht auf dieser Grenze.
    integer, parameter, public :: DEPTH_REACH_CELLS = 3
    ! Keule je Texel: Kosinus hoch 50, ab dem Kosinus 0,8 (gemessen).
    real(c_float), parameter :: LOBE_FROM = 0.8_c_float
    integer, parameter :: LOBE_POWER = 50

contains

    ! Die Grenze des Abstands bei diesem Gitter.
    pure function depth_reach(spacing) result(reach)
        real(c_float), intent(in) :: spacing(3)
        real(c_float) :: reach

        reach = real(DEPTH_REACH_CELLS, c_float) * maxval(spacing)
    end function depth_reach

    ! Die Richtungen aller Texel (Länge 1): Spalte am schnellsten; Spalte läuft mit x, Zeile mit z; die Mitte der Karte ist
    ! +y, die Ecken sind -y.
    pure subroutine depth_directions(directions)
        real(c_float), intent(out) :: directions(3, DEPTH_TEXELS)

        real(c_float) :: a, b, v(3), held
        integer :: i, j

        do j = 1, DEPTH_SIDE
            do i = 1, DEPTH_SIDE
                a = 2.0_c_float * (real(i, c_float) - 0.5_c_float) / real(DEPTH_SIDE, c_float) - 1.0_c_float
                b = 2.0_c_float * (real(j, c_float) - 0.5_c_float) / real(DEPTH_SIDE, c_float) - 1.0_c_float
                v = [a, 1.0_c_float - abs(a) - abs(b), b]
                if (v(2) < 0.0_c_float) then
                    held = v(1)
                    v(1) = (1.0_c_float - abs(v(3))) * sign(1.0_c_float, held)
                    v(3) = (1.0_c_float - abs(held)) * sign(1.0_c_float, v(3))
                end if
                directions(:, i + DEPTH_SIDE * (j - 1)) = v / norm2(v)
            end do
        end do
    end subroutine depth_directions

    ! Das Texel (ab 1), in das eine Richtung fällt; die Umkehrung von depth_directions für den nächsten Texel.
    pure function depth_texel(direction) result(texel)
        real(c_float), intent(in) :: direction(3)
        integer :: texel

        real(c_float) :: v(3), a, b, total
        integer :: i, j

        total = max(abs(direction(1)) + abs(direction(2)) + abs(direction(3)), 1.0e-9_c_float)
        v = direction / total
        a = v(1)
        b = v(3)
        if (v(2) < 0.0_c_float) then
            a = (1.0_c_float - abs(v(3))) * sign(1.0_c_float, v(1))
            b = (1.0_c_float - abs(v(1))) * sign(1.0_c_float, v(3))
        end if
        i = min(max(floor((a * 0.5_c_float + 0.5_c_float) * real(DEPTH_SIDE, c_float)), 0), DEPTH_SIDE - 1)
        j = min(max(floor((b * 0.5_c_float + 0.5_c_float) * real(DEPTH_SIDE, c_float)), 0), DEPTH_SIDE - 1)
        texel = i + 1 + DEPTH_SIDE * j
    end function depth_texel

    ! Zählt einen Strahl in Richtung direction, der die Strecke seen sah, in die Keulen aller Texel. weights und totals
    ! sammeln bis depth_finish; am Anfang null.
    pure subroutine depth_add(directions, direction, seen, weights, totals)
        real(c_float), intent(in) :: directions(3, DEPTH_TEXELS), direction(3), seen
        real(c_float), intent(inout) :: weights(DEPTH_TEXELS), totals(DEPTH_VALUES, DEPTH_TEXELS)

        real(c_float) :: c
        integer :: texel

        do texel = 1, DEPTH_TEXELS
            c = directions(1, texel) * direction(1) + directions(2, texel) * direction(2) + directions(3, texel) * direction(3)
            if (c > LOBE_FROM) then
                c = c**LOBE_POWER
                weights(texel) = weights(texel) + c
                totals(1, texel) = totals(1, texel) + c * seen
                totals(2, texel) = totals(2, texel) + c * seen * seen
            end if
        end do
    end subroutine depth_add

    ! Aus dem Gesammelten das Feld. Ein Texel, in dessen Keule kein Strahl fiel, sieht nichts: die Grenze reach.
    pure subroutine depth_finish(weights, totals, reach, field)
        real(c_float), intent(in) :: weights(DEPTH_TEXELS), totals(DEPTH_VALUES, DEPTH_TEXELS), reach
        real(c_float), intent(out) :: field(DEPTH_VALUES, DEPTH_TEXELS)

        integer :: texel

        do texel = 1, DEPTH_TEXELS
            if (weights(texel) > 1.0e-6_c_float) then
                field(:, texel) = totals(:, texel) / weights(texel)
            else
                field(1, texel) = reach
                field(2, texel) = reach * reach
            end if
        end do
    end subroutine depth_finish

    ! Rechnet das Tiefenfeld der Messpunkte list (Nummern im Gitter, x am schnellsten, ab 1) durch die Voxel: alle
    ! RAY_SETS Sätze von RAYS_PER_PROBE festen Richtungen wie relight_probes, aber gedreht nach dem Weltindex des
    ! Messpunkts: Ein gerücktes Gitter rechnet denselben Punkt wie ein frisch angelegtes. stuck: Bei mindestens der
    ! Hälfte der Sätze ist die nächste Fläche eine Rückseite (dieselbe Regel wie im Laufzeitlicht). Der Abstand ist der
    ! Eintritt ins Voxel, also bis zu einem Voxel zu kurz; gemessen trennt das am besten ohne Zuschlag.
    ! Jeder Messpunkt für sich: Verschiedene Bereiche von list dürfen gleichzeitig laufen.
    pure subroutine voxel_depth(field, directions, origin, spacing, counts, list, depth, stuck)
        type(voxel_field), intent(in) :: field
        real(c_float), intent(in) :: directions(3, DEPTH_TEXELS), origin(3), spacing(3)
        integer, intent(in) :: counts(3), list(:)
        real(c_float), intent(out) :: depth(:, :, :)
        logical, intent(out) :: stuck(:)

        real(c_float), parameter :: GOLDEN_ANGLE = 2.39996323_c_float
        real(c_float) :: weights(DEPTH_TEXELS), totals(DEPTH_VALUES, DEPTH_TEXELS), place(3), rotation(3, 3), direction(3)
        real(c_float) :: height, radius, around, distance, normal(3), color(3), nearest_front, nearest_behind, reach, seen
        integer :: entry, probe, set, ray, votes, cell(3)
        logical :: hit, from_behind

        reach = depth_reach(spacing)
        do entry = 1, size(list)
            probe = list(entry) - 1
            place = origin + spacing * real([modulo(probe, counts(1)), modulo(probe / counts(1), counts(2)), &
                                             probe / (counts(1) * counts(2))], c_float)
            ! Der Weltindex des Messpunkts (Zellen des Abstands, vom Weltursprung aus): Er bleibt beim Rücken
            ! derselbe, der Platz im Fenster nicht. Je Achse getrennt, damit keine Feldkopie entsteht.
            cell(1) = nint(place(1) / spacing(1))
            cell(2) = nint(place(2) / spacing(2))
            cell(3) = nint(place(3) / spacing(3))
            weights = 0.0_c_float
            totals = 0.0_c_float
            votes = 0
            do set = 0, RAY_SETS - 1
                rotation = ray_rotation_at(cell, set)
                nearest_front = huge(1.0_c_float)
                nearest_behind = huge(1.0_c_float)
                do ray = 1, RAYS_PER_PROBE
                    height = 1.0_c_float - 2.0_c_float * (real(ray, c_float) - 0.5_c_float) / real(RAYS_PER_PROBE, c_float)
                    radius = sqrt(max(1.0_c_float - height * height, 0.0_c_float))
                    around = GOLDEN_ANGLE * real(ray, c_float)
                    direction = matmul(rotation, [radius * cos(around), height, radius * sin(around)])
                    call field%trace(place, direction, hit, distance, normal, color, from_behind)
                    seen = reach
                    if (hit .and. distance <= reach) then
                        seen = distance
                        if (from_behind) then
                            nearest_behind = min(nearest_behind, distance)
                        else
                            nearest_front = min(nearest_front, distance)
                        end if
                    end if
                    call depth_add(directions, direction, seen, weights, totals)
                end do
                if (nearest_behind < nearest_front) votes = votes + 1
            end do
            call depth_finish(weights, totals, reach, depth(:, :, entry))
            stuck(entry) = 2 * votes >= RAY_SETS
        end do
    end subroutine voxel_depth

end module probe_depth
