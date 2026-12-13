! Schatten für Punktlichter: Rechenkern ohne Grafik. Hier stehen Auswahl der Lichter, Rampe beim Wechsel, Lage der
! Felder in der Schattenkarte, die sechs Matrizen der Würfelflächen und die Kodierung des Felds im Lichtsatz.
!
! Felder: Unter der Zeile der Strahler (y = 2 * SHADOW_MAP_SIZE + SPOT_MAP_SIZE = 5120 Texel) liegen die Würfelflächen
! zeilenweise nebeneinander, je Licht sechs (Fläche k = 6 * (Platz - 1) + Fläche - 1, ab 0), je Zeile 4096 / Feldgröße.
! Jede Fläche wird mit etwas mehr als 90 Grad gezeichnet (Brennweite (n - 6) / n), so dass die inneren n - 6 Texel
! genau die 90 Grad tragen und je drei Texel Rand bleiben: Die neun Proben im Shader verlassen ihr Feld nie.
!
! Flächen (F Blickrichtung, U oben, R = F x U rechts; in look_at genau diese Achsen):
!   1: +x, oben +y, rechts +z    2: -x, oben +y, rechts -z    3: +y, oben +z, rechts +x
!   4: -y, oben -z, rechts +x    5: +z, oben +y, rechts -x    6: -z, oben +y, rechts +x
! shaders/mesh.frag (point_shadow) liest dieselbe Anordnung.
!
! Kodierung im Lichtsatz (Feld record + 14, das der Strahler): 0 kein Schatten, 1..SPOT_SHADOWS ein Strahlerfeld,
! darüber SPOT_SHADOWS + 1 + (Platz - 1) + 8 * groß + 16 * Stufe mit Platz 1..8, groß 1 bei 1024², Stufe 1..15 der
! Rampe. Strahler tragen ihr Feld plus POINT_SPOT_LINEAR (Versatz linear mit dem Abstand, immer).
! Alles ganze Zahlen, als Gleitkommazahl genau.
module point_shadow
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    implicit none
    private

    public :: point_choice, point_choose, point_rank, point_face_matrix, point_field_origin, point_code
    public :: point_face_of, point_face_texel, point_depth, point_atlas_rows

    ! Höchstens so viele Punktlichter mit Schatten; 1024² nur bis POINT_BIG_LIGHTS.
    integer, parameter, public :: POINT_SHADOW_LIGHTS = 8, POINT_BIG_LIGHTS = 4
    integer, parameter, public :: POINT_FACES = 6, POINT_SHADOW_VIEWS = POINT_SHADOW_LIGHTS * POINT_FACES
    ! Rampe beim Wechsel: so viele feste Schritte (0,25 s bei TICK = 1/60 s) bis zur vollen Stärke.
    integer, parameter, public :: POINT_RAMP_STEPS = 15
    ! Rand je Seite in Texeln und Nah-Ebene der Würfelflächen.
    integer, parameter, public :: POINT_MARGIN_TEXELS = 3
    real(c_float), parameter, public :: POINT_NEAR = 0.05_c_float
    ! Ein neues Licht verdrängt ein gewähltes erst bei diesem Vielfachen von dessen Rang (Hysterese).
    real(c_float), parameter, public :: POINT_HYSTERESIS = 1.25_c_float
    ! Lage der Felder in der Karte (Texel): Breite der Karte, erste Zeile unter den Strahlern.
    integer, parameter, public :: POINT_ATLAS_WIDTH = 4096, POINT_ATLAS_TOP = 5120
    ! Grundwert der Kodierung (SPOT_SHADOWS in pipelines.f90 und lighting.glsl).
    integer, parameter :: SPOT_FIELDS = 4
    ! Zuschlag auf das Feld eines Strahlers mit linearem Versatz (über allen Werten der Punktlichter, höchstens 260).
    integer, parameter, public :: POINT_SPOT_LINEAR = 512

    ! Gewählte Lichter je Platz: Nummer (0 frei), Stufe der Rampe (0..POINT_RAMP_STEPS) und ob es ausblendet.
    type :: point_choice
        integer :: light(POINT_SHADOW_LIGHTS) = 0
        integer :: level(POINT_SHADOW_LIGHTS) = 0
        logical :: leaving(POINT_SHADOW_LIGHTS) = .false.
    end type point_choice

contains

    ! Rang eines Punktlichts: Abfall (smooth oder 1/(1+d²) mit weichem Fenster) mal stärkster Farbkomponente
    ! am Ort der Kamera im Raum. 0 außerhalb der Reichweite und für alles, was keine endliche Zahl ist.
    pure function point_rank(eye, position, color, range, smooth) result(weight)
        real(c_float), intent(in) :: eye(3), position(3), color(3), range
        logical, intent(in) :: smooth
        real(c_float) :: weight

        real(c_float) :: d2, r2, q, window, attenuation

        weight = 0.0_c_float
        if (.not. (all(ieee_is_finite(position)) .and. ieee_is_finite(range))) return
        if (range <= 0.0_c_float .or. range > 1.0e18_c_float) return
        d2 = sum((eye - position)**2)
        r2 = range * range
        if (.not. (d2 < r2)) return
        q = d2 / r2
        if (smooth) then
            attenuation = 1.0_c_float - q * (3.0_c_float - 2.0_c_float * sqrt(q))
        else
            window = min(max(1.0_c_float - q * q, 0.0_c_float), 1.0_c_float)
            attenuation = window * window / (1.0_c_float + d2)
        end if
        weight = attenuation * max(max(color(1), color(2)), max(color(3), 0.0_c_float))
        if (.not. ieee_is_finite(weight)) weight = 0.0_c_float
    end function point_rank

    ! Ein fester Schritt der Auswahl. allowed: Licht darf Schatten werfen (an, erlaubt, Punktlicht, keine Röhre);
    ! rank: sein Rang (point_rank). capacity: so viele Plätze sind frei gegeben (0..POINT_SHADOW_LIGHTS). missed
    ! zählt nach dem Schritt die erlaubten Lichter mit Rang über 0, die keinen Platz haben.
    !
    ! Ablauf: Nicht mehr erlaubte Lichter und Plätze über capacity fallen sofort heraus. Dann rückt jede Rampe einen
    ! Schritt (ausblendende abwärts, bei 0 wird der Platz frei, die übrigen aufwärts bis POINT_RAMP_STEPS). Freie
    ! Plätze bekommen die stärksten noch nicht gewählten Lichter (Stufe 0, bei gleichem Rang die kleinere Nummer).
    ! Ist kein Platz frei, beginnt das schwächste gewählte Licht auszublenden, sobald ein ungewähltes mehr als
    ! POINT_HYSTERESIS mal so stark ist (je ausblendendem Platz eines mehr). Ein Tausch dauert also 2 * POINT_RAMP_STEPS.
    pure subroutine point_choose(choice, allowed, rank, capacity, missed)
        type(point_choice), intent(inout) :: choice
        logical, intent(in) :: allowed(:)
        real(c_float), intent(in) :: rank(:)
        integer, intent(in) :: capacity
        integer, intent(out) :: missed

        integer :: slot, light, wanted, leaving, weakest, k, best, places
        logical :: taken(size(allowed))
        real(c_float) :: low

        places = min(max(capacity, 0), POINT_SHADOW_LIGHTS)
        do slot = 1, POINT_SHADOW_LIGHTS
            light = choice%light(slot)
            if (light == 0) cycle
            if (slot > places .or. light > size(allowed)) then
                call drop(choice, slot)
            else if (.not. allowed(light)) then
                call drop(choice, slot)
            end if
        end do
        do slot = 1, POINT_SHADOW_LIGHTS
            if (choice%light(slot) == 0) cycle
            if (choice%leaving(slot)) then
                choice%level(slot) = choice%level(slot) - 1
                if (choice%level(slot) <= 0) call drop(choice, slot)
            else
                choice%level(slot) = min(choice%level(slot) + 1, POINT_RAMP_STEPS)
            end if
        end do
        taken = .false.
        do slot = 1, POINT_SHADOW_LIGHTS
            if (choice%light(slot) > 0) taken(choice%light(slot)) = .true.
        end do
        do slot = 1, places
            if (choice%light(slot) /= 0) cycle
            best = strongest(allowed, rank, taken, 1)
            if (best == 0) exit
            choice%light(slot) = best
            choice%level(slot) = 0
            choice%leaving(slot) = .false.
            taken(best) = .true.
        end do
        ! Kein freier Platz: höchstens ein weiteres Licht beginnt auszublenden.
        if (places > 0) then
            if (all(choice%light(:places) > 0)) then
                leaving = count(choice%leaving(:places))
                wanted = strongest(allowed, rank, taken, leaving + 1)
                weakest = 0
                low = huge(1.0_c_float)
                do slot = 1, places
                    if (choice%leaving(slot)) cycle
                    light = choice%light(slot)
                    ! Bei gleichem Rang geht das Licht mit der größeren Nummer.
                    if (weakest == 0) then
                        low = rank(light)
                        weakest = slot
                    else if (rank(light) < low .or. (rank(light) == low .and. light > choice%light(weakest))) then
                        low = rank(light)
                        weakest = slot
                    end if
                end do
                if (wanted > 0 .and. weakest > 0) then
                    if (rank(wanted) > POINT_HYSTERESIS * low) choice%leaving(weakest) = .true.
                end if
            end if
        end if
        missed = 0
        do k = 1, size(allowed)
            if (allowed(k) .and. .not. taken(k) .and. rank(k) > 0.0_c_float) missed = missed + 1
        end do
    end subroutine point_choose

    pure subroutine drop(choice, at)
        type(point_choice), intent(inout) :: choice
        integer, intent(in) :: at

        choice%light(at) = 0
        choice%level(at) = 0
        choice%leaving(at) = .false.
    end subroutine drop

    ! Das n-stärkste erlaubte, noch nicht gewählte Licht mit Rang über 0 (0: keines); bei gleichem Rang die kleinere
    ! Nummer.
    pure function strongest(allowed, rank, taken, n) result(found)
        logical, intent(in) :: allowed(:), taken(:)
        real(c_float), intent(in) :: rank(:)
        integer, intent(in) :: n
        integer :: found

        integer :: round, i
        logical :: used(size(allowed))
        real(c_float) :: top

        used = taken
        found = 0
        do round = 1, n
            found = 0
            top = 0.0_c_float
            do i = 1, size(allowed)
                if (.not. allowed(i) .or. used(i)) cycle
                if (rank(i) > top) then
                    top = rank(i)
                    found = i
                end if
            end do
            if (found == 0) return
            used(found) = .true.
        end do
    end function strongest

    ! Ecke des Felds einer Würfelfläche in der Karte (Texel): Platz 1..8, Fläche 1..6, Feldgröße 512 oder 1024.
    pure subroutine point_field_origin(slot, face, size, x, y)
        integer, intent(in) :: slot, face, size
        integer, intent(out) :: x, y

        integer :: k, per_row

        per_row = POINT_ATLAS_WIDTH / size
        k = POINT_FACES * (slot - 1) + face - 1
        x = mod(k, per_row) * size
        y = POINT_ATLAS_TOP + (k / per_row) * size
    end subroutine point_field_origin

    ! So viele Texel Höhe brauchen lights Lichter mit Feldgröße size unter den Strahlern.
    pure function point_atlas_rows(lights, size) result(height)
        integer, intent(in) :: lights, size
        integer :: height

        integer :: per_row

        height = 0
        if (lights <= 0 .or. size <= 0) return
        per_row = POINT_ATLAS_WIDTH / size
        height = ((POINT_FACES * lights + per_row - 1) / per_row) * size
    end function point_atlas_rows

    ! Projektion mal Blick der Würfelfläche face (1..6) eines Lichts am Ort position mit Reichweite range: Brennweite
    ! (size - 2 * Rand) / size, Tiefe von POINT_NEAR bis max(range, 0.5) wie in perspective (math3d).
    pure function point_face_matrix(position, range, face, size) result(m)
        real(c_float), intent(in) :: position(3), range
        integer, intent(in) :: face, size
        real(c_float) :: m(4, 4)

        real(c_float) :: forward(3), up(3), right(3), view(4, 4), projection(4, 4), focal, far

        call face_axes(face, forward, up, right)
        view = 0.0_c_float
        view(1, 1:3) = right
        view(2, 1:3) = up
        view(3, 1:3) = -forward
        view(1:3, 4) = [-dot_product(right, position), -dot_product(up, position), dot_product(forward, position)]
        view(4, 4) = 1.0_c_float
        focal = real(size - 2 * POINT_MARGIN_TEXELS, c_float) / real(size, c_float)
        far = max(range, 0.5_c_float)
        projection = 0.0_c_float
        projection(1, 1) = focal
        projection(2, 2) = focal
        projection(3, 3) = far / (POINT_NEAR - far)
        projection(3, 4) = POINT_NEAR * far / (POINT_NEAR - far)
        projection(4, 3) = -1.0_c_float
        m = matmul(projection, view)
    end function point_face_matrix

    ! Achsen der Würfelfläche face (Tabelle im Kopf).
    pure subroutine face_axes(face, forward, up, right)
        integer, intent(in) :: face
        real(c_float), intent(out) :: forward(3), up(3), right(3)

        select case (face)
        case (1)
            forward = [1, 0, 0]; up = [0, 1, 0]; right = [0, 0, 1]
        case (2)
            forward = [-1, 0, 0]; up = [0, 1, 0]; right = [0, 0, -1]
        case (3)
            forward = [0, 1, 0]; up = [0, 0, 1]; right = [1, 0, 0]
        case (4)
            forward = [0, -1, 0]; up = [0, 0, -1]; right = [1, 0, 0]
        case (5)
            forward = [0, 0, 1]; up = [0, 1, 0]; right = [-1, 0, 0]
        case default
            forward = [0, 0, -1]; up = [0, 1, 0]; right = [1, 0, 0]
        end select
    end subroutine face_axes

    ! Welche Fläche die Richtung d vom Licht aus trägt (Hauptachse, bei Gleichstand x vor y vor z), wie im Shader.
    pure function point_face_of(d) result(face)
        real(c_float), intent(in) :: d(3)
        integer :: face

        if (abs(d(1)) >= abs(d(2)) .and. abs(d(1)) >= abs(d(3))) then
            face = merge(1, 2, d(1) >= 0.0_c_float)
        else if (abs(d(2)) >= abs(d(3))) then
            face = merge(3, 4, d(2) >= 0.0_c_float)
        else
            face = merge(5, 6, d(3) >= 0.0_c_float)
        end if
    end function point_face_of

    ! Ort im Feld (Texel ab der Ecke des Felds, x nach rechts, y nach unten) und Abstand entlang der Hauptachse, wie
    ! point_shadow im Shader ihn rechnet; zur Probe gegen point_face_matrix.
    pure subroutine point_face_texel(d, size, face, texel, major)
        real(c_float), intent(in) :: d(3)
        integer, intent(in) :: size
        integer, intent(out) :: face
        real(c_float), intent(out) :: texel(2), major

        real(c_float) :: forward(3), up(3), right(3), focal

        face = point_face_of(d)
        call face_axes(face, forward, up, right)
        major = dot_product(d, forward)
        focal = real(size - 2 * POINT_MARGIN_TEXELS, c_float) / real(size, c_float)
        texel(1) = (0.5_c_float + 0.5_c_float * focal * dot_product(d, right) / major) * real(size, c_float)
        texel(2) = (0.5_c_float - 0.5_c_float * focal * dot_product(d, up) / major) * real(size, c_float)
    end subroutine point_face_texel

    ! Tiefe in der Karte für den Abstand major entlang der Hauptachse (wie die Projektion sie schreibt).
    pure function point_depth(major, range) result(depth)
        real(c_float), intent(in) :: major, range
        real(c_float) :: depth

        real(c_float) :: far

        far = max(range, 0.5_c_float)
        depth = far * (major - POINT_NEAR) / ((far - POINT_NEAR) * major)
    end function point_depth

    ! Wert im Lichtsatz für Platz 1..8, Feldgröße und Stufe der Rampe; 0 bei Stufe 0 (kein Schatten).
    pure function point_code(slot, size, level) result(code)
        integer, intent(in) :: slot, size, level
        integer :: code

        code = 0
        if (level <= 0 .or. slot < 1 .or. slot > POINT_SHADOW_LIGHTS) return
        code = SPOT_FIELDS + slot + 8 * merge(1, 0, size > 512) + 16 * min(level, POINT_RAMP_STEPS)
    end function point_code

end module point_shadow
