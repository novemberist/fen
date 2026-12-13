! Schatten für Punktlichter (Weg A): Zustand der Engine-Schicht. set-point-shadows gibt Plätze frei (Vorgabe 0: kein
! Durchgang, kein Speicher, keine Arbeit je Bild); point_shadows_step wählt in jedem festen Schritt der Spiellogik die
! Lichter und rückt die Rampe vor (point_shadow.f90), engine_scene zeichnet je gewähltem Licht sechs Würfelflächen in
! die Felder unter den Strahlern. Die Listen der Flächen stehen hier in einer eigenen Reservierung, die erst beim ersten
! Einschalten entsteht; die Einstellung gehört der Engine wie die Ordnung der Lichtzellen und bleibt bei Weltleeren und
! F5 stehen.
module engine_point_shadows
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: int64
    use :: point_shadow, only: point_choice, point_choose, point_rank, point_face_matrix, point_code, &
        POINT_SHADOW_LIGHTS, POINT_BIG_LIGHTS, POINT_FACES, POINT_SHADOW_VIEWS
    use :: light_cells, only: MAX_LIGHTS, light_tube_on, light_flags, LIGHT_SMOOTH_FALLOFF, light_stage_of
    use :: engine_world, only: MAX_MODELS, camera, viewport_active, viewport_camera, collecting_viewport, &
        light_count, light_on, light_used, light_shadow, light_cone, light_position, light_color, light_range
    implicit none
    private

    public :: point_shadows_set, point_shadows_step, point_shadows_frame, point_shadows_stats

    ! Freigegebene Plätze (0..8) und Feldgröße (512 oder 1024).
    integer, public, protected :: point_wanted = 0
    integer, public, protected :: point_size = 512
    ! Für die Karte: so viele Lichter mit dieser Feldgröße hat sie je verlangt (sie wächst nur).
    integer, public, protected :: point_atlas_height = 0
    type(point_choice), save :: choice
    integer(int64), save :: missed_total = 0
    ! Listen der Würfelflächen dieses Bildes (eigene Reservierung, angelegt beim ersten Einschalten).
    integer, allocatable, public :: point_first(:, :), point_instances(:, :)

contains

    ! set-point-shadows: count Plätze (0..8) mit Feldgröße size (512 oder 1024; 1024 nur bis 4 Lichter). false, wenn
    ! die Angabe nicht gilt; dann bleibt alles, wie es war.
    function point_shadows_set(count, size) result(ok)
        integer, intent(in) :: count, size
        logical :: ok

        integer :: height

        ok = .false.
        if (count < 0 .or. count > POINT_SHADOW_LIGHTS) return
        if (size /= 512 .and. size /= 1024) return
        if (size == 1024 .and. count > POINT_BIG_LIGHTS) return
        ok = .true.
        point_wanted = count
        point_size = size
        if (count == 0) return
        height = point_height(count, size)
        point_atlas_height = max(point_atlas_height, height)
        if (.not. allocated(point_first)) then
            allocate (point_first(MAX_MODELS, POINT_SHADOW_VIEWS), point_instances(MAX_MODELS, POINT_SHADOW_VIEWS))
            point_first = 0
            point_instances = 0
        end if
    end function point_shadows_set

    ! Höhe der Felder unter den Strahlern (point_atlas_rows) ohne Abhängigkeit vom Renderer.
    pure function point_height(count, size) result(height)
        integer, intent(in) :: count, size
        integer :: height

        integer :: per_row

        per_row = 4096 / size
        height = ((POINT_FACES * count + per_row - 1) / per_row) * size
    end function point_height

    ! Ein fester Schritt der Spiellogik (engine_frame): Auswahl und Rampe nach dem Ort der Kamera. Ohne Plätze und ohne
    ! gewähltes Licht kostet es nichts.
    subroutine point_shadows_step()
        logical :: allowed(MAX_LIGHTS)
        real(c_float) :: rank(MAX_LIGHTS), eye(3)
        integer :: light, missed, n

        if (point_wanted == 0 .and. all(choice%light == 0)) return
        eye = camera%eye
        if (viewport_active(1)) eye = viewport_camera(1)%eye
        n = min(light_count, MAX_LIGHTS)
        allowed = .false.
        rank = 0.0_c_float
        do light = 1, n
            if (.not. (light_used(light) .and. light_on(light) .and. light_shadow(light))) cycle
            ! Lichter einer Bühne werfen keinen Schatten in die Welt.
            if (light_stage_of(light) /= 0) cycle
            ! Strahler haben ihre eigenen Felder; eine Röhre bekommt keinen Würfel (ihr Licht kommt von einer
            ! Strecke, ein Würfel an einem Punkt gäbe falsche Schatten).
            if (light_cone(2, light) > 0.0_c_float .or. light_tube_on(light)) cycle
            rank(light) = point_rank(eye, light_position(:, light), light_color(:, light), light_range(light), &
                                     iand(int(light_flags(light)), LIGHT_SMOOTH_FALLOFF) /= 0)
            ! Nur endliche Lichter mit Reichweite: Ein NaN-Ort bekommt keinen Würfel.
            allowed(light) = finite_light(light)
        end do
        call point_choose(choice, allowed(:n), rank(:n), point_wanted, missed)
        missed_total = missed_total + missed
    end subroutine point_shadows_step

    logical function finite_light(light)
        integer, intent(in) :: light

        finite_light = all(abs(light_position(:, light)) < 1.0e18_c_float) .and. light_range(light) > 0.0_c_float &
                       .and. light_range(light) < 1.0e18_c_float
    end function finite_light

    ! Für das Bild: je Platz das Licht (0 kein Schatten in diesem Bild), Kodierung für den Lichtsatz und die sechs
    ! Matrizen. Zusätzliche Ansichten des Editors (Plätze 2 bis 4) bekommen keine.
    subroutine point_shadows_frame(lights, codes, matrices)
        integer, intent(out) :: lights(POINT_SHADOW_LIGHTS), codes(POINT_SHADOW_LIGHTS)
        real(c_float), intent(out) :: matrices(4, 4, POINT_FACES, POINT_SHADOW_LIGHTS)

        integer :: slot, light, face

        lights = 0
        codes = 0
        matrices = 0.0_c_float
        if (point_wanted == 0 .or. collecting_viewport /= 1) return
        do slot = 1, min(point_wanted, POINT_SHADOW_LIGHTS)
            light = choice%light(slot)
            if (light < 1 .or. light > light_count) cycle
            if (choice%level(slot) <= 0) cycle
            ! Seit dem Schritt aus- oder zurückgegeben, Strahler oder Röhre geworden: in diesem Bild ohne.
            if (.not. (light_used(light) .and. light_on(light) .and. light_shadow(light))) cycle
            ! Lichter einer Bühne werfen keinen Schatten in die Welt.
            if (light_stage_of(light) /= 0) cycle
            if (light_cone(2, light) > 0.0_c_float .or. light_tube_on(light) .or. .not. finite_light(light)) cycle
            lights(slot) = light
            codes(slot) = point_code(slot, point_size, choice%level(slot))
            do face = 1, POINT_FACES
                matrices(:, :, face, slot) = point_face_matrix(light_position(:, light), light_range(light), face, point_size)
            end do
        end do
    end subroutine point_shadows_frame

    ! Für Skripte: Plätze, Feldgröße, gerade gewählte Lichter mit Schatten und wie oft (Licht mal Schritt) ein
    ! erlaubtes Licht mit Rang über 0 keinen Platz fand.
    subroutine point_shadows_stats(wanted, size, active, missed)
        integer, intent(out) :: wanted, size, active
        integer(int64), intent(out) :: missed

        wanted = point_wanted
        size = point_size
        active = count(choice%light > 0 .and. choice%level > 0)
        missed = missed_total
    end subroutine point_shadows_stats

end module engine_point_shadows
