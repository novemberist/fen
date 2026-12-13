! Körperwelt: eine Spielfigur synchron um einen Weg bewegen (wie CharacterController.Move in Unity, move_and_collide in
! Godot, NxController::move in PhysX). Teil von bodies, nur der Übersicht wegen in einer eigenen Datei.
!
! Die Figur geht den Weg in Stücken und löst nach jedem Stück ihre Berührungen mit denselben Routinen wie der Schritt
! (resolve, apply_contact: Gleiten an Wänden, Stufen, begehbare Schrägen, Filter, Gruppen), danach bleibt sie wie im
! Schritt am Boden (stay_on_ground). Alles andere zählt dabei als Hindernis (movable mit sweep_slot) und bekommt
! keinen Schritt: Kein anderer Körper bewegt sich, wacht auf oder ändert sein Tempo. Keine Schwerkraft; der Weg ist,
! was der Aufrufer will. Das Tempo der Figur bleibt, wie es war; ihr Bodenstand (grounded, Boden) ist danach der
! des Wegs, wie nach einem Schritt.
submodule (bodies) bodies_sweep
    use :: runtime_limits, only: limit_miss
    implicit none

    ! Höchstens so viele Stücke je Weg; jedes ist höchstens ein halber Radius lang (Quader: die Hälfte der kleinsten
    ! halben Kante), solange das nicht mehr Stücke ergäbe (längere Wege gehen in längeren Stücken).
    integer, parameter :: SWEEP_PIECES = 64

contains

    ! Bewegt die Spielfigur auf dem Platz slot um delta und liefert die Berührungen des Wegs als Bits (SWEEP_SIDE,
    ! SWEEP_UP: irgendwo auf dem Weg; SWEEP_DOWN: steht am Ende auf etwas), -1, wenn der Platz keine lebende Figur ist
    ! oder delta nicht endlich. span ist die Zeit, in der der Weg gilt (ein Schritt der Spiellogik): Daraus folgt das
    ! Tempo, an dem Stufensteigen und Einrasten die Richtung erkennen. px, py, pz sind die Orte (bei Formversatz die
    ! Mitten), wie der Schritt sie bekommt.
    module function move_figure(self, px, py, pz, scale, alive, slot, delta, span) result(flags)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        logical, contiguous, intent(in) :: alive(:)
        integer, intent(in) :: slot
        real(c_float), intent(in) :: delta(3), span
        integer :: flags

        real(c_float) :: kept(3), piece(3), stride
        integer :: pieces, part, found, iteration, c, j, others, fixed_count
        integer, allocatable :: fixed(:)

        flags = -1
        if (slot < 1 .or. slot > size(alive)) return
        if (.not. alive(slot)) return
        if (self%kind(slot) /= BODY_DYNAMIC .or. .not. self%character(slot)) return
        if (.not. all(abs(delta) < huge(1.0_c_float))) return
        if (.not. (span > 0.0_c_float)) return
        ! Geführte Netze stehen, wo ihre Entities jetzt stehen (wie zu Beginn eines Schritts).
        if (self%led_mesh_count > 0) call follow_meshes(self, px, py, pz, scale)
        kept = [self%velocity_x(slot), self%velocity_y(slot), self%velocity_z(slot)]
        self%velocity_x(slot) = delta(1) / span
        self%velocity_y(slot) = delta(2) / span
        self%velocity_z(slot) = delta(3) / span
        ! Kugel und Kapsel: der halbe Radius (half(2) ist bei Kapseln die halbe Strecke), Quader: die halbe kleinste
        ! halbe Kante. Erst begrenzen, dann runden: ein sehr langer Weg liefe sonst über die Ganzzahl.
        if (self%shape(slot) == SHAPE_BOX) then
            stride = max(0.5_c_float * minval(self%half(:, slot)) * scale(slot), 1.0e-3_c_float)
        else
            stride = max(0.5_c_float * self%half(1, slot) * scale(slot), 1.0e-3_c_float)
        end if
        pieces = max(1, ceiling(min(norm2(delta) / stride, real(SWEEP_PIECES, c_float))))
        piece = delta / real(pieces, c_float)
        ! Alle anderen Körper stehen für die Dauer des Wegs in der Liste des Unbeweglichen (ohne Speicher je Aufruf:
        ! move_alloc tauscht nur die Felder).
        if (.not. allocated(self%sweep_list)) allocate (self%sweep_list(size(self%kind)))
        others = 0
        do j = 1, size(alive)
            if (j == slot .or. .not. alive(j)) cycle
            if (self%kind(j) == BODY_NONE) cycle
            others = others + 1
            self%sweep_list(others) = j
        end do
        call move_alloc(self%static_list, fixed)
        call move_alloc(self%sweep_list, self%static_list)
        fixed_count = self%static_count
        self%static_count = others
        self%sweep_slot = slot
        self%sweep_flags = 0
        do part = 1, pieces
            self%climbing(slot) = .false.
            if (self%ladder_count > 0) self%climbing(slot) = on_ladder(self, slot, px(slot), py(slot), pz(slot), scale(slot))
            px(slot) = px(slot) + piece(1)
            py(slot) = py(slot) + piece(2)
            pz(slot) = pz(slot) + piece(3)
            self%was_grounded(slot) = self%grounded(slot)
            self%grounded(slot) = .false.
            self%supported(slot) = .false.
            call gather(found)
            ! Kein mitgebrachter Druck: Die Figur bewegt nichts, was frei dreht.
            do c = 1, min(found, KEPT_CONTACTS)
                self%kept_count(c) = 0
                self%kept_pushed(:, c) = 0.0_c_float
            end do
            do iteration = merge(0, 1, self%any_turning), ITERATIONS
                do c = 1, found
                    call resolve(self, px, py, pz, scale, c, .false., iteration == 0)
                end do
            end do
            call stay_on_ground(self, px, py, pz, scale, slot)
        end do
        self%sweep_slot = 0
        call move_alloc(self%static_list, self%sweep_list)
        call move_alloc(fixed, self%static_list)
        self%static_count = fixed_count
        flags = self%sweep_flags
        if (self%grounded(slot)) flags = ior(flags, SWEEP_DOWN)
        self%sweep_flags = 0
        self%velocity_x(slot) = kept(1)
        self%velocity_y(slot) = kept(2)
        self%velocity_z(slot) = kept(3)
        ! Das Strahlgitter erkennt den neuen Ort selbst (Vergleich der Orte in bodies_rays).

    contains

        ! Die Körper der Liste (alle anderen), deren Rahmen den der Figur am jetzigen Ort berühren, als Kandidatenpaare
        ! (Figur zuerst); bei Netzen nur, wo ein Dreieck nahe ist (wie static_range). Linear, wie die Suche gegen
        ! Unbewegliches im Schritt; Schlafende und Bewegliche zählen hier wie Festes.
        subroutine gather(count)
            integer, intent(out) :: count

            real(c_float) :: center(3), reach(3), other(3)
            integer :: j, k, near_triangle(1), near_count

            count = 0
            center = [px(slot), py(slot), pz(slot)]
            reach = extent_of(self, slot, scale(slot))
            do k = 1, self%static_count
                j = self%static_list(k)
                if (self%filters_active) then
                    if (.not. self%filters(slot)%solver_enabled .or. .not. self%filters(j)%solver_enabled) cycle
                    if (.not. filters_match(self%filters(slot), self%filters(j))) cycle
                end if
                if (self%shape(j) == SHAPE_MESH) then
                    associate (net => self%meshes(self%mesh_index(j)))
                        if (any(center - reach > net%high + MARGIN) .or. any(center + reach < net%low - MARGIN)) cycle
                        call net%triangles_in_box(center - reach - MARGIN, center + reach + MARGIN, near_triangle, near_count)
                        if (near_count == 0) cycle
                    end associate
                else
                    other = bounds_of(self, j, scale(j))
                    if (any(abs(center - [px(j), py(j), pz(j)]) > reach + other + 2.0_c_float * MARGIN)) cycle
                end if
                if (count == size(self%candidate_a)) then
                    call limit_miss("Körperpaare", 1, size(self%candidate_a))
                    exit
                end if
                count = count + 1
                self%candidate_a(count) = int(slot, c_int32_t)
                self%candidate_b(count) = int(j, c_int32_t)
            end do
        end subroutine gather

    end function move_figure

end submodule bodies_sweep
