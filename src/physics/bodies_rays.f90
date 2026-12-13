! Strahlen durch das dauerhafte Grobphasengitter. Die Geometrie und der lineare Weg ohne Gitter stehen in
! bodies_contacts: Das Aussieben verändert weder ihre Rechnung noch die Reihenfolge der geprüften Körper.
submodule (bodies) bodies_rays
    implicit none

contains

    module function raycast(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, static_only, &
                            solid, among, yaw_values, exclude, visible_only) result(hit)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        logical, intent(in), optional :: static_only, solid
        integer, intent(in), optional :: among(:)
        real(c_float), contiguous, intent(in), optional :: yaw_values(:)
        integer, intent(in), optional :: exclude(:)
        logical, intent(in), optional :: visible_only
        type(ray_hit) :: hit

        integer :: count
        logical :: usable

        ! among behält seine ausdrückliche Reihenfolge und die Drehungen des letzten gewöhnlichen Strahls.
        if (present(among)) then
            hit = self%raycast_linear(px, py, pz, scale, alive, origin, direction, max_distance, ignore, &
                                      static_only, solid, among, exclude=exclude, visible_only=visible_only)
            return
        end if
        if (present(yaw_values)) call sync_ray_yaw(self, yaw_values)
        ! Geführte Netze stehen für den Strahl, wo ihre Entities jetzt stehen (auch versetzt oder gedreht seit dem Schritt).
        if (self%led_mesh_count > 0) call follow_meshes(self, px, py, pz, scale)
        if (norm2(direction) < 1.0e-6_c_float) return
        if (self%dirty) call self%refresh(alive, px, py, pz)
        call ray_candidates(self, px, py, pz, scale, alive, origin, direction, max_distance, count, usable, .false.)
        if (usable) then
            hit = self%raycast_linear(px, py, pz, scale, alive, origin, direction, max_distance, ignore, &
                                      static_only, solid, self%ray_slots(:count), exclude=exclude, visible_only=visible_only)
        else
            hit = self%raycast_linear(px, py, pz, scale, alive, origin, direction, max_distance, ignore, static_only, &
                                      solid, exclude=exclude, visible_only=visible_only)
        end if
    end function raycast

    module subroutine raycast_all(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                  count, static_only, yaw_values, exclude, visible_only)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        type(ray_pass), intent(inout) :: passes(:)
        integer, intent(out) :: count
        logical, intent(in), optional :: static_only
        real(c_float), contiguous, intent(in), optional :: yaw_values(:)
        integer, intent(in), optional :: exclude(:)
        logical, intent(in), optional :: visible_only

        integer :: candidates
        logical :: usable

        if (present(yaw_values)) call sync_ray_yaw(self, yaw_values)
        ! Geführte Netze stehen für den Strahl, wo ihre Entities jetzt stehen (auch versetzt oder gedreht seit dem Schritt).
        if (self%led_mesh_count > 0) call follow_meshes(self, px, py, pz, scale)
        count = 0
        if (norm2(direction) < 1.0e-6_c_float) return
        if (self%dirty) call self%refresh(alive, px, py, pz)
        call ray_candidates(self, px, py, pz, scale, alive, origin, direction, max_distance, candidates, usable, .true.)
        if (usable) then
            call raycast_all_filtered(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                      count, static_only, self%ray_slots(:candidates), exclude=exclude, &
                                      visible_only=visible_only)
        else
            call self%raycast_all_linear(px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                         count, static_only, exclude=exclude, visible_only=visible_only)
        end if
    end subroutine raycast_all

    ! Drehungen sind über FFI direkt schreibbar; nur geänderte Werte übertragen, keine volle Array-Kopie je Strahl.
    ! Auch Körper außerhalb der Kandidaten bleiben aktuell: body_frame, Debug-Ansicht und among lesen yaw mit.
    subroutine sync_ray_yaw(self, values)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: values(:)

        integer :: slot

        do concurrent (slot = 1:size(values))
            if (transfer(self%yaw(slot), 0_c_int32_t) /= transfer(values(slot), 0_c_int32_t)) self%yaw(slot) = values(slot)
        end do
    end subroutine sync_ray_yaw

    subroutine ray_candidates(self, px, py, pz, scale, alive, origin, direction, distance, count, usable, unique_slots)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: origin(3), direction(3), distance
        integer, intent(out) :: count
        logical, intent(out) :: usable
        logical, intent(in) :: unique_slots

        real(c_float), allocatable :: centers(:, :), radii(:)
        real(c_float) :: low(3), high(3), unit(3)
        integer :: n, total, k, slot, rank, kept
        logical :: changed

        count = 0
        usable = .false.
        total = self%dynamic_count + self%static_count
        if (total < self%ray_threshold) return
        n = size(px)
        ! Die drehungsunabhängige Hülle setzt eine endliche, orthogonale Lage voraus. Fehlerhafte direkte Eingaben
        ! behalten ihre scheinbaren Treffer: dafür die genaue lineare Prüfung ohne Aussieben.
        if (.not. all(ieee_is_finite(self%yaw(:n)))) return
        if (self%any_turning) then
            do k = 1, self%dynamic_count
                slot = self%dynamic_list(k)
                if (slot > n) cycle
                if (.not. rigid(self, slot)) cycle
                if (.not. all(ieee_is_finite(self%spin(:, slot)))) return
                if (abs(dot_product(self%spin(:, slot), self%spin(:, slot)) - 1.0_c_float) > 1.0e-5_c_float) return
            end do
        end if
        ! Ohne Setter/Änderungszähler für die Skriptzeiger kann keine Struktur blind über mehrere Strahlen gelten.
        ! Vier zusammenhängende Vergleiche erkennen Ort/Größe auch im selben Skriptschritt; keine Geometrie und keine
        ! Kopie, solange nichts geändert wurde. half/shape sind öffentlich für Fortran-Aufrufer, deshalb ebenso prüfen.
        changed = self%ray_cached_size /= n
        if (.not. changed) then
            changed = any(self%ray_x(:n) /= px) .or. any(self%ray_y(:n) /= py) .or. any(self%ray_z(:n) /= pz) &
                      .or. any(self%ray_scale(:n) /= scale) .or. any(self%ray_alive(:n) .neqv. alive) &
                      .or. any(self%ray_half(:, :n) /= self%half(:, :n)) &
                      .or. any(self%ray_shapes(:n) /= self%shape(:n))
        end if
        if (changed) then
            allocate (centers(3, total), radii(total))
            do k = 1, total
                if (k <= self%dynamic_count) then
                    slot = self%dynamic_list(k)
                else
                    slot = self%static_list(k - self%dynamic_count)
                end if
                self%ray_order(k) = slot
                ! Der lineare Weg überspringt Plätze außerhalb der übergebenen Orte; im Gitter weiterschleppen und
                ! beim genauen Prüfen ebenso überspringen. Kein Zugriff außerhalb von px.
                centers(:, k) = 0.0_c_float
                radii(k) = huge(1.0_c_float)
                if (slot > n) cycle
                centers(1, k) = px(slot)
                centers(2, k) = py(slot)
                centers(3, k) = pz(slot)
                select case (self%shape(slot))
                case (SHAPE_MESH)
                    call self%meshes(self%mesh_index(slot))%frame(low, high)
                    centers(:, k) = 0.5_c_float * low + 0.5_c_float * high
                    radii(k) = norm2(high - centers(:, k))
                case (SHAPE_SPHERE)
                    radii(k) = self%half(1, slot) * scale(slot)
                case (SHAPE_CAPSULE)
                    radii(k) = (self%half(1, slot) + self%half(2, slot)) * scale(slot)
                case default
                    radii(k) = norm2(self%half(:, slot)) * scale(slot)
                end select
                ! Formversatz: Die Kugel des Gitters umfasst die Form, gleich wie Hochachse und Lage stehen (so gilt
                ! das Gitter weiter, wenn sich nur eine Drehung ändert). Die Hochachse lässt den senkrechten Anteil
                ! liegen: Er verschiebt die Mitte, nur der waagerechte vergrößert den Radius. Mit spin (frei drehend,
                ! rollend) bleibt die Mitte am Ort, und der ganze Versatz kommt zum Radius.
                if (self%offset_count > 0) then
                    if (self%shifted(slot)) then
                        if (self%rolls(slot) .or. rigid(self, slot)) then
                            radii(k) = radii(k) + norm2(self%offset(:, slot)) * scale(slot)
                        else
                            centers(2, k) = centers(2, k) + self%offset(2, slot) * scale(slot)
                            radii(k) = radii(k) + norm2(self%offset([1, 3], slot)) * scale(slot)
                        end if
                    end if
                end if
                ! Luft für die gerundete Drehmatrix; der Radius ist sonst unabhängig von yaw und spin.
                radii(k) = radii(k) * 1.001_c_float
            end do
            call self%rays%build(centers, radii)
            self%ray_x(:n) = px
            self%ray_y(:n) = py
            self%ray_z(:n) = pz
            self%ray_scale(:n) = scale
            self%ray_alive(:n) = alive
            self%ray_half(:, :n) = self%half(:, :n)
            self%ray_shapes(:n) = self%shape(:n)
            self%ray_cached_size = n
        end if
        unit = direction / norm2(direction)
        call self%rays%query(origin, unit, distance, self%ray_slots, count, usable)
        if (.not. usable) return
        kept = 0
        do k = 1, count
            rank = self%ray_slots(k)
            slot = self%ray_order(rank)
            ! Bei allen Treffern gilt jeder Platz einmal. Einzelstrahlen behalten die Folge für Gleichstände.
            if (unique_slots .and. rank > self%dynamic_count .and. self%kind(slot) == BODY_DYNAMIC) cycle
            kept = kept + 1
            self%ray_slots(kept) = slot
        end do
        count = kept
    end subroutine ray_candidates

end submodule bodies_rays
