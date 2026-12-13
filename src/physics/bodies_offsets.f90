! Formversatz der Körper: Die Form eines Platzes liegt um offset neben dem Ort seiner Entity, wie Collider.center in
! Unity oder die Lage einer CollisionShape3D in Godot. Die Körperwelt selbst rechnet nur mit Formmitten: Wer sie mit den
! Orten der Entities ruft (entity_store), rechnet an der Grenze um: enter_centers setzt vor einem Schritt nur die
! versetzten Plätze auf ihre Mitte, leave_centers danach zurück auf den Ort der Entity; Strahlen und Abfragen nehmen
! center_of je geprüftem Körper (shifted). Ohne Platz mit Versatz (offset_count 0) ruft der Aufrufer die Welt ohne
! Umrechnung: bitgleich durch denselben Weg.
!
! Die Mitte ist Ort + R · (Größe · Versatz). R ist die Drehung, mit der das Bild die Entity zeichnet, ohne ihre
! Neigung um x und z: die Hochachse der Entity (yaw), bei frei drehenden und rollenden Körpern davor ihre Lage spin.
! Ein frei drehender Körper dreht damit um seine Formmitte (Massenmittelpunkt), und der Ort der Entity kreist um sie.
! Damit ein ruhender Körper nicht durch Hin- und Zurückrechnen in den letzten Stellen wandert, merkt sich jeder Platz
! die Mitte samt Ort, Hochachse, Größe und Lage, aus denen sie stammt; stehen die bitgleich wieder da, gilt sie weiter.
submodule (bodies) bodies_offsets
    implicit none
contains

    ! Setzt den Versatz der Form des Platzes slot (Raum der Entity, vor ihrer Größe). Für Netzkörper und Plätze ohne
    ! Körper ohne Wirkung (Netze liegen fest in der Welt); 0 0 0 nimmt den Platz aus der Liste. Weckt den Körper.
    module subroutine set_offset(self, slot, offset)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: offset(3)

        integer :: listed
        logical :: zero

        if (slot < 1 .or. slot > size(self%kind)) return
        zero = all(offset == 0.0_c_float)
        if (.not. zero) then
            if (self%kind(slot) == BODY_NONE .or. self%shape(slot) == SHAPE_MESH) return
            if (.not. all(abs(offset) <= huge(1.0_c_float))) return
        end if
        if (all(self%offset(:, slot) == 0.0_c_float) .and. .not. zero) then
            self%offset_count = self%offset_count + 1
            self%offset_slots(self%offset_count) = slot
        else if (zero .and. any(self%offset(:, slot) /= 0.0_c_float)) then
            ! Herausnehmen unter Wahrung der Folge der übrigen.
            do listed = 1, self%offset_count
                if (self%offset_slots(listed) /= slot) cycle
                self%offset_slots(listed:self%offset_count - 1) = self%offset_slots(listed + 1:self%offset_count)
                self%offset_count = self%offset_count - 1
                exit
            end do
        end if
        self%offset(:, slot) = merge([0.0_c_float, 0.0_c_float, 0.0_c_float], offset, zero)
        self%shifted(slot) = .not. zero
        self%offset_kept(slot) = .false.
        if (self%kind(slot) /= BODY_NONE) self%wake(slot) = .true.
        self%ray_cached_size = -1
    end subroutine set_offset

    ! Der Versatz des Platzes slot in der Welt (ohne den Ort): R · (scale · offset), yaw ist die Hochachse der Entity.
    pure module function offset_in_world(self, slot, yaw, scale) result(shift)
        class(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: yaw, scale
        real(c_float) :: shift(3)

        real(c_float) :: v(3), turned(3), c, s

        v = scale * self%offset(:, slot)
        c = cos(yaw)
        s = sin(yaw)
        turned = [c * v(1) + s * v(3), v(2), -s * v(1) + c * v(3)]
        if (spun(self, slot)) then
            shift = matmul(rotation_matrix(self%spin(:, slot)), turned)
        else
            shift = turned
        end if
    end function offset_in_world

    ! Die Mitte der Form des Platzes slot, wenn seine Entity bei place steht, mit Hochachse yaw und Größe scale.
    ! Ohne Versatz place selbst; steht die Entity bitgleich wie beim letzten Merken, die gemerkte Mitte.
    pure module function center_of(self, slot, place, yaw, scale) result(center)
        class(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: place(3), yaw, scale
        real(c_float) :: center(3)

        center = place
        if (slot < 1 .or. slot > size(self%kind)) return
        if (all(self%offset(:, slot) == 0.0_c_float)) return
        if (kept_here(self, slot, place, yaw, scale)) then
            center = self%offset_center(:, slot)
        else
            center = place + self%offset_in_world(slot, yaw, scale)
        end if
    end function center_of

    ! Ob die Lage spin den Versatz dreht: bei frei drehenden und rollenden Körpern (so zeichnet das Bild sie).
    pure function spun(self, slot) result(turning)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        logical :: turning

        turning = self%rolls(slot) .or. rigid(self, slot)
    end function spun

    ! Ob die gemerkte Mitte des Platzes für diese Lage der Entity gilt (alles bitgleich, auch ob spin zählt: Masse,
    ! Spielfigur oder Rollen können sich seit dem Merken geändert haben).
    pure function kept_here(self, slot, place, yaw, scale) result(same)
        class(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: place(3), yaw, scale
        logical :: same

        same = .false.
        if (.not. self%offset_kept(slot)) return
        same = all(self%offset_origin(1:3, slot) == place) .and. self%offset_origin(4, slot) == yaw &
               .and. self%offset_origin(5, slot) == scale .and. all(self%offset_spin(:, slot) == self%spin(:, slot)) &
               .and. (self%offset_spun(slot) .eqv. spun(self, slot))
    end function kept_here

    ! Vor einem Schritt: Nur die versetzten Plätze (Liste offset_slots) bekommen für die Dauer des Schritts ihre Mitte
    ! in die Ortsfelder; Mitte und Ort der Entity merkt sich remember getrennt. Alle anderen Plätze bleiben unberührt,
    ! der Aufwand hängt nur an der Zahl der versetzten.
    module subroutine enter_centers(self, px, py, pz, yaw, scale)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: yaw(:), scale(:)

        integer :: listed, slot
        real(c_float) :: place(3), center(3)

        do listed = 1, self%offset_count
            slot = self%offset_slots(listed)
            if (slot > size(px)) cycle
            place = [px(slot), py(slot), pz(slot)]
            center = self%center_of(slot, place, yaw(slot), scale(slot))
            call remember(self, slot, place, yaw(slot), scale(slot), center)
            px(slot) = center(1)
            py(slot) = center(2)
            pz(slot) = center(3)
        end do
    end subroutine enter_centers

    ! Nach einem Schritt: die versetzten Plätze von der Mitte zurück auf den Ort der Entity. Haben sich Mitte und Lage
    ! nicht geändert, gilt der gemerkte Ort (kein Rundungsrest); sonst Mitte − R · (Größe · Versatz) mit der neuen
    ! Lage, und das wird gemerkt.
    module subroutine leave_centers(self, px, py, pz, yaw, scale)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: yaw(:), scale(:)

        integer :: listed, slot
        real(c_float) :: center(3), place(3)

        do listed = 1, self%offset_count
            slot = self%offset_slots(listed)
            if (slot > size(px)) cycle
            center = [px(slot), py(slot), pz(slot)]
            if (self%offset_kept(slot) .and. all(self%offset_center(:, slot) == center) .and. &
                all(self%offset_spin(:, slot) == self%spin(:, slot)) .and. (self%offset_spun(slot) .eqv. spun(self, slot))) then
                place = self%offset_origin(1:3, slot)
            else
                place = center - self%offset_in_world(slot, yaw(slot), scale(slot))
                call remember(self, slot, place, yaw(slot), scale(slot), center)
            end if
            px(slot) = place(1)
            py(slot) = place(2)
            pz(slot) = place(3)
        end do
    end subroutine leave_centers

    subroutine remember(self, slot, place, yaw, scale, center)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: place(3), yaw, scale, center(3)

        self%offset_origin(1:3, slot) = place
        self%offset_origin(4, slot) = yaw
        self%offset_origin(5, slot) = scale
        self%offset_spin(:, slot) = self%spin(:, slot)
        self%offset_spun(slot) = spun(self, slot)
        self%offset_center(:, slot) = center
        self%offset_kept(slot) = .true.
    end subroutine remember

end submodule bodies_offsets
