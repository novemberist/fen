! Translatorische CCD: derselbe Formcast wie die Abfragen (volume_query), seriell nach der Bewegung, nur gegen echte
! statische Körper. Kein eigener Suchindex und keine gekürzte Kandidatenliste; Restzeit wird erneut abgefragt.
submodule (bodies) bodies_ccd
    use :: bodies_queries, only: volume_query, query_result, QUERY_CAST_MODE
    use :: query_geometry, only: QUERY_EPSILON
    implicit none
    ! Höchstens acht Aufpralle je Körper und Teilschritt; der übrige Weg wird sicher verworfen und gemeldet.
    integer, parameter :: MAX_CCD_HITS = 8
    real(real64), parameter :: CCD_SKIN = 2.0e-6_real64
contains
    module subroutine advance_ccd(self, px, py, pz, scale, alive, h)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: h
        type(query_result) :: hits(1)
        real(real64) :: place(3), pace(3), axis(3), a(3), b(3), delta(3), remaining, radius
        real(real64) :: normal_speed, restitution, tangent(3), tangent_speed, impulse, grip, fraction
        real(c_float) :: later(3)
        integer :: k, slot, round, count, total, error, work(3), other, j, emitted(MAX_CCD_HITS), emitted_count
        logical :: exhausted

        if (allocated(self%impacts)) call self%impacts%begin_contacts()
        do k = 1, self%active_count
            slot = self%active_list(k)
            if (.not. self%ccd(slot)) cycle
            ! Körper mit Posezielen stellt place_posed; CCD prüft sie nicht (kein Tempo, das ihn bewegt).
            if (self%posed_count > 0) then
                if (self%posed(slot)) cycle
            end if
            place = real(self%ccd_origin(:,slot),real64)
            pace = real(self%ccd_pace(:,slot),real64)
            later = [self%velocity_x(slot),self%velocity_y(slot),self%velocity_z(slot)] - self%ccd_pace(:,slot)
            remaining = real(h,real64)
            emitted_count = 0
            exhausted = .false.
            ! Rotierende Kapseln, Quader und Controller liegen außerhalb dieser ersten Stufe.
            ! Ein nachträglicher Formwechsel darf die eingeschaltete Zusicherung nicht still umgehen.
            if ((self%shape(slot) /= SHAPE_SPHERE .and. self%shape(slot) /= SHAPE_CAPSULE) &
                .or. self%character(slot) .or. self%inverse_mass(slot) <= 0) then
                exhausted = .true.
            else if (self%shape(slot) == SHAPE_CAPSULE .and. self%turns(slot)) then
                if (any(self%angular(:,slot) /= 0.0_c_float)) exhausted = .true.
            end if
            if (.not. exhausted) then
                radius = real(self%half(1,slot),real64)*real(scale(slot),real64)
                axis = 0
                if (self%shape(slot) == SHAPE_CAPSULE) then
                    axis(2) = real(self%half(2,slot),real64)*real(scale(slot),real64)
                    if (self%turns(slot)) axis = matmul(real(rotation_matrix(self%spin(:,slot)),real64),axis)
                end if
                do round = 1, MAX_CCD_HITS + 1
                    delta = pace*remaining
                    if (norm2(delta) <= QUERY_EPSILON) exit
                    a = place-axis; b = place+axis
                    call volume_query(self,px,py,pz,scale,alive,self%ccd_handles(:size(alive)),self%yaw(:size(alive)), &
                        QUERY_CAST_MODE,a,b,radius,delta,0.0_real64,self%filters(slot), &
                        int(self%ccd_handles(slot)),.true.,hits,count,total,error,work,slot)
                    if (self%diagnostics%enabled) self%diagnostics%ccd_casts = self%diagnostics%ccd_casts + 1_int64
                    if (error /= 0) then
                        exhausted = .true.; exit
                    end if
                    if (count == 0) then
                        place = place + delta
                        exit
                    end if
                    ! Start innen: Status und Tiefe des Casts bleiben eindeutig. Kein weiterer Weg;
                    ! die vorhandene diskrete Entflechtung darf danach den Anfangszustand behandeln.
                    if (hits(1)%status == 2) then
                        pace = 0; later = 0
                        if (self%diagnostics%enabled) self%diagnostics%ccd_stops = self%diagnostics%ccd_stops + 1_int64
                        exit
                    end if
                    if (round > MAX_CCD_HITS) then
                        exhausted = .true.; exit
                    end if
                    other = 0
                    do j = 1, size(alive)
                        if (self%ccd_handles(j) == hits(1)%entity) then
                            other = j; exit
                        end if
                    end do
                    if (other == 0) then
                        exhausted = .true.; exit
                    end if
                    normal_speed = dot_product(pace,hits(1)%normal)
                    if (allocated(self%impacts)) then
                        ! Je Paar und Teilschritt höchstens eine Aufprallmeldung, auch bei mehreren Netzflächen.
                        if (.not. any(emitted(:emitted_count) == other)) then
                            emitted_count = emitted_count + 1; emitted(emitted_count) = other
                            self%impacts%sample%speed = real(max(0.0_real64,-normal_speed),c_float)
                            self%impacts%sample%point = real(hits(1)%point,c_float)
                            self%impacts%sample%normal = real(hits(1)%normal,c_float)
                            self%impacts%sample%part = hits(1)%triangle
                            call self%impacts%accept(slot,other,hits(1)%surface,.false.)
                        end if
                    end if
                    if (self%diagnostics%enabled) self%diagnostics%ccd_hits = self%diagnostics%ccd_hits + 1_int64
                    ! Rückzug auf dem bereits geprüften Weg, kein ungeprüfter Normalenversatz in eine zweite Wand.
                    fraction = max(0.0_real64,hits(1)%fraction-CCD_SKIN/norm2(delta))
                    place = place + delta*fraction
                    remaining = remaining*(1.0_real64-hits(1)%fraction)
                    if (normal_speed < 0) then
                        restitution = real(max(self%bounce(slot),self%bounce(other)),real64)
                        if (-normal_speed < real(self%bounce_threshold,real64)) restitution = 0
                        impulse = -(1.0_real64+restitution)*normal_speed
                        pace = pace + impulse*hits(1)%normal
                        tangent = pace-dot_product(pace,hits(1)%normal)*hits(1)%normal
                        tangent_speed = norm2(tangent)
                        grip = combined_friction_wide(self,slot,other)*impulse
                        if (tangent_speed > 0) pace = pace-tangent*min(1.0_real64,grip/tangent_speed)
                    end if
                end do
            end if
            if (exhausted) then
                pace = 0; later = 0
                call self%diagnostics%overflow(LIMIT_CCD)
                if (self%diagnostics%enabled) self%diagnostics%ccd_stops = self%diagnostics%ccd_stops + 1_int64
                call limit_miss('CCD-Restweg',1,MAX_CCD_HITS)
            end if
            px(slot) = real(place(1),c_float); py(slot) = real(place(2),c_float); pz(slot) = real(place(3),c_float)
            self%velocity_x(slot) = real(pace(1),c_float)+later(1)
            self%velocity_y(slot) = real(pace(2),c_float)+later(2)
            self%velocity_z(slot) = real(pace(3),c_float)+later(3)
            self%work_x(k) = px(slot); self%work_y(k) = py(slot); self%work_z(k) = pz(slot)
        end do
    end subroutine advance_ccd
end submodule bodies_ccd
