! Körperwelt, zweiter Teil: Berührungen auflösen (Trennen, Stoß, Reibung, Spielfiguren auf Schrägen und Stufen),
! der Strahl nach unten für Stufen und Boden und der Strahl für Skripte. Teil von bodies, nur der Übersicht wegen
! in einer eigenen Datei.
submodule (bodies) bodies_contacts
    use :: runtime_limits, only: limit_miss
    implicit none
    ! CCD prüft den ganzen Restweg. Eine Nahkontaktbremse darf deshalb nicht schon vor dem nächsten TOI anhalten; 0,1 mm
    ! deckt Rückzug und Rechenrundung ab.
    real(c_float), parameter :: CCD_CONTACT_GAP = 1.0e-4_c_float

    ! Trägerwahl gegen ein geführtes Netz in find_carriers (resolve_mesh mit probe): die höchste Auflage und ihr Arm
    ! (Punkt minus Ort des Netzes, in der Welt).
    ! edges: die Figur gilt als vom Netz getragen (Kanten bis 2 SLOP wie in resolve_mesh, carried).
    type :: carrier_probe
        real(c_float) :: level = -huge(0.0_c_float)
        real(c_float) :: arm(3) = 0.0_c_float
        logical :: edges = .false.
    end type carrier_probe

contains

    ! Löst die Berührung des Kandidatenpaars mit der Nummer candidate auf, wenn es eine gibt. Gegen ein Netz können
    ! es mehrere sein, eine je Dreieck in Reichweite. record: das Paar als Berührung vermerken.
    ! prepare: der Durchgang vor allen anderen, in dem Paare mit frei drehenden Körpern nur ihre Berührung
    ! bestimmen und den Druck des vorigen Teilschritts aufbringen. Das muss für alle Paare geschehen sein, bevor
    ! eines auflöst: Sonst sähe das erste einen Körper, dem der Boden noch fehlt, und nähme den Druck zurück.
    module subroutine resolve(self, px, py, pz, scale, candidate, record, prepare)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: candidate
        logical, intent(in) :: record, prepare

        real(c_float) :: normal(3), depth, contact(3)
        real(c_float) :: spot_a(3), spot_b(3), half_a(3), half_b(3), angle
        integer :: a, b, i
        logical :: touching

        ! a ist immer beweglich. Bei zwei beweglichen ist a der mit dem kleineren Platz, und das Ergebnis darf nicht
        ! daran hängen, welcher das ist: Was apply_contact und apply_rigid nur für den ersten tun (Spielfigur auf
        ! begehbarem Boden, Träger), tun sie für den zweiten ebenso oder das Paar wird unten gedreht.
        a = self%candidate_a(candidate)
        b = self%candidate_b(candidate)
        if (.not. movable(self, a)) then
            a = self%candidate_b(candidate)
            b = self%candidate_a(candidate)
        end if
        ! Ein geführtes Netz (beweglich, ohne Masse) ist immer der zweite: Gerechnet wird gegen seine Dreiecke wie
        ! gegen ein unbewegliches Netz, nur mit seinem Tempo. Gegen Schlafendes, Festes und anderes ohne Masse gibt
        ! es nichts aufzulösen. Ohne geführte Netze ist a nie ein Netz.
        if (self%shape(a) == SHAPE_MESH) then
            if (.not. movable(self, b) .or. self%shape(b) == SHAPE_MESH .or. self%inverse_mass(b) <= 0.0_c_float) return
            i = a
            a = b
            b = i
        end if

        if (self%filters_active) then
            if (.not. self%filters(a)%solver_enabled .or. .not. self%filters(b)%solver_enabled) return
            if (.not. filters_match(self%filters(a), self%filters(b))) return
        end if

        ! Glieder einer Gruppe stoßen nicht aneinander; für sie entfällt auch die Suche unter den Gelenken.
        if (self%clique(a) /= 0 .and. self%clique(a) == self%clique(b)) return
        ! Was ein Gelenk verbindet, stößt nicht aneinander (eine Tür nicht an ihren Rahmen).
        if (self%jointed(a) .and. self%jointed(b)) then
            if (connected(self, a, b)) return
        end if

        ! Körper mit Posezielen haben keine Masse. Gegen eine Spielfigur gilt ihre volle Lage, aufgelöst wie gegen
        ! einen geführten Körper (sie trägt die Figur, ohne von ihr bewegt zu werden); gegen andere ohne Masse, gegen
        ! Festes und Schlafendes gibt es nichts aufzulösen.
        if (self%posed_count > 0) then
            if (self%posed(a) .or. self%posed(b)) then
                if (self%character(a) .or. self%character(b)) then
                    if (.not. prepare) call resolve_posed_figure(self, px, py, pz, scale, a, b, candidate, record)
                    return
                end if
                if (self%inverse_mass(a) <= 0.0_c_float) then
                    if (.not. movable(self, b) .or. self%inverse_mass(b) <= 0.0_c_float) return
                end if
            end if
        end if

        if (self%turns(a) .or. self%turns(b)) then
            if (rigid(self, a) .or. rigid(self, b)) then
                call resolve_rigid(self, px, py, pz, scale, a, b, candidate, record, prepare)
                return
            end if
        end if
        if (prepare) return

        ! Eine Spielfigur gegenüber einem geführten Körper (beweglich, ohne Masse) ist immer der erste des Paars:
        ! apply_contact stellt nur den ersten wie auf festen Boden und merkt nur für ihn den Träger. Sonst trüge eine
        ! Plattform nur Figuren mit kleinerem Platz; eine mit größerem stünde auf ihr, führe zur Seite nicht mit und
        ! übernähme beim Heben ihr Tempo (sie hüpfte, wenn ein Aufzug anhielte). Geändert wird in dem Paar nur die
        ! Figur, der geführte Körper hat kein Gewicht. Für Berührungen, die kein begehbarer Boden sind (ein Türblatt
        ! schiebt die Figur), ergibt die gedrehte Rechnung dieselben Zahlen wie ungedreht.
        if (self%character(b) .and. .not. self%character(a)) then
            if (self%inverse_mass(a) <= 0.0_c_float .and. movable(self, b)) then
                a = self%candidate_b(candidate)
                b = self%candidate_a(candidate)
            end if
        end if

        if (self%shape(b) /= SHAPE_MESH) then
            if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%counters(DIAG_FORMS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_FORMS) + 1_int64
            ! Steht einer der beiden gedreht (ein Quader, der stillsteht oder geführt wird), wird im Raum dieses Quaders
            ! geprüft: Dort liegt er an den Achsen, und Kugeln und aufrechte Kapseln bleiben, was sie sind. Ein
            ! Quader als Gegenüber zählt dort mit seiner achsenparallelen Hülle, also etwas zu groß.
            spot_a = [px(a), py(a), pz(a)]
            spot_b = [px(b), py(b), pz(b)]
            half_a = self%half(:, a) * scale(a)
            half_b = self%half(:, b) * scale(b)
            angle = turned(self, b)
            if (abs(angle) > 1.0e-4_c_float) then
                if (self%shape(a) == SHAPE_BOX) half_a = hull(half_a, angle)
                call collide(self%shape(a), spot_b + to_local(spot_a - spot_b, angle), half_a, &
                             self%shape(b), spot_b, half_b, touching, normal, depth, contact)
                normal = to_world(normal, angle)
                if (self%diagnostics%enabled .or. (self%collect_carriers .and. self%character(a))) &
                    contact = spot_b + to_world(contact - spot_b, angle)
            else if (abs(turned(self, a)) > 1.0e-4_c_float) then
                angle = turned(self, a)
                if (self%shape(b) == SHAPE_BOX) half_b = hull(half_b, angle)
                call collide(self%shape(a), spot_a, half_a, &
                             self%shape(b), spot_a + to_local(spot_b - spot_a, angle), half_b, touching, normal, depth, contact)
                normal = to_world(normal, angle)
                if (self%diagnostics%enabled) contact = spot_a + to_world(contact - spot_a, angle)
            else
                call collide(self%shape(a), spot_a, half_a, self%shape(b), spot_b, half_b, touching, normal, depth, contact)
            end if
            if (touching) call apply_contact(self, px, py, pz, scale, a, b, normal, depth, record, candidate, point=contact)
            return
        end if

        call resolve_mesh(self, px, py, pz, scale, a, b, candidate, record)
    end subroutine resolve

    ! Dieser Durchgang benutzt ausschließlich die vorhandene Geometrie, nie apply_rigid.
    module subroutine observe_impacts(self, px, py, pz, scale, candidates)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: candidates

        integer :: candidate, a, b, swap

        if (self%ccd_count == 0) call self%impacts%begin_contacts()
        do candidate = 1, candidates
            a = self%candidate_a(candidate)
            b = self%candidate_b(candidate)
            if (.not. movable(self, a)) then
                a = self%candidate_b(candidate)
                b = self%candidate_a(candidate)
            end if
            ! Ein geführtes Netz ist der zweite wie in resolve.
            if (self%shape(a) == SHAPE_MESH) then
                if (.not. movable(self, b) .or. self%shape(b) == SHAPE_MESH .or. self%inverse_mass(b) <= 0.0_c_float) cycle
                swap = a
                a = b
                b = swap
            end if
            if (self%impacts%minimum(a) < 0.0_c_float .and. self%impacts%minimum(b) < 0.0_c_float) cycle
            if (.not. rigid(self, a) .and. .not. rigid(self, b)) cycle
            if (self%clique(a) /= 0 .and. self%clique(a) == self%clique(b)) cycle
            if (self%jointed(a) .and. self%jointed(b)) then
                if (connected(self, a, b)) cycle
            end if
            self%impacts%sample%speed = -1.0_c_float
            self%impacts%sample_contact = .false.
            call observe_rigid(self, px, py, pz, scale, a, b)
            if (.not. self%impacts%sample_contact) cycle
            if (self%turns(a)) call self%impacts%accept(a, b, self%surface(b), .false.)
            if (self%turns(b)) call self%impacts%accept(b, a, self%surface(a), .true.)
        end do
        call self%impacts%end_contacts(self%asleep)
    end subroutine observe_impacts

    subroutine sample_impact(self, px, py, pz, a, b, count, points, normal, depths, part)
        type(body_world), intent(inout) :: self
        real(c_float), intent(in) :: px(:), py(:), pz(:)
        integer, intent(in) :: a, b, count, part
        real(c_float), intent(in) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)

        real(c_float) :: center_a(3), center_b(3), va(3), vb(3), wa(3), wb(3), relative(3), speed
        integer :: i

        if (self%ccd(a) .and. self%kind(b) == BODY_STATIC) then
            if (maxval(depths(:count)) < -CCD_CONTACT_GAP) return
        end if
        self%impacts%sample_contact = .true.
        center_a = [px(a), py(a), pz(a)]
        center_b = [px(b), py(b), pz(b)]
        va = [self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)]
        vb = 0.0_c_float
        wa = 0.0_c_float
        wb = 0.0_c_float
        if (rigid(self, a)) wa = self%angular(:, a)
        if (movable(self, b)) then
            vb = [self%velocity_x(b), self%velocity_y(b), self%velocity_z(b)]
            if (rigid(self, b)) wb = self%angular(:, b)
        end if
        do i = 1, count
            relative = vb + cross_product(wb, points(:, i) - center_b) - va - cross_product(wa, points(:, i) - center_a)
            speed = max(0.0_c_float, -dot_product(relative, normal))
            ! Ein spekulativer Kontakt meldet erst, wenn die Annäherung seinen Abstand in diesem
            ! Teilschritt schließt; sonst bremste der Löser bereits vor dem gemessenen Aufschlag.
            if (depths(i) + speed * self%step_h < 0.0_c_float) cycle
            if (speed <= self%impacts%sample%speed) cycle
            self%impacts%sample%speed = speed
            self%impacts%sample%point = points(:, i)
            self%impacts%sample%normal = -normal
            self%impacts%sample%part = part
        end do
    end subroutine sample_impact

    ! Eigener Geometrieweg für die freiwillige Beobachtung: resolve_rigid bleibt davon unberührt, damit auch die
    ! Optimierung seiner Rechnung ohne Einschaltung dieselbe bleibt.
    subroutine observe_rigid(self, px, py, pz, scale, a, b)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a, b

        real(c_float) :: points(3, MAX_POINTS), depths(MAX_POINTS), normal(3), depth, contact(3)
        real(c_float) :: spot_a(3), spot_b(3), half_a(3), half_b(3), reach(3)
        real(c_float) :: along_a(3), along_b(3)
        integer :: count, near(MAX_NEAR_TRIANGLES), found, pass, i
        logical :: touching, interior

        half_a = self%half(:, a) * scale(a)
        half_b = self%half(:, b) * scale(b)
        along_a = capsule_axis(self, a)
        along_b = capsule_axis(self, b)
        if (self%shape(b) == SHAPE_MESH) then
            associate (net => self%meshes(self%mesh_index(b)))
                reach = bounds_of(self, a, scale(a)) + MARGIN
                spot_a = [px(a), py(a), pz(a)]
                call net%triangles_in_box(spot_a - reach, spot_a + reach, near, found)
                ! Kugeln und Kapseln wie in resolve: erst das Innere der Flächen, dann Kanten, in denen sie noch
                ! stecken.
                do pass = 1, merge(1, 2, self%shape(a) == SHAPE_BOX)
                    do i = 1, found
                        spot_a = [px(a), py(a), pz(a)]
                        if (self%shape(a) == SHAPE_BOX) then
                            call box_triangle(spot_a, orientation(self, a), half_a, net%corner(:, :, near(i)), &
                                              net%normal(:, near(i)), MARGIN, count, points, normal, depths)
                        else if (self%shape(a) == SHAPE_CAPSULE) then
                            call capsule_triangle(spot_a, along_a, half_a(2), half_a(1), net%corner(:, :, near(i)), &
                                                  net%normal(:, near(i)), MARGIN, count, points, normal, depths, interior)
                            if (count == 0 .or. (interior .neqv. (pass == 1))) cycle
                            if (pass == 2 .and. depths(1) <= 2.0_c_float * SLOP) cycle
                        else
                            call triangle_contact(self%shape(a), spot_a, half_a, net%corner(:, :, near(i)), &
                                                  net%normal(:, near(i)), touching, normal, depth, contact, interior)
                            count = 0
                            if (.not. touching .or. (interior .neqv. (pass == 1))) cycle
                            if (pass == 2 .and. depth <= 2.0_c_float * SLOP) cycle
                            count = 1
                            depths(1) = depth
                            points(:, 1) = spot_a + normal * (half_a(1) - 0.5_c_float * depth)
                        end if
                        if (count > 0) call sample_impact(self, px, py, pz, a, b, count, points, normal, depths, near(i))
                    end do
                end do
            end associate
            return
        end if

        spot_a = [px(a), py(a), pz(a)]
        spot_b = [px(b), py(b), pz(b)]
        count = 0
        if (self%shape(a) == SHAPE_BOX .and. self%shape(b) == SHAPE_BOX) then
            call box_box(spot_a, orientation(self, a), half_a, spot_b, orientation(self, b), half_b, MARGIN, count, points, &
                         normal, depths)
        else if (self%shape(a) == SHAPE_CAPSULE .and. self%shape(b) == SHAPE_CAPSULE) then
            call capsule_capsule(spot_a, along_a, half_a(2), half_a(1), spot_b, along_b, half_b(2), half_b(1), MARGIN, count, &
                                 points, normal, depths)
        else if (self%shape(a) == SHAPE_CAPSULE .and. self%shape(b) == SHAPE_BOX) then
            call capsule_box(spot_a, along_a, half_a(2), half_a(1), spot_b, orientation(self, b), half_b, MARGIN, count, &
                             points, normal, depths)
        else if (self%shape(a) == SHAPE_BOX .and. self%shape(b) == SHAPE_CAPSULE) then
            call capsule_box(spot_b, along_b, half_b(2), half_b(1), spot_a, orientation(self, a), half_a, MARGIN, count, &
                             points, normal, depths)
            normal = -normal
        else if (self%shape(a) == SHAPE_CAPSULE) then
            call capsule_sphere(spot_a, along_a, half_a(2), half_a(1), spot_b, half_b(1), MARGIN, touching, points(:, 1), &
                                normal, depths(1))
            if (touching) count = 1
        else if (self%shape(b) == SHAPE_CAPSULE) then
            call capsule_sphere(spot_b, along_b, half_b(2), half_b(1), spot_a, half_a(1), MARGIN, touching, points(:, 1), &
                                normal, depths(1))
            normal = -normal
            if (touching) count = 1
        else if (self%shape(a) == SHAPE_BOX) then
            call box_sphere(spot_a, orientation(self, a), half_a, spot_b, half_b(1), MARGIN, touching, points(:, 1), normal, &
                            depths(1))
            if (touching) count = 1
        else if (self%shape(b) == SHAPE_BOX) then
            call box_sphere(spot_b, orientation(self, b), half_b, spot_a, half_a(1), MARGIN, touching, points(:, 1), normal, &
                            depths(1))
            normal = -normal
            if (touching) count = 1
        else
            call collide(self%shape(a), spot_a, half_a, self%shape(b), spot_b, half_b, touching, normal, depth, contact)
            if (touching) then
                count = 1
                depths(1) = depth
                ! Der Punkt auf der Kugel, die frei dreht (bei zweien die erste).
                if (rigid(self, a)) then
                    points(:, 1) = spot_a + normal * (half_a(1) - 0.5_c_float * depth)
                else
                    points(:, 1) = spot_b - normal * (half_b(1) - 0.5_c_float * depth)
                end if
            end if
        end if
        if (count > 0) call sample_impact(self, px, py, pz, a, b, count, points, normal, depths, 0)
    end subroutine observe_rigid

    ! Berührungen des Körpers a mit den Dreiecken des Netzes b, für resolve und (mit probe) für find_carriers: dieselben
    ! zwei Durchgänge, erst das Innere der Flächen, dann Kanten und Ecken über 2 SLOP (für eine Figur, die das Netz
    ! schon trägt, ohne begehbare Fläche die höchste begehbare Kante auch darunter, siehe carried). Ohne probe löst
    ! apply_contact jede Berührung auf. Mit probe (find_carriers nach dem Laden; px, py, pz sind dann Kopien) ändert
    ! sich nichts an der Welt: probe_contact wertet nur die Trägerwahl von apply_contact aus (begehbar für die Figur,
    ! Höhe und Arm wie note_carrier) und hebt die Kopie der Figur, wie apply_contact sie höbe, damit der zweite
    ! Durchgang dieselben Tiefen sieht. Gegen Nichtbegehbares hebt oder schiebt probe nicht (apply_contact trennte dort
    ! auch waagerecht); Schwellen und Folge sind dieselben wie in resolve.
    subroutine resolve_mesh(self, px, py, pz, scale, a, b, candidate, record, probe)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a, b, candidate
        logical, intent(in) :: record
        type(carrier_probe), intent(inout), optional :: probe

        real(c_float) :: normal(3), depth, contact(3), reach(3), center(3), half_a(3), level, best_level
        integer :: near(MAX_NEAR_TRIANGLES), count, pass, i, best
        logical :: touching, interior, truncated, carried, footed_here

        ! Trug das geführte Netz die Figur im Teilschritt davor (carrier_base) und steht sie in diesem Paar noch auf
        ! keiner begehbaren Berührung, steht sie auf Kanten, einer Naht oder einem Grat: Dann gilt die begehbare Kante
        ! mit der höchsten Auflage auch bis 2 SLOP Tiefe wie eine Fläche (aufgelöst erst nach dem zweiten Durchgang,
        ! damit nicht die erste in der Folge des Baums gilt, etwa eine Kante der Seitenwand mit Luftspalt vor der
        ! tragenden). Sonst löste resolve sie erst über 2 SLOP auf, danach stünde die Figur bei SLOP: Sie wäre nur in
        ! jedem zweiten Teilschritt grounded und getragen (in einem sinkenden Aufzug bliebe sie zurück), und
        ! find_carriers fände sie nach dem Laden nicht. Das erste Aufsetzen auf eine Kante, eine Figur auf einem anderen
        ! Träger daneben, feste Netze (dort hält stay_on_ground die Figur am Boden), der Figurweg (movable) und andere
        ! Körper bleiben bei 2 SLOP. find_carriers kennt den Träger nicht und fragt erst ohne, dann mit dieser Regel
        ! (probe%edges).
        if (present(probe)) then
            carried = probe%edges
        else
            carried = self%character(a) .and. self%carrier_base(a) == b
            if (carried) carried = movable(self, b)
        end if
        footed_here = .false.
        best = 0
        best_level = -huge(0.0_c_float)
        associate (net => self%meshes(self%mesh_index(b)))
            reach = extent_of(self, a, scale(a)) + MARGIN
            center = [px(a), py(a), pz(a)]
            call net%triangles_in_box(center - reach, center + reach, near, count, truncated)
            if (.not. present(probe)) self%triangle_overflow(candidate) = self%triangle_overflow(candidate) .or. truncated
            ! limit_miss schützt sich selbst (OpenMP-critical) und läuft nur bei tatsächlicher Kürzung.
            if (truncated) call limit_miss("Nahe Netzdreiecke", 1, MAX_NEAR_TRIANGLES)
            if (self%diagnostics%enabled .and. .not. present(probe)) then
                if (count == MAX_NEAR_TRIANGLES) self%diagnostics%pairs(candidate)%full_triangles = &
                    self%diagnostics%pairs(candidate)%full_triangles + 1_int64
            end if
            ! Erst die Berührungen mit dem Inneren von Flächen, dann die mit Kanten und Ecken: Liegt der Körper
            ! auf einer Fläche auf, melden deren Nachbarn sonst an jeder Naht eine schräge Kante, an der er hängen
            ! bliebe. Kanten zählen deshalb nur, wenn der Körper danach noch wirklich in ihnen steckt.
            do pass = 1, 2
                do i = 1, count
                    if (self%diagnostics%enabled .and. .not. present(probe)) &
                        self%diagnostics%pairs(candidate)%counters(DIAG_TRIANGLES) = &
                        self%diagnostics%pairs(candidate)%counters(DIAG_TRIANGLES) + 1_int64
                    ! Festes Ziel statt eines Argument-Temporärfelds mit Laufzeitgröße (malloc je Dreieck).
                    ! Nicht vorziehen: dieselben Multiplikationen am selben Punkt der Kontaktfolge.
                    half_a = self%half(:, a) * scale(a)
                    call triangle_contact(self%shape(a), [px(a), py(a), pz(a)], half_a, &
                                          net%corner(:, :, near(i)), net%normal(:, near(i)), touching, normal, depth, &
                                          contact, interior)
                    if (.not. touching .or. (interior .neqv. (pass == 1))) cycle
                    if (pass == 2 .and. depth <= 2.0_c_float * SLOP) then
                        if (.not. carried .or. footed_here) cycle
                        if (-normal(2) < walk_limit(self, a, b)) cycle
                        level = py(a) + (depth - SLOP) / max(-normal(2), 0.2_c_float)
                        if (level > best_level) then
                            best_level = level
                            best = i
                        end if
                        cycle
                    end if
                    if (carried) then
                        if (-normal(2) >= walk_limit(self, a, b)) footed_here = .true.
                    end if
                    if (present(probe)) then
                        call probe_contact(self, a, b, probe, normal, depth, contact - [px(b), py(b), pz(b)], py(a))
                        cycle
                    end if
                    call apply_contact(self, px, py, pz, scale, a, b, normal, depth, record, candidate, near(i), contact)
                end do
            end do
            ! Die gemerkte Kante, wenn keine tiefere (über 2 SLOP) die Figur getragen hat; neu geprüft, weil eine
            ! Wand im zweiten Durchgang sie verschoben haben kann.
            if (best > 0 .and. .not. footed_here) then
                half_a = self%half(:, a) * scale(a)
                call triangle_contact(self%shape(a), [px(a), py(a), pz(a)], half_a, net%corner(:, :, near(best)), &
                                      net%normal(:, near(best)), touching, normal, depth, contact, interior)
                if (touching .and. -normal(2) >= walk_limit(self, a, b)) then
                    if (present(probe)) then
                        call probe_contact(self, a, b, probe, normal, depth, contact - [px(b), py(b), pz(b)], py(a))
                    else
                        call apply_contact(self, px, py, pz, scale, a, b, normal, depth, record, candidate, near(best), &
                                           contact)
                    end if
                end if
            end if
        end associate
    end subroutine resolve_mesh

    ! find_carriers: Wählt apply_contact für die Figur a diese Berührung des Netzes b als Träger (begehbar für die
    ! Figur)? Dann Höhe und Arm wie note_carrier (bei gleicher Höhe die spätere), und height (die Kopie von py(a))
    ! steigt, wie apply_contact die Figur höbe.
    subroutine probe_contact(self, a, b, probe, normal, depth, arm, height)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        type(carrier_probe), intent(inout) :: probe
        real(c_float), intent(in) :: normal(3), depth, arm(3)
        real(c_float), intent(inout) :: height
        real(c_float) :: up, level

        up = -normal(2)
        if (up < walk_limit(self, a, b)) return
        level = height + (depth - SLOP) / max(up, 0.2_c_float)
        if (level >= probe%level) then
            probe%level = level
            probe%arm = arm
        end if
        if (depth > SLOP) height = height + (depth - SLOP) / max(up, 0.2_c_float)
    end subroutine probe_contact


    ! Berührung einer Spielfigur mit einem Körper mit Posezielen (einer von a, b ist die Figur, der andere der
    ! Körper). Die Geometrie nimmt die volle Lage des Körpers (wie resolve_rigid), die Figur steht aufrecht; aufgelöst
    ! wird die tiefste Stelle mit apply_contact, die Figur als erster: So trägt der Körper sie wie ein geführter
    ! (carry; ein drehender nimmt sie mit dem Tempo des Punkts unter ihr mit, step), und er selbst bleibt, wo er ist.
    subroutine resolve_posed_figure(self, px, py, pz, scale, a, b, candidate, record)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a, b, candidate
        logical, intent(in) :: record

        real(c_float) :: normal(3), depth, point(3)
        integer :: f, k
        logical :: touching

        f = merge(a, b, self%character(a))
        k = merge(b, a, self%character(a))
        if (.not. movable(self, f)) return
        call posed_figure_contact(self, px, py, pz, scale, f, k, touching, normal, depth, point)
        if (.not. touching) return
        call apply_contact(self, px, py, pz, scale, f, k, normal, depth, record, candidate, point=point)
    end subroutine resolve_posed_figure

    ! Berührung der Figur f mit dem Körper k in dessen voller Lage (Poseziel): Normale von der Figur zum
    ! Körper, Tiefe und Punkt der tiefsten Auflage. Auch find_carriers nach dem Laden rechnet damit.
    subroutine posed_figure_contact(self, px, py, pz, scale, f, k, touching, normal, depth, point)
        type(body_world), intent(in) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: f, k
        logical, intent(out) :: touching
        real(c_float), intent(out) :: normal(3), depth, point(3)

        real(c_float) :: points(3, MAX_POINTS), depths(MAX_POINTS), contact(3)
        real(c_float) :: spot_f(3), spot_k(3), half_f(3), half_k(3), along_k(3), up(3)
        integer :: count, deepest

        touching = .false.
        normal = 0.0_c_float
        depth = 0.0_c_float
        point = 0.0_c_float
        spot_f = [px(f), py(f), pz(f)]
        spot_k = [px(k), py(k), pz(k)]
        half_f = self%half(:, f) * scale(f)
        half_k = self%half(:, k) * scale(k)
        along_k = capsule_axis(self, k)
        up = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        count = 0
        ! Normale von der Figur zum Körper.
        if (self%shape(f) == SHAPE_CAPSULE) then
            select case (self%shape(k))
            case (SHAPE_BOX)
                call capsule_box(spot_f, up, half_f(2), half_f(1), spot_k, orientation(self, k), half_k, MARGIN, count, &
                                 points, normal, depths)
            case (SHAPE_CAPSULE)
                call capsule_capsule(spot_f, up, half_f(2), half_f(1), spot_k, along_k, half_k(2), half_k(1), MARGIN, &
                                     count, points, normal, depths)
            case default
                call capsule_sphere(spot_f, up, half_f(2), half_f(1), spot_k, half_k(1), MARGIN, touching, points(:, 1), &
                                    normal, depths(1))
                if (touching) count = 1
            end select
        else if (self%shape(f) == SHAPE_BOX) then
            select case (self%shape(k))
            case (SHAPE_BOX)
                call box_box(spot_f, orientation(self, f), half_f, spot_k, orientation(self, k), half_k, MARGIN, count, &
                             points, normal, depths)
            case (SHAPE_CAPSULE)
                call capsule_box(spot_k, along_k, half_k(2), half_k(1), spot_f, orientation(self, f), half_f, MARGIN, &
                                 count, points, normal, depths)
                normal = -normal
            case default
                call box_sphere(spot_f, orientation(self, f), half_f, spot_k, half_k(1), MARGIN, touching, points(:, 1), &
                                normal, depths(1))
                if (touching) count = 1
            end select
        else
            select case (self%shape(k))
            case (SHAPE_BOX)
                call box_sphere(spot_k, orientation(self, k), half_k, spot_f, half_f(1), MARGIN, touching, points(:, 1), &
                                normal, depths(1))
                normal = -normal
                if (touching) count = 1
            case (SHAPE_CAPSULE)
                call capsule_sphere(spot_k, along_k, half_k(2), half_k(1), spot_f, half_f(1), MARGIN, touching, &
                                    points(:, 1), normal, depths(1))
                normal = -normal
                if (touching) count = 1
            case default
                call collide(SHAPE_SPHERE, spot_f, half_f, SHAPE_SPHERE, spot_k, half_k, touching, normal, depth, contact)
                if (touching) then
                    count = 1
                    depths(1) = depth
                    points(:, 1) = contact
                end if
            end select
        end if
        if (count == 0) return
        deepest = maxloc(depths(:count), dim=1)
        touching = .true.
        depth = depths(deepest)
        point = points(:, deepest)
    end subroutine posed_figure_contact

    ! Wie resolve für Paare, an denen ein frei drehender Körper beteiligt ist (auch ein schlafender, der dann als
    ! gedrehtes Hindernis zählt): Die Berührung wird mit der Lage beider Körper bestimmt und liefert bei Quadern
    ! und Kapseln mehrere Auflagepunkte. Eine Kapsel, die nicht frei dreht (eine Spielfigur), zählt dabei mit
    ! senkrechter Strecke.
    subroutine resolve_rigid(self, px, py, pz, scale, a, b, candidate, record, prepare)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a, b, candidate
        logical, intent(in) :: record, prepare

        real(c_float) :: points(3, MAX_POINTS), depths(MAX_POINTS), normal(3), depth, contact(3)
        real(c_float) :: spot_a(3), spot_b(3), half_a(3), half_b(3), reach(3), moved_a(3), moved_b(3)
        real(c_float) :: pushed(MAX_POINTS), rubbed(3, MAX_POINTS), goal(MAX_POINTS), along_a(3), along_b(3)
        integer :: count, near(MAX_NEAR_TRIANGLES), found, pass, i, remembered
        logical :: touching, interior, truncated

        half_a = self%half(:, a) * scale(a)
        half_b = self%half(:, b) * scale(b)
        along_a = capsule_axis(self, a)
        along_b = capsule_axis(self, b)
        ! Gegen Netze und jenseits der Plätze zum Merken wird in jedem Durchgang neu bestimmt und nichts mitgebracht.
        if (prepare .and. (self%shape(b) == SHAPE_MESH .or. candidate > KEPT_CONTACTS)) return
        if (self%shape(b) == SHAPE_MESH .or. candidate > KEPT_CONTACTS) then
            if (self%shape(b) /= SHAPE_MESH) self%cache_overflow(candidate) = .true.
            if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%counters(DIAG_FALLBACKS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_FALLBACKS) + 1_int64
        end if
        if (self%shape(b) == SHAPE_MESH) then
            associate (net => self%meshes(self%mesh_index(b)))
                reach = bounds_of(self, a, scale(a)) + MARGIN
                spot_a = [px(a), py(a), pz(a)]
                call net%triangles_in_box(spot_a - reach, spot_a + reach, near, found, truncated)
                self%triangle_overflow(candidate) = self%triangle_overflow(candidate) .or. truncated
                if (truncated) call limit_miss("Nahe Netzdreiecke", 1, MAX_NEAR_TRIANGLES)
                if (self%diagnostics%enabled) then
                    if (found == MAX_NEAR_TRIANGLES) self%diagnostics%pairs(candidate)%full_triangles = &
                        self%diagnostics%pairs(candidate)%full_triangles + 1_int64
                end if
                ! Kugeln und Kapseln wie in resolve: erst das Innere der Flächen, dann Kanten, in denen sie noch
                ! stecken.
                do pass = 1, merge(1, 2, self%shape(a) == SHAPE_BOX)
                    do i = 1, found
                        if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%counters(DIAG_TRIANGLES) = &
                            self%diagnostics%pairs(candidate)%counters(DIAG_TRIANGLES) + 1_int64
                        spot_a = [px(a), py(a), pz(a)]
                        if (self%shape(a) == SHAPE_BOX) then
                            call box_triangle(spot_a, orientation(self, a), half_a, net%corner(:, :, near(i)), &
                                              net%normal(:, near(i)), MARGIN, count, points, normal, depths)
                        else if (self%shape(a) == SHAPE_CAPSULE) then
                            call capsule_triangle(spot_a, along_a, half_a(2), half_a(1), net%corner(:, :, near(i)), &
                                                  net%normal(:, near(i)), MARGIN, count, points, normal, depths, interior)
                            if (count == 0 .or. (interior .neqv. (pass == 1))) cycle
                            if (pass == 2 .and. depths(1) <= 2.0_c_float * SLOP) cycle
                        else
                            call triangle_contact(self%shape(a), spot_a, half_a, net%corner(:, :, near(i)), &
                                                  net%normal(:, near(i)), touching, normal, depth, contact, interior)
                            count = 0
                            if (.not. touching .or. (interior .neqv. (pass == 1))) cycle
                            if (pass == 2 .and. depth <= 2.0_c_float * SLOP) cycle
                            count = 1
                            depths(1) = depth
                            points(:, 1) = spot_a + normal * (half_a(1) - 0.5_c_float * depth)
                        end if
                        if (count > 0) then
                            pushed = 0.0_c_float
                            call apply_rigid(self, px, py, pz, scale, a, b, count, points, normal, depths, record, &
                                             candidate, .true., .false., pushed, rubbed, goal, near(i))
                        end if
                    end do
                end do
            end associate
            return
        end if

        spot_a = [px(a), py(a), pz(a)]
        spot_b = [px(b), py(b), pz(b)]
        count = 0
        if (prepare .or. candidate > KEPT_CONTACTS) then
            if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%counters(DIAG_FORMS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_FORMS) + 1_int64
        end if
        if (.not. prepare .and. candidate <= KEPT_CONTACTS) then
            ! Ein späterer Durchgang: die Berührung des ersten, um das verschoben, was die Körper seither gerückt sind.
            count = self%kept_count(candidate)
            if (count <= 0) return
            moved_a = spot_a - self%kept_a(:, candidate)
            moved_b = spot_b - self%kept_b(:, candidate)
            normal = self%kept_normal(:, candidate)
            depths = self%kept_depths(:, candidate) + dot_product(moved_a - moved_b, normal)
            do i = 1, count
                points(:, i) = self%kept_points(:, i, candidate) + 0.5_c_float * (moved_a + moved_b)
            end do
        else if (self%shape(a) == SHAPE_BOX .and. self%shape(b) == SHAPE_BOX) then
            call box_box(spot_a, orientation(self, a), half_a, spot_b, orientation(self, b), half_b, MARGIN, count, points, &
                         normal, depths)
        else if (self%shape(a) == SHAPE_CAPSULE .and. self%shape(b) == SHAPE_CAPSULE) then
            call capsule_capsule(spot_a, along_a, half_a(2), half_a(1), spot_b, along_b, half_b(2), half_b(1), MARGIN, count, &
                                 points, normal, depths)
        else if (self%shape(a) == SHAPE_CAPSULE .and. self%shape(b) == SHAPE_BOX) then
            call capsule_box(spot_a, along_a, half_a(2), half_a(1), spot_b, orientation(self, b), half_b, MARGIN, count, &
                             points, normal, depths)
        else if (self%shape(a) == SHAPE_BOX .and. self%shape(b) == SHAPE_CAPSULE) then
            call capsule_box(spot_b, along_b, half_b(2), half_b(1), spot_a, orientation(self, a), half_a, MARGIN, count, &
                             points, normal, depths)
            normal = -normal
        else if (self%shape(a) == SHAPE_CAPSULE) then
            call capsule_sphere(spot_a, along_a, half_a(2), half_a(1), spot_b, half_b(1), MARGIN, touching, points(:, 1), &
                                normal, depths(1))
            if (touching) count = 1
        else if (self%shape(b) == SHAPE_CAPSULE) then
            call capsule_sphere(spot_b, along_b, half_b(2), half_b(1), spot_a, half_a(1), MARGIN, touching, points(:, 1), &
                                normal, depths(1))
            normal = -normal
            if (touching) count = 1
        else if (self%shape(a) == SHAPE_BOX) then
            call box_sphere(spot_a, orientation(self, a), half_a, spot_b, half_b(1), MARGIN, touching, points(:, 1), normal, &
                            depths(1))
            if (touching) count = 1
        else if (self%shape(b) == SHAPE_BOX) then
            call box_sphere(spot_b, orientation(self, b), half_b, spot_a, half_a(1), MARGIN, touching, points(:, 1), normal, &
                            depths(1))
            normal = -normal
            if (touching) count = 1
        else
            call collide(self%shape(a), spot_a, half_a, self%shape(b), spot_b, half_b, touching, normal, depth, contact)
            if (touching) then
                count = 1
                depths(1) = depth
                ! Der Punkt auf der Kugel, die frei dreht (bei zweien die erste).
                if (rigid(self, a)) then
                    points(:, 1) = spot_a + normal * (half_a(1) - 0.5_c_float * depth)
                else
                    points(:, 1) = spot_b - normal * (half_b(1) - 0.5_c_float * depth)
                end if
            end if
        end if
        if (prepare) then
            ! Der Druck vom vorigen Teilschritt ist der Anfang; hat sich die Zahl der Punkte geändert, verteilt er
            ! sich gleichmäßig auf die neuen.
            remembered = -self%kept_count(candidate)
            if (remembered > 0 .and. count > 0) then
                ! Nur, wenn die Berührung noch dieselbe ist: Hat sich ihre Richtung geändert (eine andere Fläche,
                ! eine Kante), stieße der alte Druck in die falsche Richtung.
                if (dot_product(self%kept_normal(:, candidate), merge(normal, -normal, a < b)) < SAME_CONTACT) then
                    if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%counters(DIAG_FALLBACKS) = &
                        self%diagnostics%pairs(candidate)%counters(DIAG_FALLBACKS) + 1_int64
                    self%kept_pushed(:, candidate) = 0.0_c_float
                else if (remembered /= count) then
                    self%kept_pushed(:count, candidate) = sum(self%kept_pushed(:remembered, candidate)) / real(count, c_float)
                end if
            else
                self%kept_pushed(:, candidate) = 0.0_c_float
            end if
            if (count < MAX_POINTS) self%kept_pushed(count + 1:, candidate) = 0.0_c_float
            ! Punkte, die noch Abstand haben, bringen keinen Druck mit.
            do i = 1, count
                if (depths(i) < 0.0_c_float) self%kept_pushed(i, candidate) = 0.0_c_float
            end do
            self%kept_count(candidate) = count
            self%kept_points(:, :, candidate) = points
            self%kept_normal(:, candidate) = normal
            self%kept_depths(:, candidate) = depths
            self%kept_a(:, candidate) = spot_a
            self%kept_b(:, candidate) = spot_b
        end if
        if (count == 0) return
        if (rigid(self, a) .or. (rigid(self, b) .and. movable(self, b))) then
            if (candidate <= KEPT_CONTACTS) then
                call apply_rigid(self, px, py, pz, scale, a, b, count, points, normal, depths, record, candidate, prepare, &
                                 prepare, self%kept_pushed(:, candidate), self%kept_rubbed(:, :, candidate), &
                                 self%kept_goal(:, candidate))
            else
                pushed = 0.0_c_float
                call apply_rigid(self, px, py, pz, scale, a, b, count, points, normal, depths, record, candidate, .true., &
                                 .false., pushed, rubbed, goal)
            end if
        else if (.not. prepare) then
            ! Der frei drehende schläft: für den anderen ein Hindernis wie jedes unbewegliche.
            call apply_contact(self, px, py, pz, scale, a, b, normal, maxval(depths(:count)), record, candidate, point=points(:, 1))
        end if
    end subroutine resolve_rigid

    ! Löst die Berührung zweier Körper auf, von denen mindestens einer frei dreht: a ist beweglich, normal zeigt von
    ! a nach b, points sind die Auflagepunkte mit ihren Tiefen. An jedem Punkt nimmt ein Stoß die Bewegung
    ! aufeinander zu heraus und bremst das Gleiten; weil er neben der Mitte angreift, ändert er auch die Drehung.
    ! Punkte mit Abstand (negative Tiefe) bremsen nur, was sie in diesem Schritt zusammenbrächte: So liegt ein
    ! Quader auf allen vier Ecken, auch wenn zwei davon gerade einen Hauch über dem Boden stehen.
    ! first: der erste Durchgang dieses Paars im Teilschritt. pushed enthält dann den Druck, mit dem die Punkte
    ! beginnen (vom vorigen Teilschritt oder 0); pushed, rubbed und goal gehören dem Paar und laufen über die
    ! Durchgänge des Teilschritts weiter.
    ! prepare: nur das, dann zurück; aufgelöst wird in den Durchgängen danach.
    subroutine apply_rigid(self, px, py, pz, scale, a, b, count, points, normal, depths, record, candidate, first, &
                           prepare, pushed, rubbed, goal, triangle)
        type(body_world), intent(inout) :: self
        integer, intent(in), optional :: triangle
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a, b, count, candidate
        real(c_float), intent(in) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS)
        logical, intent(in) :: record, first, prepare
        real(c_float), intent(inout) :: pushed(MAX_POINTS), rubbed(3, MAX_POINTS), goal(MAX_POINTS)

        real(c_float) :: weight_a, weight_b, total, inertia_a(3, 3), inertia_b(3, 3)
        real(c_float) :: center_a(3), center_b(3), velocity_a(3), velocity_b(3), spin_a(3), spin_b(3)
        real(c_float) :: arm_a(3, MAX_POINTS), arm_b(3, MAX_POINTS), mass(MAX_POINTS), relative(3), approach
        real(c_float) :: restitution, grip, impulse, slide(3), speed, along(3), shift, deepest, across, cap
        real(c_float) :: changed
        integer :: i, round
        logical :: moves_b, spins_a, spins_b

        if (self%ccd(a) .and. self%kind(b) == BODY_STATIC) then
            if (maxval(depths(:count)) < -CCD_CONTACT_GAP) then
                ! Auch der Warmstart darf einen nur nahen CCD-Körper nicht abbremsen.
                ! Die Felder gehören dem Paar; alle Löserdurchgänge sehen anschließend null.
                pushed = 0.0_c_float
                rubbed = 0.0_c_float
                goal = 0.0_c_float
                return
            end if
        end if

        if (self%diagnostics%enabled) then
            self%diagnostics%pairs(candidate)%counters(DIAG_POINTS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_POINTS) + count
            self%diagnostics%pairs(candidate)%count = count
            self%diagnostics%pairs(candidate)%points(:, :count) = points(:, :count)
            self%diagnostics%pairs(candidate)%normal = normal
        end if
        if (record) self%touched(candidate) = .true.
        moves_b = movable(self, b)
        if (-normal(2) >= merge(walk_limit(self, a, b), GROUND_NORMAL, self%character(a))) then
            self%grounded(a) = .true.
            self%ground_part(a) = 0
            self%ground_revision(a) = self%body_revision(b)
            self%ground_body(a) = b
            if (present(triangle)) self%ground_part(a) = self%meshes(self%mesh_index(b))%part_of(triangle)
            self%ground_surface(a) = self%surface(b)
            if (present(triangle)) self%ground_surface(a) = &
                self%meshes(self%mesh_index(b))%surface_of(self%ground_part(a), self%surface(b))
        end if
        if (moves_b .and. footed(self, b, a, normal(2))) then
            self%grounded(b) = .true.
            self%ground_part(b) = 0
            self%ground_revision(b) = self%body_revision(a)
            self%ground_body(b) = a
            self%ground_surface(b) = self%surface(a)
        end if
        if (-normal(2) >= SUPPORT_NORMAL) self%supported(a) = .true.
        if (normal(2) >= SUPPORT_NORMAL .and. moves_b) self%supported(b) = .true.

        weight_a = self%inverse_mass(a)
        weight_b = merge(self%inverse_mass(b), 0.0_c_float, moves_b)
        total = weight_a + weight_b
        if (total <= 0.0_c_float) return
        spins_a = rigid(self, a)
        spins_b = moves_b .and. rigid(self, b)
        inertia_a = 0.0_c_float
        inertia_b = 0.0_c_float
        spin_a = 0.0_c_float
        spin_b = 0.0_c_float
        if (spins_a) then
            inertia_a = world_inertia(self, a, scale(a))
            spin_a = self%angular(:, a)
        end if
        if (spins_b) then
            inertia_b = world_inertia(self, b, scale(b))
            spin_b = self%angular(:, b)
        end if
        center_a = [px(a), py(a), pz(a)]
        center_b = [px(b), py(b), pz(b)]
        velocity_a = [self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)]
        velocity_b = 0.0_c_float
        if (moves_b) velocity_b = [self%velocity_x(b), self%velocity_y(b), self%velocity_z(b)]
        restitution = max(self%bounce(a), self%bounce(b))
        grip = combined_friction(self, a, b)
        do i = 1, count
            arm_a(:, i) = points(:, i) - center_a
            arm_b(:, i) = points(:, i) - center_b
            mass(i) = total + lever(inertia_a, arm_a(:, i), normal) + lever(inertia_b, arm_b(:, i), normal)
        end do

        ! Mehrere Runden über die Punkte: Jeder Punkt merkt sich, was er bisher gestoßen hat, und darf es in einer
        ! späteren Runde wieder zurücknehmen (nur nie ziehen). So verteilt sich der Druck gleichmäßig auf die
        ! Auflagepunkte, statt dass der erste alles trägt und den Körper dreht.
        if (first) then
            ! Wohin die Bewegung aufeinander zu soll: bei Abstand so, dass er in diesem Schritt nicht unterschritten
            ! wird, sonst auf 0 oder in den Rückprall. Danach wirkt der mitgebrachte Druck.
            rubbed = 0.0_c_float
            do i = 1, count
                relative = velocity_b + cross_product(spin_b, arm_b(:, i)) - velocity_a - cross_product(spin_a, arm_a(:, i))
                approach = dot_product(relative, normal)
                if (depths(i) < 0.0_c_float) then
                    goal(i) = depths(i) / self%step_h
                else if (-approach < self%bounce_threshold) then
                    goal(i) = 0.0_c_float
                else
                    goal(i) = -restitution * approach
                end if
            end do
            do i = 1, count
                impulse = pushed(i)
                if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%impulse = &
                    self%diagnostics%pairs(candidate)%impulse + real(impulse, real64)
                if (impulse <= 0.0_c_float) cycle
                velocity_a = velocity_a - impulse * weight_a * normal
                velocity_b = velocity_b + impulse * weight_b * normal
                if (spins_a) spin_a = spin_a - matmul(inertia_a, cross_product(arm_a(:, i), impulse * normal))
                if (spins_b) spin_b = spin_b + matmul(inertia_b, cross_product(arm_b(:, i), impulse * normal))
            end do
        end if
        do round = 1, merge(0, merge(1, MANIFOLD_ROUNDS, count == 1), prepare)
            if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%counters(DIAG_ROUNDS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_ROUNDS) + 1_int64
            changed = 0.0_c_float
            do i = 1, count
                relative = velocity_b + cross_product(spin_b, arm_b(:, i)) - velocity_a - cross_product(spin_a, arm_a(:, i))
                approach = dot_product(relative, normal)
                impulse = max(pushed(i) + (goal(i) - approach) / mass(i), 0.0_c_float) - pushed(i)
                if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%impulse = &
                    self%diagnostics%pairs(candidate)%impulse + real(impulse, real64)
                if (impulse /= 0.0_c_float) then
                    changed = max(changed, abs(impulse))
                    pushed(i) = pushed(i) + impulse
                    velocity_a = velocity_a - impulse * weight_a * normal
                    velocity_b = velocity_b + impulse * weight_b * normal
                    if (spins_a) spin_a = spin_a - matmul(inertia_a, cross_product(arm_a(:, i), impulse * normal))
                    if (spins_b) spin_b = spin_b + matmul(inertia_b, cross_product(arm_b(:, i), impulse * normal))
                    relative = velocity_b + cross_product(spin_b, arm_b(:, i)) - velocity_a &
                               - cross_product(spin_a, arm_a(:, i))
                end if
                ! Reibung: bremst das Gleiten an diesem Punkt, insgesamt höchstens im Verhältnis zum Druck.
                cap = grip * pushed(i)
                slide = rubbed(:, i)
                if (cap > 0.0_c_float) then
                    along = relative - dot_product(relative, normal) * normal
                    speed = norm2(along)
                    if (speed > 1.0e-6_c_float) then
                        along = along / speed
                        across = total + lever(inertia_a, arm_a(:, i), along) + lever(inertia_b, arm_b(:, i), along)
                        slide = slide + along * (speed / across)
                    end if
                end if
                ! Auch ohne Gleittempo kann ein späterer Normalstoß die bisherige Reibung verkleinern.
                speed = norm2(slide)
                if (speed > cap) slide = slide * (cap / speed)
                along = slide - rubbed(:, i)
                if (all(along == 0.0_c_float)) cycle
                changed = max(changed, norm2(along))
                rubbed(:, i) = slide
                velocity_a = velocity_a + weight_a * along
                velocity_b = velocity_b - weight_b * along
                if (spins_a) spin_a = spin_a + matmul(inertia_a, cross_product(arm_a(:, i), along))
                if (spins_b) spin_b = spin_b - matmul(inertia_b, cross_product(arm_b(:, i), along))
            end do
            ! Hat eine Runde kaum noch etwas geändert, bringt die nächste auch nichts.
            if (changed * total < SETTLED) exit
        end do

        if (self%diagnostics%enabled) self%diagnostics%pairs(candidate)%loads(:count) = pushed(:count)
        self%velocity_x(a) = velocity_a(1)
        self%velocity_y(a) = velocity_a(2)
        self%velocity_z(a) = velocity_a(3)
        if (spins_a) self%angular(:, a) = spin_a
        if (weight_b > 0.0_c_float) then
            self%velocity_x(b) = velocity_b(1)
            self%velocity_y(b) = velocity_b(2)
            self%velocity_z(b) = velocity_b(3)
        end if
        if (spins_b) self%angular(:, b) = spin_b

        ! Auseinanderschieben, ohne zu drehen, um die tiefste Stelle.
        deepest = maxval(depths(:count))
        if (deepest > SLOP .and. .not. prepare) then
            shift = (deepest - SLOP) / total
            px(a) = px(a) - normal(1) * shift * weight_a
            py(a) = py(a) - normal(2) * shift * weight_a
            pz(a) = pz(a) - normal(3) * shift * weight_a
            if (weight_b > 0.0_c_float) then
                px(b) = px(b) + normal(1) * shift * weight_b
                py(b) = py(b) + normal(2) * shift * weight_b
                pz(b) = pz(b) + normal(3) * shift * weight_b
            end if
        end if
    end subroutine apply_rigid

    ! Wie leicht ein Stoß entlang direction am Hebel arm den Körper dreht (Anteil am Kehrwert der wirksamen Masse);
    ! inertia ist der Kehrwert seiner Trägheit in der Welt.
    pure function lever(inertia, arm, direction) result(share)
        real(c_float), intent(in) :: inertia(3, 3), arm(3), direction(3)
        real(c_float) :: share

        share = dot_product(cross_product(matmul(inertia, cross_product(arm, direction)), arm), direction)
    end function lever

    ! Löst eine Berührung auf: a ist beweglich, contact_normal zeigt von a nach b, contact_depth ist die Tiefe der Durchdringung.
    ! Die Körper werden auseinandergeschoben, die Bewegung aufeinander zu herausgenommen
    ! (mit Rückprall), das Gleiten gebremst. Spielfiguren stehen auf begehbarem Boden fest und steigen Stufen.
    subroutine apply_contact(self, px, py, pz, scale, a, b, contact_normal, contact_depth, record, candidate, triangle, point)
        type(body_world), intent(inout) :: self
        integer, intent(in), optional :: triangle
        real(c_float), intent(in), optional :: point(3)
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a, b, candidate
        real(c_float), intent(in) :: contact_normal(3), contact_depth
        logical, intent(in) :: record

        real(c_float) :: normal(3), depth
        real(c_float) :: weight_a, weight_b, total, shift, relative(3), approach, impulse, restitution
        real(c_float) :: slide(3), speed, grip, up, bottom, toward(2), length, origin(3), distance, slope, rise
        integer :: floor_body, floor_part
        logical :: walkable, found

        if (self%ccd(a) .and. self%kind(b) == BODY_STATIC) then
            if (contact_depth < -CCD_CONTACT_GAP) return
        end if

        if (self%diagnostics%enabled) then
            self%diagnostics%pairs(candidate)%counters(DIAG_POINTS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_POINTS) + 1_int64
            self%diagnostics%pairs(candidate)%counters(DIAG_ROUNDS) = &
                self%diagnostics%pairs(candidate)%counters(DIAG_ROUNDS) + 1_int64
            self%diagnostics%pairs(candidate)%count = 1
            if (present(point)) self%diagnostics%pairs(candidate)%points(:, 1) = point
            self%diagnostics%pairs(candidate)%normal = contact_normal
        end if
        normal = contact_normal
        depth = contact_depth
        if (record) self%touched(candidate) = .true.
        ! normal zeigt von a nach b: Liegt b unter a, steht a auf b. Für Spielfiguren zählt ihre eigene Grenze,
        ! bis zu welcher Neigung Boden begehbar ist.
        up = -normal(2)
        walkable = up >= merge(walk_limit(self, a, b), GROUND_NORMAL, self%character(a))
        if (walkable) then
            self%grounded(a) = .true.
            self%ground_part(a) = 0
            self%ground_revision(a) = self%body_revision(b)
            self%ground_body(a) = b
            if (present(triangle)) self%ground_part(a) = self%meshes(self%mesh_index(b))%part_of(triangle)
            self%ground_surface(a) = self%surface(b)
            if (present(triangle)) self%ground_surface(a) = &
                self%meshes(self%mesh_index(b))%surface_of(self%ground_part(a), self%surface(b))
        end if
        if (up >= SUPPORT_NORMAL) self%supported(a) = .true.
        if (normal(2) >= SUPPORT_NORMAL .and. movable(self, b)) self%supported(b) = .true.
        ! Steht eine Figur auf einem geführten Körper (ohne Masse), nimmt er sie mit
        ! (move_range). Die Berührung selbst zählt wie die mit festem Boden: nur senkrecht korrigieren, das Fallen
        ! anhalten.
        if (walkable .and. self%character(a) .and. movable(self, b)) then
            if (self%inverse_mass(b) <= 0.0_c_float) then
                if (self%collect_carriers .and. present(point)) then
                    call note_carrier(self, a, b, candidate, py(a) + (depth - SLOP) / max(up, 0.2_c_float), &
                                      point - [px(b), py(b), pz(b)])
                end if
                if (depth > SLOP) py(a) = py(a) + (depth - SLOP) / max(up, 0.2_c_float)
                if (self%velocity_y(a) < 0.0_c_float) self%velocity_y(a) = 0.0_c_float
                return
            end if
        end if
        if (movable(self, b) .and. footed(self, b, a, normal(2))) then
            self%grounded(b) = .true.
            self%ground_part(b) = 0
            self%ground_revision(b) = self%body_revision(a)
            self%ground_body(b) = a
            self%ground_surface(b) = self%surface(a)
        end if

        if (self%character(a) .and. (.not. movable(self, b))) then
            if (walkable) then
                ! Auf begehbarem Boden wird nur senkrecht korrigiert und nur das Fallen angehalten: Die Figur
                ! rutscht nicht hangabwärts und behält ihr Tempo zur Seite.
                if (depth > SLOP) py(a) = py(a) + (depth - SLOP) / max(up, 0.2_c_float)
                if (self%velocity_y(a) < 0.0_c_float) self%velocity_y(a) = 0.0_c_float
                return
            end if
            ! Zu steil zum Gehen. Läuft die Figur dagegen und liegt knapp dahinter begehbarer Boden in Stufenhöhe,
            ! steigt sie hinauf, statt hängen zu bleiben.
            toward = [normal(1), normal(3)]
            length = norm2(toward)
            if (self%narrow_steps(a)) then
                call narrow_step_up(self, px, py, pz, scale, a, toward, length, depth, found)
                if (found) return
            end if
            if (.not. self%narrow_steps(a) .and. self%step_height(a) > 0.0_c_float .and. length > 0.3_c_float &
                .and. (self%grounded(a) .or. self%was_grounded(a))) then
                toward = toward / length
                if (self%velocity_x(a) * toward(1) + self%velocity_z(a) * toward(2) > 0.05_c_float) then
                    bottom = py(a) - (self%half(1, a) + merge(self%half(2, a), 0.0_c_float, self%shape(a) == SHAPE_CAPSULE)) &
                             * scale(a)
                    origin = [px(a) + toward(1) * (self%half(1, a) * scale(a) + STEP_REACH), &
                              bottom + self%step_height(a) + STEP_REACH, &
                              pz(a) + toward(2) * (self%half(1, a) * scale(a) + STEP_REACH)]
                    call probe_down(self, px, py, pz, scale, origin, self%step_height(a) + STEP_REACH, found, distance, slope, &
                                    floor_body, floor_part, source=a)
                    rise = self%step_height(a) + STEP_REACH - distance
                    if (found .and. slope >= walk_limit(self, a, floor_body) .and. rise > 0.01_c_float) then
                        py(a) = py(a) + rise + SLOP
                        if (self%velocity_y(a) < 0.0_c_float) self%velocity_y(a) = 0.0_c_float
                        self%grounded(a) = .true.
                        self%ground_body(a) = floor_body
                        self%ground_revision(a) = self%body_revision(floor_body)
                        self%ground_part(a) = floor_part
                        ! Die Bodenangabe beim Steigen bleibt ohne Zuordnung unverändert.
                        if (floor_part > 0) then
                            associate (net => self%meshes(self%mesh_index(floor_body)))
                                if (allocated(net%materials)) then
                                    if (net%materials(floor_part)%surface >= 0) &
                                        self%ground_surface(a) = net%materials(floor_part)%surface
                                end if
                            end associate
                        end if
                        return
                    end if
                end if
            end if
            ! Ein zu steiler Hang wirkt auf die Figur wie eine senkrechte Wand: Sonst trüge sie ihr Anlauf an ihm
            ! hinauf. Sie wird waagerecht hinausgeschoben und rutscht mit der Schwerkraft an ihm hinab.
            if (up > 0.0_c_float .and. length > 0.3_c_float) then
                normal = [normal(1), 0.0_c_float, normal(3)] / length
                depth = depth / length
            end if
        end if

        ! Was nicht als Boden oder Stufe aufgelöst wurde, meldet move_figure als Seite oder Decke.
        if (self%sweep_slot > 0) self%sweep_flags = ior(self%sweep_flags, sweep_touch(self, a, b, normal, depth))

        ! Rollen ohne Rutschen: Die Drehung richtet sich nach der Bewegung über die berührte Fläche. In der Luft
        ! dreht sich die Kugel weiter wie zuletzt.
        if (record) then
            relative = [self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)]
            if (movable(self, b)) relative = relative - [self%velocity_x(b), self%velocity_y(b), self%velocity_z(b)]
            if (self%rolls(a) .and. self%shape(a) == SHAPE_SPHERE) then
                self%angular(:, a) = cross_product(-normal, relative) / (self%half(1, a) * scale(a))
            end if
            if (self%rolls(b) .and. self%shape(b) == SHAPE_SPHERE .and. movable(self, b)) then
                self%angular(:, b) = cross_product(normal, -relative) / (self%half(1, b) * scale(b))
            end if
        end if

        weight_a = self%inverse_mass(a)
        weight_b = merge(self%inverse_mass(b), 0.0_c_float, movable(self, b))
        total = weight_a + weight_b
        if (total <= 0.0_c_float) return

        if (depth > SLOP) then
            shift = (depth - SLOP) / total
            px(a) = px(a) - normal(1) * shift * weight_a
            py(a) = py(a) - normal(2) * shift * weight_a
            pz(a) = pz(a) - normal(3) * shift * weight_a
            if (weight_b > 0.0_c_float) then
                px(b) = px(b) + normal(1) * shift * weight_b
                py(b) = py(b) + normal(2) * shift * weight_b
                pz(b) = pz(b) + normal(3) * shift * weight_b
            end if
        end if

        relative = -[self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)]
        if (movable(self, b)) relative = relative + [self%velocity_x(b), self%velocity_y(b), self%velocity_z(b)]
        approach = dot_product(relative, normal)
        if (approach >= 0.0_c_float) return

        restitution = max(self%bounce(a), self%bounce(b))
        if (-approach < self%bounce_threshold) restitution = 0.0_c_float
        impulse = -(1.0_c_float + restitution) * approach / total
        if (self%diagnostics%enabled) then
            self%diagnostics%pairs(candidate)%impulse = self%diagnostics%pairs(candidate)%impulse + real(impulse, real64)
            self%diagnostics%pairs(candidate)%loads(1) = self%diagnostics%pairs(candidate)%loads(1) + impulse
        end if
        call push(self, a, -impulse * weight_a * normal)
        if (weight_b > 0.0_c_float) call push(self, b, impulse * weight_b * normal)

        ! Reibung: bremst die Bewegung entlang der Fläche, höchstens im Verhältnis zum Druck der Berührung.
        slide = relative - approach * normal
        speed = norm2(slide)
        if (speed > 1.0e-6_c_float) then
            grip = min(combined_friction(self, a, b) * impulse, speed / total)
            call push(self, a, grip * weight_a * slide / speed)
            if (weight_b > 0.0_c_float) call push(self, b, -grip * weight_b * slide / speed)
        end if
    end subroutine apply_contact

    ! Stufe mit schmaler Trittfläche (nur mit narrow_steps): Die Probe liegt knapp hinter dem berührten Absatz statt
    ! um einen festen Vorlauf vor der Kapsel; bei 0,30 m Tritt und 0,76 m Kapsel läge sie sonst schon über der nächsten
    ! Stufe. Zwei Strahlen trennen Stufe von Wand: Waagerecht über der Stufenhöhe muss der Weg zur Probe frei sein, und
    ! über dem Kopf der gehobene Platz. Das Stück voran hält den Absatz im Ring von perch_on_ledge (höchstens gut 1 cm);
    ! das Tempo bleibt, also ist die Figur auf der Treppe so schnell wie im Gehen. Schreibt nur Felder der Figur.
    subroutine narrow_step_up(self, px, py, pz, scale, a, toward, length, depth, lifted)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: a
        real(c_float), intent(in) :: toward(2), length, depth
        logical, intent(out) :: lifted

        real(c_float) :: unit(2), radius, extent(3), bottom, reach, height, point(3), distance, slope, rise, ahead
        integer :: floor_body, floor_part
        logical :: found

        lifted = .false.
        if (self%step_height(a) <= 0.0_c_float .or. length <= 0.3_c_float) return
        if (.not. (self%grounded(a) .or. self%was_grounded(a))) return
        unit = toward / length
        if (self%velocity_x(a) * unit(1) + self%velocity_z(a) * unit(2) <= 0.05_c_float) return

        radius = self%half(1, a) * scale(a)
        extent = extent_of(self, a, scale(a))
        bottom = py(a) - extent(2)
        reach = max(radius - depth, 0.0_c_float) * length
        height = bottom + self%step_height(a) + STEP_REACH
        if (static_in_way(self, px, py, pz, scale, a, [px(a), height, pz(a)], [unit(1), 0.0_c_float, unit(2)], &
                          reach + LEDGE_SEAT)) return
        point = [px(a) + unit(1) * (reach + LEDGE_SEAT), height, pz(a) + unit(2) * (reach + LEDGE_SEAT)]
        call probe_down(self, px, py, pz, scale, point, self%step_height(a) + STEP_REACH, found, distance, slope, &
                        floor_body, floor_part, source=a)
        if (.not. found .or. slope < walk_limit(self, a, floor_body)) return
        rise = self%step_height(a) + STEP_REACH - distance
        ! Auf dem Boden steht die Figur bis zu SLOP tief; das zählt nicht zur Stufe.
        if (rise <= 0.01_c_float .or. rise > self%step_height(a) + SLOP + 0.001_c_float) return
        ! Dicht über dem Tritt: Steht die nächste Setzstufe näher als LEDGE_TREAD am Absatz, bleibt es Wand.
        ! Eine begehbare Fläche ist keine Setzstufe: Auf einer Rampe liegt der Strahl sonst auf ihrer Steigung und
        ! die Figur bliebe vor jedem Absatz am Fuß einer Rampe stehen.
        if (static_in_way(self, px, py, pz, scale, a, [point(1), bottom + rise + LEDGE_RISE, point(3)], &
                          [unit(1), 0.0_c_float, unit(2)], LEDGE_TREAD - LEDGE_SEAT, walkable_passes=.true.)) return
        if (static_in_way(self, px, py, pz, scale, a, [px(a), py(a) + extent(2), pz(a)], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                          rise + SLOP)) return

        py(a) = py(a) + rise
        ahead = reach + 0.005_c_float - LEDGE_RING_COSINE * radius
        if (ahead > 0.0_c_float) then
            px(a) = px(a) + unit(1) * ahead
            pz(a) = pz(a) + unit(2) * ahead
        end if
        if (self%velocity_y(a) < 0.0_c_float) self%velocity_y(a) = 0.0_c_float
        call stand_on(self, a, floor_body, floor_part)
        lifted = .true.
    end subroutine narrow_step_up

    ! Die Figur steht auf floor_body; sonst tut das die Kontaktauflösung. Untergrund wie beim Steigen und Einrasten.
    subroutine stand_on(self, a, floor_body, floor_part)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: a, floor_body, floor_part

        self%grounded(a) = .true.
        self%ground_body(a) = floor_body
        self%ground_revision(a) = self%body_revision(floor_body)
        self%ground_part(a) = floor_part
        if (floor_part > 0) then
            associate (net => self%meshes(self%mesh_index(floor_body)))
                if (allocated(net%materials)) then
                    if (net%materials(floor_part)%surface >= 0) self%ground_surface(a) = net%materials(floor_part)%surface
                end if
            end associate
        end if
    end subroutine stand_on

    ! Ob ein Strahl auf dem Weg distance etwas Unbewegliches trifft, das für source gilt (Filter wie probe_down).
    function static_in_way(self, px, py, pz, scale, source, origin, unit, distance, walkable_passes) result(blocked)
        type(body_world), intent(in) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        integer, intent(in) :: source
        real(c_float), intent(in) :: origin(3), unit(3), distance
        logical, optional, intent(in) :: walkable_passes
        logical :: blocked, ignore_walkable

        real(c_float) :: reached, normal(3), axes(3, 3)
        integer :: j, b

        blocked = .false.
        ignore_walkable = .false.
        if (present(walkable_passes)) ignore_walkable = walkable_passes
        do j = 1, self%static_count
            b = self%static_list(j)
            if (self%filters_active) then
                if (.not. self%filters(b)%solver_enabled .or. .not. self%filters(source)%solver_enabled) cycle
                if (.not. filters_match(self%filters(source), self%filters(b))) cycle
            end if
            select case (self%shape(b))
            case (SHAPE_MESH)
                if (ignore_walkable) then
                    ! Liegt eine begehbare Rampe vor einer Wand im selben Netz, ist der erste Treffer die Rampe;
                    ! nur er hieße „keine Setzstufe“, und die zu kurze Trittfläche gälte. raycast_blocking prüft die
                    ! Treffer weiter bis zur ersten nicht begehbaren Fläche.
                    call self%meshes(self%mesh_index(b))%raycast_blocking(origin, unit, distance, &
                                                                         walk_limit(self, source, b), blocked, reached, &
                                                                         normal)
                    if (blocked) return
                    cycle
                end if
                call self%meshes(self%mesh_index(b))%raycast(origin, unit, distance, blocked, reached, normal)
            case (SHAPE_BOX)
                axes = orientation(self, b)
                call ray_box(matmul(transpose(axes), origin - [px(b), py(b), pz(b)]), matmul(transpose(axes), unit), &
                             self%half(:, b) * scale(b), blocked, reached, normal)
                blocked = blocked .and. reached <= distance
                if (ignore_walkable) normal = matmul(axes, normal)
            case (SHAPE_SPHERE)
                call ray_sphere(origin - [px(b), py(b), pz(b)], unit, self%half(1, b) * scale(b), blocked, reached, normal)
                blocked = blocked .and. reached <= distance
            case default
                blocked = .false.
            end select
            if (blocked) then
                ! Eine Fläche, auf der die Figur gehen könnte, ist keine Wand; sie zählt hier nicht als Tritt.
                if (ignore_walkable .and. normal(2) >= walk_limit(self, source, b)) then
                    blocked = .false.
                    cycle
                end if
                return
            end if
        end do
    end function static_in_way

    ! Stand der Figur ohne Berührung (nur mit narrow_steps, seriell nach der Kontaktauflösung): Mitte der Kapsel
    ! über dem unteren Boden, Rand über dem Absatz. Sie steht dann auf dem höchsten begehbaren Boden unter ihrem
    ! Grundriss, solange der sich vom Boden unter der Mitte als Absatz abhebt; so trägt die Trittfläche sie auch, wenn
    ! die Rundung sie nicht berührt, und sie sinkt nicht zurück. Auf einem Hang hebt sich nichts ab (Höhe, die die
    ! steilere Neigung von Mitte und Stelle dort ergibt, plus LEDGE_RISE; auch im Knick am Fuß eines Hangs): perched
    ! bleibt falsch, und step rastet ein wie immer. Was eine Wand von der Achse trennt, zählt nicht: Der Rand liegt um
    ! bis zu SLOP hinter einer dünnen Wand, an der die Figur lehnt, und dahinter trägt fremder Boden sie nicht.
    module subroutine perch_on_ledge(self, px, py, pz, scale, slot, perched)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: py(:)
        real(c_float), contiguous, intent(in) :: px(:), pz(:), scale(:)
        integer, intent(in) :: slot
        logical, intent(out) :: perched

        integer, parameter :: RING = 16
        real(c_float), parameter :: TURN = 2.0_c_float * acos(-1.0_c_float) / real(RING, c_float)
        real(c_float) :: radius, extent(3), foot, start, span, distance, slope, level, best, centre, centre_tangent, wide, angle
        integer :: i, body, part, best_body, best_part, centre_body
        logical :: found

        perched = .false.
        radius = self%half(1, slot) * scale(slot)
        extent = extent_of(self, slot, scale(slot))
        foot = py(slot) - extent(2)
        start = foot + STEP_REACH
        span = self%step_height(slot) + STEP_REACH

        centre = -huge(1.0_c_float)
        centre_tangent = 0.0_c_float
        call probe_down(self, px, py, pz, scale, [px(slot), start, pz(slot)], span, found, distance, slope, centre_body, &
                        source=slot)
        if (found .and. slope >= walk_limit(self, slot, centre_body)) then
            centre = start - distance
            centre_tangent = tangent_of(slope)
        end if

        best = -huge(1.0_c_float)
        best_body = 0
        best_part = 0
        ! Außen der ganze Rand, innen die halbe Zahl auf halbem Weg: für Absätze, die der Rand schon überragt.
        do i = 0, RING + RING / 2 - 1
            if (i < RING) then
                wide = radius
                angle = TURN * real(i, c_float)
            else
                wide = 0.5_c_float * radius
                angle = 2.0_c_float * TURN * real(i - RING, c_float)
            end if
            call probe_down(self, px, py, pz, scale, [px(slot) + wide * cos(angle), start, pz(slot) + wide * sin(angle)], &
                            span, found, distance, slope, body, part, source=slot)
            if (.not. found .or. slope < walk_limit(self, slot, body)) cycle
            level = start - distance
            ! Nur was sie schon trägt, nie darüber hinaus: Hinauf geht es über narrow_step_up und die Kontaktauflösung.
            if (level <= best .or. level > foot + LEDGE_RISE) cycle
            if (centre > -huge(1.0_c_float)) then
                if (level <= centre + radius * max(centre_tangent, tangent_of(slope)) + LEDGE_RISE) cycle
            end if
            if (static_in_way(self, px, py, pz, scale, slot, [px(slot), start, pz(slot)], &
                              [cos(angle), 0.0_c_float, sin(angle)], wide)) cycle
            best = level
            best_body = body
            best_part = part
        end do
        if (best_body == 0) return

        py(slot) = py(slot) + best - foot
        self%velocity_y(slot) = 0.0_c_float
        call stand_on(self, slot, best_body, best_part)
        perched = .true.
    contains

        pure real(c_float) function tangent_of(cosine)
            real(c_float), intent(in) :: cosine

            tangent_of = sqrt(max(1.0_c_float / (cosine * cosine) - 1.0_c_float, 0.0_c_float))
        end function tangent_of
    end subroutine perch_on_ledge

    ! Ob eine Berührung für den zweiten Körper eines Paars Boden ist; rise ist der Anteil ihrer Richtung nach oben (vom
    ! ersten zum zweiten). Für eine Spielfigur zählt ihre eigene Grenze der begehbaren Neigung, wie wenn sie der erste
    ! wäre (sonst hinge, ob eine Figur schräg auf einer Kiste oder einer anderen Figur steht, daran, wer den kleineren
    ! Platz hat).
    pure function footed(self, slot, base, rise) result(stands)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot, base
        real(c_float), intent(in) :: rise
        logical :: stands

        if (self%character(slot)) then
            stands = rise >= walk_limit(self, slot, base)
        else
            stands = rise > GROUND_NORMAL
        end if
    end function footed

    pure function local_carrier_arm(self, base, arm) result(anchor)
        type(body_world), intent(in) :: self
        integer, intent(in) :: base
        real(c_float), intent(in) :: arm(3)
        real(c_float) :: anchor(3)

        if (self%posed(base)) then
            anchor = matmul(transpose(orientation(self, base)), arm)
        else
            anchor = to_local(arm, self%yaw(base))
        end if
    end function local_carrier_arm

    ! Je Paar die höchste Auflage und ihren Punkt merken. Die Paare einer Gruppe schreiben verschiedene Figuren.
    pure subroutine note_carrier(self, figure, base, candidate, level, arm)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: figure, base, candidate
        real(c_float), intent(in) :: level, arm(3)

        associate (contact => self%carrier_contacts(candidate))
            if (contact%figure /= 0 .and. level < contact%level) return
            contact%figure = figure
            contact%level = level
            contact%anchor = local_carrier_arm(self, base, arm)
        end associate
        self%carrier_level(figure) = max(level, self%carrier_level(figure))
    end subroutine note_carrier

    ! Strahl senkrecht nach unten gegen alles Unbewegliche: ob er innerhalb von max_distance Boden trifft, wie weit
    ! darunter und wie steil der ist (y der Normale: 1 ist eben). Liest nur, was sich im Schritt nicht ändert.
    module subroutine probe_down(self, px, py, pz, scale, origin, max_distance, found, distance, slope, body, part, source)
        type(body_world), intent(in) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        real(c_float), intent(in) :: origin(3), max_distance
        logical, intent(out) :: found
        real(c_float), intent(out) :: distance, slope
        integer, intent(out), optional :: body, part
        integer, intent(in), optional :: source

        real(c_float), parameter :: DOWN(3) = [0.0_c_float, -1.0_c_float, 0.0_c_float]
        real(c_float) :: reached, normal(3), axes(3, 3)
        integer :: j, b, triangle
        logical :: struck

        if (present(body)) body = 0
        if (present(part)) part = 0
        found = .false.
        distance = max_distance
        slope = 0.0_c_float
        do j = 1, self%static_count
            b = self%static_list(j)
            if (self%filters_active) then
                if (.not. self%filters(b)%solver_enabled) cycle
                if (present(source)) then
                    if (.not. self%filters(source)%solver_enabled) cycle
                    if (.not. filters_match(self%filters(source), self%filters(b))) cycle
                end if
            end if
            triangle = 0
            select case (self%shape(b))
            case (SHAPE_MESH)
                call self%meshes(self%mesh_index(b))%raycast(origin, DOWN, distance, struck, reached, normal, triangle=triangle)
            case (SHAPE_BOX)
                axes = orientation(self, b)
                call ray_box(matmul(transpose(axes), origin - [px(b), py(b), pz(b)]), matmul(transpose(axes), DOWN), &
                             self%half(:, b) * scale(b), struck, reached, normal)
                normal = matmul(axes, normal)
            case (SHAPE_SPHERE)
                call ray_sphere(origin - [px(b), py(b), pz(b)], DOWN, self%half(1, b) * scale(b), struck, reached, normal)
            case default
                struck = .false.
            end select
            if (.not. struck .or. reached > distance) cycle
            if (present(body)) body = b
            if (present(part)) then
                part = 0
                if (triangle > 0) part = self%meshes(self%mesh_index(b))%part_of(triangle)
            end if
            found = .true.
            distance = reached
            slope = normal(2)
        end do
    end subroutine probe_down

    ! Sucht für jede Spielfigur, deren Träger gemeint, aber nicht bekannt ist (carrier -1, restore_footing), den
    ! geführten Körper (beweglich, ohne Masse), auf dem sie steht: den, den sie mit begehbarer Neigung berührt, bei
    ! mehreren nach derselben Regel wie im laufenden Schritt (carry: die höchste Auflage, bei gleicher Höhe der
    ! kleinere Platz). Dieselbe Geometrie wie resolve (auch gegen gedrehte Quader). Findet sich keiner, hat sie
    ! keinen Träger. Läuft zu Beginn eines Schritts, bevor sich etwas bewegt: Figur und Plattform
    ! stehen dann, wie sie nach dem Schritt standen, in dem die Berührung den Träger gesetzt hatte.
    module subroutine find_carriers(self, px, py, pz, scale, dt)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)

        real(c_float), intent(in) :: dt
        real(c_float) :: previous_anchor(3)
        real(c_float) :: normal(3), depth, contact(3), spot_a(3), spot_b(3), half_a(3), half_b(3), angle, highest
        real(c_float) :: levels(self%dynamic_count), anchors(3, self%dynamic_count)
        real(c_float), allocatable :: qx(:), qy(:), qz(:)
        type(carrier_probe) :: probe
        integer :: i, j, a, b, attempt
        logical :: touching

        do i = 1, self%dynamic_count
            a = self%dynamic_list(i)
            if (self%carrier(a) >= 0) cycle
            self%carrier(a) = 0
            if (.not. self%character(a) .or. a > size(px)) cycle
            ! Erst mit den Schwellen jedes Paars wie im Schritt; findet sich so keiner, stand die Figur womöglich nur
            ! auf Kanten eines geführten Netzes, das sie trug (resolve_mesh, carried): dann die Netze noch einmal so.
            do attempt = 1, 2
                levels = -huge(0.0_c_float)
                highest = -huge(0.0_c_float)
                do j = 1, self%dynamic_count
                    b = self%dynamic_list(j)
                    if (self%filters_active) then
                        if (.not. self%filters(a)%solver_enabled .or. .not. self%filters(b)%solver_enabled) cycle
                        if (.not. filters_match(self%filters(a), self%filters(b))) cycle
                    end if
                    if (b == a .or. b > size(px)) cycle
                    if (self%inverse_mass(b) > 0.0_c_float .or. .not. movable(self, b)) cycle
                    if (self%clique(a) /= 0 .and. self%clique(a) == self%clique(b)) cycle
                    if (attempt == 2 .and. self%shape(b) /= SHAPE_MESH) cycle
                    spot_a = [px(a), py(a), pz(a)]
                    spot_b = [px(b), py(b), pz(b)]
                    half_a = self%half(:, a) * scale(a)
                    half_b = self%half(:, b) * scale(b)
                    ! Dieselbe Geometrie wie resolve: Poseziele in voller Lage (posed_figure_contact), geführte
                    ! Netze über dieselben Durchgänge wie resolve (resolve_mesh mit probe), sonst um die Hochachse.
                    if (self%shape(b) == SHAPE_MESH) then
                        ! Kopien der Orte: resolve_mesh hebt darin die Figur wie apply_contact, die Welt bleibt.
                        if (.not. allocated(qx)) then
                            qx = px
                            qy = py
                            qz = pz
                        end if
                        qy(a) = py(a)
                        probe = carrier_probe(edges=attempt == 2)
                        call resolve_mesh(self, qx, qy, qz, scale, a, b, 0, .false., probe)
                        levels(j) = probe%level
                        if (probe%level > -huge(0.0_c_float)) anchors(:, j) = local_carrier_arm(self, b, probe%arm)
                        highest = max(highest, levels(j))
                        cycle
                    end if
                    if (self%posed(b)) then
                        call posed_figure_contact(self, px, py, pz, scale, a, b, touching, normal, depth, contact)
                    else
                        angle = turned(self, b)
                        if (abs(angle) > 1.0e-4_c_float) then
                            if (self%shape(a) == SHAPE_BOX) half_a = hull(half_a, angle)
                            call collide(self%shape(a), spot_b + to_local(spot_a - spot_b, angle), half_a, &
                                         self%shape(b), spot_b, half_b, touching, normal, depth, contact)
                            normal = to_world(normal, angle)
                            contact = spot_b + to_world(contact - spot_b, angle)
                        else
                            call collide(self%shape(a), spot_a, half_a, self%shape(b), spot_b, half_b, touching, normal, depth, &
                                         contact)
                        end if
                    end if
                    if (.not. touching .or. -normal(2) < walk_limit(self, a, b)) cycle
                    levels(j) = py(a) + (depth - SLOP) / max(-normal(2), 0.2_c_float)
                    anchors(:, j) = local_carrier_arm(self, b, contact - spot_b)
                    highest = max(highest, levels(j))
                end do
                if (highest > -huge(0.0_c_float) .or. self%led_mesh_count == 0) exit
            end do
            if (highest > -huge(0.0_c_float)) then
                ! dynamic_list ist nach Platz geordnet.
                do j = 1, self%dynamic_count
                    if (levels(j) < highest - CARRIER_TIE) cycle
                    b = self%dynamic_list(j)
                    self%carrier(a) = b
                    self%carrier_occupant(a) = self%occupant_revision(b)
                    previous_anchor = anchors(:, j)
                    ! Die Steuerung kann den Mover schon auf den nächsten Gierwinkel gestellt haben.
                    ! Zum Vergleich beide Auflagepunkte in den Rahmen beim Speichern bringen.
                    if (.not. self%posed(b)) &
                        previous_anchor = to_world(previous_anchor, self%guided_spin(b) * dt)
                    if (.not. self%carrier_saved(a) .or. norm2(self%carrier_anchor(:, a) - previous_anchor) > SLOP) then
                        self%carrier_anchor(:, a) = anchors(:, j)
                    end if
                    exit
                end do
            end if
            if (self%carrier(a) == 0 .and. self%carrier_saved(a)) then
                call inherit_carrier_pace(self, a)
                self%carrier_flight(a) = .true.
            end if
            self%carrier_saved(a) = .false.
            ! Der gefundene Träger gilt als der des vorigen Teilschritts: Die Figur steht schon darauf und
            ! übernimmt beim Abgehen sein Tempo, ohne dass ein Landen dazwischen als Wechsel zählt.
            self%carrier_base(a) = self%carrier(a)
            ! find_carriers läuft seriell, vor dem ersten Bewegen nach dem Laden.
            if (self%carrier(a) > 0) self%any_carried = .true.
        end do
        self%seek_carriers = .false.

    end subroutine find_carriers

    pure subroutine push(self, slot, change)
        type(body_world), intent(inout) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: change(3)

        self%velocity_x(slot) = self%velocity_x(slot) + change(1)
        self%velocity_y(slot) = self%velocity_y(slot) + change(2)
        self%velocity_z(slot) = self%velocity_z(slot) + change(3)
    end subroutine push

    ! Schickt einen Strahl von origin in Richtung direction und liefert den nächsten Körper, den er innerhalb von
    ! max_distance trifft. ignore ist ein Platz, der übersprungen wird (etwa die Figur, von der der Strahl ausgeht),
    ! oder 0. Beginnt der Strahl in einem Körper, zählt dieser nicht.
    module function raycast_linear(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, static_only, &
                            solid, among, exclude, visible_only) result(hit)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        ! Nur Unbewegliches zählt (für die Wegfindung: Kisten, Türen und Figuren sind keine Wände).
        logical, intent(in), optional :: static_only
        ! Quader sind massiv: Beginnt der Strahl in einem, ist das ein Treffer im Abstand 0 (für die Frage, ob an
        ! einem Ort Platz ist).
        logical, intent(in), optional :: solid
        ! Nur diese Plätze ansehen statt aller Körper (wer viele Strahlen schickt, sortiert sich die Körper vor).
        integer, intent(in), optional :: among(:)
        ! Plätze, die diese Anfrage nicht zählt: vor dem Formschnitt, der Wahl und der Begrenzung.
        integer, intent(in), optional :: exclude(:)
        ! Körper, die set-body-filter für Abfragen unsichtbar macht, zählen nicht (nur Skriptstrahlen).
        logical, intent(in), optional :: visible_only
        type(ray_hit) :: hit

        real(c_float) :: unit(3), nearest, distance, normal(3), axes(3, 3), local(3), place(3)
        integer :: k, slot, found, total, triangle
        logical :: struck, behind, massive

        massive = .false.
        if (present(solid)) massive = solid

        if (norm2(direction) < 1.0e-6_c_float) return
        unit = direction / norm2(direction)
        if (self%dirty) call self%refresh(alive, px, py, pz)

        nearest = max_distance
        found = 0
        total = self%dynamic_count + self%static_count
        if (present(among)) total = size(among)
        do k = 1, total
            if (present(among)) then
                slot = among(k)
            else if (k <= self%dynamic_count) then
                slot = self%dynamic_list(k)
            else
                slot = self%static_list(k - self%dynamic_count)
            end if
            if (slot == ignore .or. slot > size(px)) cycle
            if (present(exclude)) then
                if (slot_excluded(slot, exclude)) cycle
            end if
            if (present(visible_only)) then
                if (visible_only .and. .not. self%filters(slot)%query_visible) cycle
            end if
            if (present(static_only)) then
                if (static_only .and. self%kind(slot) /= BODY_STATIC) cycle
            end if
            triangle = 0
            behind = .false.
            place = [px(slot), py(slot), pz(slot)]
            ! Formversatz (bodies_offsets.f90): die Mitte der Form; ohne Versatz der Ort selbst.
            if (self%offset_count > 0) then
                if (self%shifted(slot)) place = self%center_of(slot, place, self%yaw(slot), scale(slot))
            end if
            select case (self%shape(slot))
            case (SHAPE_SPHERE)
                call ray_sphere(origin - place, unit, self%half(1, slot) * scale(slot), &
                                struck, distance, normal)
            case (SHAPE_CAPSULE)
                if (rigid(self, slot)) then
                    ! Im Raum der Kapsel, wo ihre Strecke senkrecht steht, wie beim gedrehten Quader.
                    axes = orientation(self, slot)
                    call ray_capsule(matmul(transpose(axes), origin - place), &
                                     matmul(transpose(axes), unit), self%half(1, slot) * scale(slot), &
                                     self%half(2, slot) * scale(slot), struck, distance, normal)
                    normal = matmul(axes, normal)
                else
                    call ray_capsule(origin - place, unit, self%half(1, slot) * scale(slot), &
                                     self%half(2, slot) * scale(slot), struck, distance, normal)
                end if
            case (SHAPE_MESH)
                call self%meshes(self%mesh_index(slot))%raycast(origin, unit, nearest, struck, distance, normal, behind, triangle)
            case default
                axes = orientation(self, slot)
                local = matmul(transpose(axes), origin - place)
                if (massive .and. all(abs(local) <= self%half(:, slot) * scale(slot))) then
                    struck = .true.
                    behind = .true.
                    distance = 0.0_c_float
                    normal = -unit
                else
                    call ray_box(local, matmul(transpose(axes), unit), self%half(:, slot) * scale(slot), struck, &
                                 distance, normal)
                    normal = matmul(axes, normal)
                end if
            end select
            if (.not. struck .or. distance > nearest) cycle
            nearest = distance
            found = slot
            hit%normal = normal
            hit%back = behind
            hit%part = 0
            if (triangle > 0) hit%part = self%meshes(self%mesh_index(slot))%part_of(triangle)
        end do
        if (found == 0) return
        hit%entity = found - 1
        hit%surface = self%surface(found)
        if (hit%part > 0) hit%surface = self%meshes(self%mesh_index(found))%surface_of(hit%part, hit%surface)
        hit%distance = nearest
        hit%point = origin + nearest * unit
    end function raycast_linear

    ! Strahl gegen die geschlossene Form eines Körpers (Kugel, Kapsel, Quader; kein Netz), gerechnet im Raum des
    ! Körpers, wo Quader und Kapsel an den Achsen liegen: relative ist der Anfang des Strahls gegenüber seinem
    ! Mittelpunkt, size seine Skalierung. Beginnt der Strahl in der Form, trifft er sie nicht. Dieselben Aufrufe wie in
    ! raycast, dort aber nicht benutzt: Als gemeinsame Routine wäre raycast im Profil release 14 % langsamer und im
    ! letzten Bit anders.
    pure subroutine form_ray(self, slot, relative, unit, size, struck, distance, normal)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: relative(3), unit(3), size
        logical, intent(out) :: struck
        real(c_float), intent(out) :: distance, normal(3)

        real(c_float) :: axes(3, 3)

        select case (self%shape(slot))
        case (SHAPE_SPHERE)
            call ray_sphere(relative, unit, self%half(1, slot) * size, struck, distance, normal)
        case (SHAPE_CAPSULE)
            if (rigid(self, slot)) then
                ! Im Raum der Kapsel, wo ihre Strecke senkrecht steht, wie beim gedrehten Quader.
                axes = orientation(self, slot)
                call ray_capsule(matmul(transpose(axes), relative), matmul(transpose(axes), unit), &
                                 self%half(1, slot) * size, self%half(2, slot) * size, struck, distance, normal)
                normal = matmul(axes, normal)
            else
                call ray_capsule(relative, unit, self%half(1, slot) * size, self%half(2, slot) * size, struck, &
                                 distance, normal)
            end if
        case default
            axes = orientation(self, slot)
            call ray_box(matmul(transpose(axes), relative), matmul(transpose(axes), unit), self%half(:, slot) * size, &
                         struck, distance, normal)
            normal = matmul(axes, normal)
        end select
    end subroutine form_ray

    ! Ob der Punkt relative (gegenüber dem Mittelpunkt) in der geschlossenen Form des Körpers liegt.
    pure function inside_form(self, slot, relative, size) result(inside)
        type(body_world), intent(in) :: self
        integer, intent(in) :: slot
        real(c_float), intent(in) :: relative(3), size
        logical :: inside

        real(c_float) :: axes(3, 3), local(3), reach

        select case (self%shape(slot))
        case (SHAPE_SPHERE)
            inside = dot_product(relative, relative) < (self%half(1, slot) * size)**2
        case (SHAPE_CAPSULE)
            local = relative
            if (rigid(self, slot)) local = matmul(transpose(orientation(self, slot)), relative)
            reach = self%half(2, slot) * size
            local(2) = local(2) - min(max(local(2), -reach), reach)
            inside = dot_product(local, local) < (self%half(1, slot) * size)**2
        case default
            axes = orientation(self, slot)
            local = matmul(transpose(axes), relative)
            inside = all(abs(local) <= self%half(:, slot) * size)
        end select
    end function inside_form

    ! Ob der Platz in der Ausschlussliste dieser Anfrage steht. Die Liste ist kurz und wird nur geprüft, wenn eine
    ! Anfrage sie ausdrücklich mitgibt; ohne sie bleibt der Weg unverändert.
    pure function slot_excluded(slot, exclude) result(skip)
        integer, intent(in) :: slot
        integer, intent(in) :: exclude(:)
        logical :: skip

        integer :: k

        skip = .false.
        do k = 1, size(exclude)
            if (exclude(k) == slot) then
                skip = .true.
                return
            end if
        end do
    end function slot_excluded

    ! Strahl gegen genau den Körper auf Platz slot (ab 1): dieselben Formroutinen und dieselbe Innenregel wie
    ! raycast, ohne Gitter, ohne andere Körper und ohne Trefferliste. Geschlossene Formen liefern aus dem Inneren
    ! keinen Treffer (auch keinen Austritt); ein Treffer genau an der Endgrenze zählt. Netze gehen über ihren
    ! Dreiecksbaum, geführte Netze stehen vorher an ihrer Entity. Die Welt ändert sich nicht.
    module function raycast_body(self, px, py, pz, scale, alive, slot, origin, direction, max_distance, yaw) result(hit)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        integer, intent(in) :: slot
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        real(c_float), intent(in), optional :: yaw
        type(ray_hit) :: hit

        real(c_float) :: unit(3), relative(3), distance, normal(3), place(3)
        logical :: struck
        integer :: triangle

        if (slot < 1 .or. slot > size(px) .or. slot > size(alive)) return
        if (.not. alive(slot)) return
        if (slot > size(self%kind)) return
        if (self%kind(slot) == BODY_NONE) return
        if (norm2(direction) < 1.0e-6_c_float) return
        unit = direction / norm2(direction)
        if (present(yaw)) then
            ! Direkt über FFI geschriebene Drehungen erreichen die Physik sonst erst mit dem nächsten gewöhnlichen
            ! Strahl; hier gilt der Stand des Aufrufs.
            if (transfer(self%yaw(slot), 0_c_int32_t) /= transfer(yaw, 0_c_int32_t)) self%yaw(slot) = yaw
        end if
        if (self%led_mesh_count > 0) call follow_meshes(self, px, py, pz, scale)

        if (self%shape(slot) == SHAPE_MESH) then
            call self%meshes(self%mesh_index(slot))%raycast(origin, unit, max_distance, struck, distance, normal, hit%back, &
                                                            triangle)
            if (.not. struck) return
            hit%surface = self%surface(slot)
            if (triangle > 0) then
                hit%part = self%meshes(self%mesh_index(slot))%part_of(triangle)
                if (hit%part > 0) hit%surface = self%meshes(self%mesh_index(slot))%surface_of(hit%part, hit%surface)
            end if
        else
            ! Die Formroutinen selbst lehnen einen Beginn in der Form ab (wie raycast); keine zweite Innenregel.
            place = [px(slot), py(slot), pz(slot)]
            ! Formversatz (bodies_offsets.f90): die Mitte der Form; ohne Versatz der Ort selbst.
            if (self%offset_count > 0) then
                if (self%shifted(slot)) place = self%center_of(slot, place, self%yaw(slot), scale(slot))
            end if
            relative = origin - place
            call form_ray(self, slot, relative, unit, scale(slot), struck, distance, normal)
            if (.not. struck) return
            hit%surface = self%surface(slot)
        end if
        ! Jenseits der Reichweite ein leerer Treffer: Untergrund, Teil und Rückseite sind oben schon gesetzt.
        if (distance > max_distance) then
            hit = ray_hit()
            return
        end if
        hit%entity = slot - 1
        hit%distance = distance
        hit%point = origin + distance * unit
        hit%normal = normal
    end function raycast_body

    ! Alle Durchgänge eines Strahls durch Körper innerhalb von max_distance, nach der Entfernung des Treffers
    ! geordnet (bei gleicher Entfernung der kleinere Platz zuerst): für Durchschlag. count ist ihre Zahl; es passen
    ! so viele, wie passes lang ist, darüber bleiben die nächsten. ignore wie bei raycast.
    ! - Geschlossene Formen (Kugel, Kapsel, Quader, auch gedreht): ein Durchgang mit dem Treffer am Eintritt, genau
    !   dem von raycast, und der Dicke bis zum Austritt. Der Austritt ist der Eintritt des Gegenstrahls von jenseits
    !   der Form: dieselbe Rechnung wie der Eintritt, keine zweite Geometrie. Beginnt der Strahl in der Form, gibt es
    !   einen Durchgang am Austritt mit back und ohne Dicke (raycast übergeht die Form dann).
    ! - Netze: je von vorn getroffenem Dreieck ein Durchgang; ist der nächste Treffer desselben Netzes eines von
    !   hinten, ist er der Austritt und gibt die Dicke, sonst bleibt sie unbestimmt (eine einzelne Fläche, eine
    !   offene Hülle, zwei Hüllen ineinander). Ein Treffer von hinten ohne Eintritt davor ist ein Durchgang mit back.
    !   Zwei Treffer derselben Seite im Abstand unter SAME_HIT sind einer (die gemeinsame Kante zweier Dreiecke).
    !   In großer Entfernung wächst die Grenze um die Stellen, die der Abstand als c_float noch hergibt
    !   (einige epsilon mal dem Abstand): Zwei Dreiecke derselben Kante rechnen sonst bei 2 km 1,2e-4 auseinander.
    module subroutine raycast_all_linear(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                  count, static_only, exclude, visible_only)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        type(ray_pass), intent(inout) :: passes(:)
        integer, intent(out) :: count
        logical, intent(in), optional :: static_only
        integer, intent(in), optional :: exclude(:)
        logical, intent(in), optional :: visible_only

        ! So viele Dreiecke eines Netzes zählen je Strahl.
        integer, parameter :: MESH_HITS = 64
        real(c_float), parameter :: SAME_HIT = 1.0e-4_c_float
        real(c_float) :: unit(3), relative(3), reach, along, enter, leave, beyond, back_way, normal(3), out_normal(3), place(3)
        real(c_float) :: ways(MESH_HITS), normals(3, MESH_HITS), thickness
        logical :: backs(MESH_HITS), entered, left, inside, mesh_overflow
        integer :: k, slot, found, kept, i, triangles(MESH_HITS)

        count = 0
        if (norm2(direction) < 1.0e-6_c_float) return
        unit = direction / norm2(direction)
        if (self%dirty) call self%refresh(alive, px, py, pz)

        do k = 1, self%dynamic_count + self%static_count
            if (k <= self%dynamic_count) then
                slot = self%dynamic_list(k)
            else
                slot = self%static_list(k - self%dynamic_count)
                if (self%kind(slot) == BODY_DYNAMIC) cycle
            end if
            if (slot == ignore .or. slot > size(px)) cycle
            if (present(exclude)) then
                if (slot_excluded(slot, exclude)) cycle
            end if
            if (present(visible_only)) then
                if (visible_only .and. .not. self%filters(slot)%query_visible) cycle
            end if
            if (present(static_only)) then
                if (static_only .and. self%kind(slot) /= BODY_STATIC) cycle
            end if
            if (self%shape(slot) == SHAPE_MESH) then
                call self%meshes(self%mesh_index(slot))%raycast_all(origin, unit, max_distance, ways, normals, backs, found, triangles, mesh_overflow)
                if (mesh_overflow) then
                    call self%diagnostics%overflow(LIMIT_MESH_RAYS)
                    call limit_miss("Netz-Strahldreiecke", 1, MESH_HITS)
                end if
                ! Doppelte an gemeinsamen Kanten herausnehmen.
                kept = 0
                do i = 1, found
                    if (kept > 0) then
                        if ((backs(i) .eqv. backs(kept)) .and. &
                            ways(i) - ways(kept) < SAME_HIT + 4.0_c_float * epsilon(ways(i)) * ways(i)) cycle
                    end if
                    kept = kept + 1
                    ways(kept) = ways(i)
                    normals(:, kept) = normals(:, i)
                    backs(kept) = backs(i)
                    triangles(kept) = triangles(i)
                end do
                i = 1
                do while (i <= kept)
                    thickness = -1.0_c_float
                    if (.not. backs(i) .and. i < kept) then
                        if (backs(i + 1)) thickness = ways(i + 1) - ways(i)
                    end if
                    call note_pass(ways(i), normals(:, i), backs(i), thickness, triangles(i))
                    ! Der Austritt gehört zu diesem Durchgang.
                    if (thickness >= 0.0_c_float) i = i + 1
                    i = i + 1
                end do
                cycle
            end if

            place = [px(slot), py(slot), pz(slot)]
            ! Formversatz (bodies_offsets.f90): die Mitte der Form; ohne Versatz der Ort selbst.
            if (self%offset_count > 0) then
                if (self%shifted(slot)) place = self%center_of(slot, place, self%yaw(slot), scale(slot))
            end if
            relative = origin - place
            ! Die Form liegt in der Kugel mit diesem Radius um ihren Mittelpunkt: grob vorab.
            select case (self%shape(slot))
            case (SHAPE_SPHERE)
                reach = self%half(1, slot) * scale(slot)
            case (SHAPE_CAPSULE)
                reach = (self%half(1, slot) + self%half(2, slot)) * scale(slot)
            case default
                reach = norm2(self%half(:, slot)) * scale(slot)
            end select
            along = -dot_product(relative, unit)
            if (along + 1.01_c_float * reach < 0.0_c_float .or. along - 1.01_c_float * reach > max_distance) cycle
            call form_ray(self, slot, relative, unit, scale(slot), entered, enter, normal)
            ! ray_capsule lehnt Treffer aus dem Inneren einer Kapsel selbst ab. Die Abfrage für Kapseln bleibt trotzdem
            ! (dieselbe Rechnung in anderer Reihenfolge, am Rand kann sie anders runden).
            inside = .false.
            if (.not. entered .or. self%shape(slot) == SHAPE_CAPSULE) inside = inside_form(self, slot, relative, scale(slot))
            if (.not. entered .and. .not. inside) cycle
            beyond = along + reach + 1.0_c_float
            call form_ray(self, slot, relative + beyond * unit, -unit, scale(slot), left, back_way, out_normal)
            leave = beyond - back_way
            if (inside) then
                if (.not. left .or. leave < 0.0_c_float .or. leave > max_distance) cycle
                call note_pass(leave, -out_normal, .true., -1.0_c_float)
            else
                if (enter > max_distance) cycle
                ! Ein streifender Strahl, dessen Gegenstrahl knapp vorbeigeht: Dicke 0.
                thickness = 0.0_c_float
                if (left) thickness = max(leave - enter, 0.0_c_float)
                call note_pass(enter, normal, .false., thickness)
            end if
        end do

    contains

        ! Trägt einen Durchgang des Körpers slot an seinem Platz in der Ordnung ein; ist die Liste voll, fällt der
        ! fernste heraus.
        subroutine note_pass(distance, facing, behind, depth, triangle)
            real(c_float), intent(in) :: distance, facing(3), depth
            logical, intent(in) :: behind
            integer, intent(in), optional :: triangle

            integer :: place

            if (count == size(passes)) call self%diagnostics%overflow(LIMIT_RAYS)
            if (size(passes) == 0) return
            if (count == size(passes)) call limit_miss("Körper-Strahltreffer", 1, size(passes))
            place = min(count + 1, size(passes))
            if (place == count) then
                if (.not. earlier(distance, count)) return
            end if
            do while (place > 1)
                if (.not. earlier(distance, place - 1)) exit
                passes(place) = passes(place - 1)
                place = place - 1
            end do
            passes(place)%entity = slot - 1
            passes(place)%distance = distance
            passes(place)%point = origin + distance * unit
            passes(place)%normal = facing
            passes(place)%back = behind
            passes(place)%part = 0
            if (present(triangle)) passes(place)%part = self%meshes(self%mesh_index(slot))%part_of(triangle)
            passes(place)%surface = self%surface(slot)
            if (passes(place)%part > 0) passes(place)%surface = &
                self%meshes(self%mesh_index(slot))%surface_of(passes(place)%part, self%surface(slot))
            passes(place)%thickness = depth
            count = min(count + 1, size(passes))
        end subroutine note_pass

        ! Ob ein neuer Durchgang des Körpers slot in der Entfernung distance vor dem auf dem Platz other steht:
        ! näher, bei gleicher Entfernung der kleinere Platz; Durchgänge desselben Körpers bleiben in der Folge, in
        ! der sie kamen.
        function earlier(distance, other) result(before)
            real(c_float), intent(in) :: distance
            integer, intent(in) :: other
            logical :: before

            if (distance /= passes(other)%distance) then
                before = distance < passes(other)%distance
            else
                before = slot - 1 < passes(other)%entity
            end if
        end function earlier
    end subroutine raycast_all_linear

    ! Gleiche Trefferrechnung über die Kandidaten; der lineare Weg behält seinen eigenen Schleifenrumpf: Ein gemeinsamer
    ! könnte im Profil release die Zusammenfassung von Multiplikation und Addition ändern.
    module subroutine raycast_all_filtered(self, px, py, pz, scale, alive, origin, direction, max_distance, ignore, passes, &
                                  count, static_only, among, exclude, visible_only)
        class(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: px(:), py(:), pz(:), scale(:)
        logical, contiguous, intent(in) :: alive(:)
        real(c_float), intent(in) :: origin(3), direction(3), max_distance
        integer, intent(in) :: ignore
        type(ray_pass), intent(inout) :: passes(:)
        integer, intent(out) :: count
        logical, intent(in), optional :: static_only
        integer, intent(in) :: among(:)
        integer, intent(in), optional :: exclude(:)
        logical, intent(in), optional :: visible_only

        ! So viele Dreiecke eines Netzes zählen je Strahl.
        integer, parameter :: MESH_HITS = 64
        real(c_float), parameter :: SAME_HIT = 1.0e-4_c_float
        real(c_float) :: unit(3), relative(3), reach, along, enter, leave, beyond, back_way, normal(3), out_normal(3), place(3)
        real(c_float) :: ways(MESH_HITS), normals(3, MESH_HITS), thickness
        logical :: backs(MESH_HITS), entered, left, inside, mesh_overflow
        integer :: k, slot, found, kept, i, triangles(MESH_HITS), total

        count = 0
        if (norm2(direction) < 1.0e-6_c_float) return
        unit = direction / norm2(direction)
        if (self%dirty) call self%refresh(alive, px, py, pz)

        total = size(among)
        do k = 1, total
            slot = among(k)
            if (slot == ignore .or. slot > size(px)) cycle
            if (present(exclude)) then
                if (slot_excluded(slot, exclude)) cycle
            end if
            if (present(visible_only)) then
                if (visible_only .and. .not. self%filters(slot)%query_visible) cycle
            end if
            if (present(static_only)) then
                if (static_only .and. self%kind(slot) /= BODY_STATIC) cycle
            end if
            if (self%shape(slot) == SHAPE_MESH) then
                call self%meshes(self%mesh_index(slot))%raycast_all(origin, unit, max_distance, ways, normals, backs, found, triangles, mesh_overflow)
                if (mesh_overflow) then
                    call self%diagnostics%overflow(LIMIT_MESH_RAYS)
                    call limit_miss("Netz-Strahldreiecke", 1, MESH_HITS)
                end if
                ! Doppelte an gemeinsamen Kanten herausnehmen.
                kept = 0
                do i = 1, found
                    if (kept > 0) then
                        if ((backs(i) .eqv. backs(kept)) .and. &
                            ways(i) - ways(kept) < SAME_HIT + 4.0_c_float * epsilon(ways(i)) * ways(i)) cycle
                    end if
                    kept = kept + 1
                    ways(kept) = ways(i)
                    normals(:, kept) = normals(:, i)
                    backs(kept) = backs(i)
                    triangles(kept) = triangles(i)
                end do
                i = 1
                do while (i <= kept)
                    thickness = -1.0_c_float
                    if (.not. backs(i) .and. i < kept) then
                        if (backs(i + 1)) thickness = ways(i + 1) - ways(i)
                    end if
                    call note_pass(ways(i), normals(:, i), backs(i), thickness, triangles(i))
                    ! Der Austritt gehört zu diesem Durchgang.
                    if (thickness >= 0.0_c_float) i = i + 1
                    i = i + 1
                end do
                cycle
            end if

            place = [px(slot), py(slot), pz(slot)]
            ! Formversatz (bodies_offsets.f90): die Mitte der Form; ohne Versatz der Ort selbst.
            if (self%offset_count > 0) then
                if (self%shifted(slot)) place = self%center_of(slot, place, self%yaw(slot), scale(slot))
            end if
            relative = origin - place
            ! Die Form liegt in der Kugel mit diesem Radius um ihren Mittelpunkt: grob vorab.
            select case (self%shape(slot))
            case (SHAPE_SPHERE)
                reach = self%half(1, slot) * scale(slot)
            case (SHAPE_CAPSULE)
                reach = (self%half(1, slot) + self%half(2, slot)) * scale(slot)
            case default
                reach = norm2(self%half(:, slot)) * scale(slot)
            end select
            along = -dot_product(relative, unit)
            if (along + 1.01_c_float * reach < 0.0_c_float .or. along - 1.01_c_float * reach > max_distance) cycle
            call form_ray(self, slot, relative, unit, scale(slot), entered, enter, normal)
            ! ray_capsule lehnt Treffer aus dem Inneren einer Kapsel selbst ab. Die Abfrage für Kapseln bleibt trotzdem
            ! (dieselbe Rechnung in anderer Reihenfolge, am Rand kann sie anders runden).
            inside = .false.
            if (.not. entered .or. self%shape(slot) == SHAPE_CAPSULE) inside = inside_form(self, slot, relative, scale(slot))
            if (.not. entered .and. .not. inside) cycle
            beyond = along + reach + 1.0_c_float
            call form_ray(self, slot, relative + beyond * unit, -unit, scale(slot), left, back_way, out_normal)
            leave = beyond - back_way
            if (inside) then
                if (.not. left .or. leave < 0.0_c_float .or. leave > max_distance) cycle
                call note_pass(leave, -out_normal, .true., -1.0_c_float)
            else
                if (enter > max_distance) cycle
                ! Ein streifender Strahl, dessen Gegenstrahl knapp vorbeigeht: Dicke 0.
                thickness = 0.0_c_float
                if (left) thickness = max(leave - enter, 0.0_c_float)
                call note_pass(enter, normal, .false., thickness)
            end if
        end do

    contains

        ! Trägt einen Durchgang des Körpers slot an seinem Platz in der Ordnung ein; ist die Liste voll, fällt der
        ! fernste heraus.
        subroutine note_pass(distance, facing, behind, depth, triangle)
            real(c_float), intent(in) :: distance, facing(3), depth
            logical, intent(in) :: behind
            integer, intent(in), optional :: triangle

            integer :: place

            if (count == size(passes)) call self%diagnostics%overflow(LIMIT_RAYS)
            if (size(passes) == 0) return
            if (count == size(passes)) call limit_miss("Körper-Strahltreffer", 1, size(passes))
            place = min(count + 1, size(passes))
            if (place == count) then
                if (.not. earlier(distance, count)) return
            end if
            do while (place > 1)
                if (.not. earlier(distance, place - 1)) exit
                passes(place) = passes(place - 1)
                place = place - 1
            end do
            passes(place)%entity = slot - 1
            passes(place)%distance = distance
            passes(place)%point = origin + distance * unit
            passes(place)%normal = facing
            passes(place)%back = behind
            passes(place)%part = 0
            if (present(triangle)) passes(place)%part = self%meshes(self%mesh_index(slot))%part_of(triangle)
            passes(place)%surface = self%surface(slot)
            if (passes(place)%part > 0) passes(place)%surface = &
                self%meshes(self%mesh_index(slot))%surface_of(passes(place)%part, self%surface(slot))
            passes(place)%thickness = depth
            count = min(count + 1, size(passes))
        end subroutine note_pass

        ! Ob ein neuer Durchgang des Körpers slot in der Entfernung distance vor dem auf dem Platz other steht:
        ! näher, bei gleicher Entfernung der kleinere Platz; Durchgänge desselben Körpers bleiben in der Folge, in
        ! der sie kamen.
        function earlier(distance, other) result(before)
            real(c_float), intent(in) :: distance
            integer, intent(in) :: other
            logical :: before

            if (distance /= passes(other)%distance) then
                before = distance < passes(other)%distance
            else
                before = slot - 1 < passes(other)%entity
            end if
        end function earlier
    end subroutine raycast_all_filtered

end submodule bodies_contacts
