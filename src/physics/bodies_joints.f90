! Körperwelt, dritter Teil: Gelenke. Ein Kugelgelenk hält einen Punkt zweier Körper zusammen (Kette, Pendel,
! Abrissbirne), ein Scharnier dazu eine Achse (Klappe, Tür, Rad), ein Kegelgelenk hält den Punkt und lässt die Achse des
! ersten Körpers nur in einem Kegel des zweiten schwenken und sich nur begrenzt um sich selbst drehen (Schulter, Hüfte,
! Hals). Der zweite Körper kann die Welt sein. Gelöst wird wie bei Berührungen mit Stößen auf die Geschwindigkeit. Jedes
! Gelenk merkt sich, was es im Teilschritt getragen hat. Der Durchgang 0 bringt das für alle Gelenke auf, bevor eines
! auflöst: Sonst sieht das oberste Glied einer Kette die Last noch nicht, die unter ihm hängt, und die vier Durchgänge
! reichen nicht, sie von unten nach oben durchzureichen (eine schwere Last dehnte so die Kette). Gelöst wird je
! Teilschritt zweimal: vor dem Bewegen der Körper mit der Schwerkraft, die gleich dazukommt (so bewegt sich, was hängt,
! gleich entlang seiner Bahn, statt erst zu fallen und zurückgeholt zu werden), und nach dem Bewegen zusammen mit den
! Berührungen. Nur danach zu lösen, an der Lage nach dem Bewegen, kostete ein Pendel von einem Meter in jeder
! Halbschwingung 4 Prozent seines Ausschlags. Das gilt für alles, was frei hängt oder fällt. Liegt ein Glied eines
! Verbunds auf (Körper, die Gelenke verbinden; mark_late in bodies), läuft der Teilschritt für den ganzen Verbund in
! anderer Reihenfolge: bewegen mit der Geschwindigkeit, die der Löser am Ende des vorigen Teilschritts gefunden hat,
! dann die Schwerkraft, dann auflösen (Durchgang 0 der Berührungen, Durchgang 0 und Runden dieser Gelenke, dann beide im
! Wechsel). In der gewöhnlichen Reihenfolge fiele auch ein solcher Verbund erst um 0,68 mm und würde danach
! zurückgeholt, und zwar auf zwei Wegen, die nicht zusammenpassen: Aufliegende Glieder höbe das Auseinanderschieben an,
! ohne zu drehen; die übrigen holte settle_joints an ihren Gelenken zurück und drehte dabei beide Körper um ihre
! Schwerpunkte, ohne dass Geschwindigkeit entstünde. Das aufliegende Glied drehte der Löser im nächsten Teilschritt als
! echte Bewegung um seinen Auflagepunkt zurück, mit Haftreibung am Boden: Die Lage bliebe, der Schwerpunkt wanderte, je
! Teilschritt um Höhe mal Winkel, und eine liegende Gliederpuppe kröche mit 2 bis 15 cm/s ohne Ende. In dieser
! Reihenfolge bewegt sich in Ruhe nichts, und weder Auseinanderschieben noch Ausgleich haben zu tun. Für Pendel taugt
! sie nicht (ein Kegelpendel gewänne damit ein Prozent Energie in fünf Sekunden), deshalb beide. Die Durchgänge laufen
! abwechselnd vorwärts und rückwärts über die Gelenke. Liegen die Ankerpunkte auseinander, rückt settle_joints sie am
! Ende des Teilschritts auf Lageebene zusammen. Drehstöße der Grenzen und der Reibung wirken zusammen mit dem Stoß am
! Punkt, der den Punkt dabei hält (twist_by): Für sich aufgebracht nähme der Punkt im nächsten Durchgang den größten
! Teil wieder zurück (ein Stab am Ende aufgehängt: drei Viertel).
submodule (bodies) bodies_joints
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float)

contains

    ! Verbindet den Körper auf dem Platz a mit dem auf dem Platz b (0: mit der Welt) am Punkt anchor der Welt; für
    ! ein Scharnier ist axis seine Achse in der Welt. center_a und center_b sind die Orte der beiden Körper.
    ! Liefert die Nummer des Gelenks oder 0, wenn a kein beweglicher Körper ist oder kein Platz mehr frei.
    module function add_joint(self, kind, a, b, center_a, center_b, anchor, axis) result(joint)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: kind, a, b
        real(c_float), intent(in) :: center_a(3), center_b(3), anchor(3), axis(3)
        integer :: joint

        real(c_float) :: unit(3), mark(3)
        integer :: i

        joint = 0
        if (kind /= JOINT_BALL .and. kind /= JOINT_HINGE .and. kind /= JOINT_CONE) return
        if (self%kind(a) /= BODY_DYNAMIC .or. a == b) return
        if (b > 0) then
            if (self%kind(b) == BODY_NONE) return
        end if
        do i = 1, JOINT_CAPACITY
            if (self%joint_kind(i) == JOINT_NONE) then
                joint = i
                exit
            end if
        end do
        if (joint == 0) then
            call self%diagnostics%overflow(LIMIT_JOINTS)
            return
        end if
        self%joint_count = max(self%joint_count, joint)
        unit = [0.0_c_float, 1.0_c_float, 0.0_c_float]
        if (norm2(axis) > 1.0e-6_c_float) unit = axis / norm2(axis)
        ! Eine Richtung quer zur Achse, an der sich später der Winkel messen lässt; noch ohne Anschlag.
        mark = cross_product(unit, merge([1.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                                         abs(unit(1)) < 0.7_c_float))
        mark = mark / norm2(mark)
        self%joint_low(joint) = 1.0_c_float
        self%joint_high(joint) = -1.0_c_float
        self%joint_rest(joint) = 0.0_c_float
        self%joint_stiffness(joint) = 0.0_c_float
        self%joint_damping(joint) = 0.0_c_float
        self%joint_speed(joint) = 0.0_c_float
        self%joint_torque(joint) = 0.0_c_float
        self%joint_swing(joint) = PI
        self%joint_friction(joint) = 0.0_c_float
        self%joint_kept(:, joint) = 0.0_c_float
        self%joint_kept_turn(:, joint) = 0.0_c_float
        self%joint_kept_limit(:, joint) = 0.0_c_float
        self%joint_rub(:, joint) = 0.0_c_float
        self%joint_mark_a(:, joint) = matmul(transpose(orientation(self, a)), mark)
        self%joint_mark_b(:, joint) = mark
        if (b > 0) self%joint_mark_b(:, joint) = matmul(transpose(orientation(self, b)), mark)
        self%joint_kind(joint) = kind
        self%joint_a(joint) = a
        self%joint_b(joint) = b
        self%joint_at_a(:, joint) = matmul(transpose(orientation(self, a)), anchor - center_a)
        self%joint_axis_a(:, joint) = matmul(transpose(orientation(self, a)), unit)
        if (b > 0) then
            self%joint_at_b(:, joint) = matmul(transpose(orientation(self, b)), anchor - center_b)
            self%joint_axis_b(:, joint) = matmul(transpose(orientation(self, b)), unit)
            self%jointed(b) = .true.
            self%wake(b) = .true.
        else
            self%joint_at_b(:, joint) = anchor
            self%joint_axis_b(:, joint) = unit
        end if
        self%joint_cone_b(:, joint) = self%joint_axis_b(:, joint)
        self%joint_mark_c(:, joint) = self%joint_mark_b(:, joint)
        self%jointed(a) = .true.
        self%wake(a) = .true.
    end function add_joint

    module subroutine remove_joint(self, joint)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint

        integer :: i, a, b

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) == JOINT_NONE) return
        a = self%joint_a(joint)
        b = self%joint_b(joint)
        self%joint_kind(joint) = JOINT_NONE
        ! Was daran hing, fällt vielleicht: wecken, und nachsehen, ob die beiden noch an anderen Gelenken hängen.
        self%jointed(a) = .false.
        self%wake(a) = .true.
        if (b > 0) then
            self%jointed(b) = .false.
            self%wake(b) = .true.
        end if
        do i = 1, self%joint_count
            if (self%joint_kind(i) == JOINT_NONE) cycle
            if (self%joint_a(i) == a .or. self%joint_b(i) == a) self%jointed(a) = .true.
            if (b > 0 .and. (self%joint_a(i) == b .or. self%joint_b(i) == b)) self%jointed(b) = .true.
        end do
        do while (self%joint_count > 0)
            if (self%joint_kind(self%joint_count) /= JOINT_NONE) exit
            self%joint_count = self%joint_count - 1
        end do
    end subroutine remove_joint

    ! Anschläge für ein Scharnier: Der erste Körper dreht sich gegen den zweiten (oder die Welt) um die Achse nur
    ! zwischen low und high (Bogenmaß, gegen den Uhrzeigersinn um die Achse gesehen; 0 ist die Lage beim Anlegen).
    ! Mit low größer als high gibt es keinen Anschlag.
    module subroutine limit_joint(self, joint, low, high)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint
        real(c_float), intent(in) :: low, high

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) /= JOINT_HINGE) return
        self%joint_low(joint) = low
        self%joint_high(joint) = high
        self%wake(self%joint_a(joint)) = .true.
    end subroutine limit_joint

    ! Feder für ein Scharnier: zieht den ersten Körper zum Winkel rest (Bogenmaß, 0 ist die Lage beim Anlegen) mit
    ! der Härte stiffness (Drehmoment je Bogenmaß Auslenkung) und bremst mit damping (Drehmoment je Bogenmaß pro
    ! Sekunde). Beides 0: keine Feder.
    module subroutine spring_joint(self, joint, rest, stiffness, damping)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint
        real(c_float), intent(in) :: rest, stiffness, damping

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) /= JOINT_HINGE) return
        self%joint_rest(joint) = rest
        self%joint_stiffness(joint) = max(stiffness, 0.0_c_float)
        self%joint_damping(joint) = max(damping, 0.0_c_float)
        self%wake(self%joint_a(joint)) = .true.
    end subroutine spring_joint

    ! Antrieb für ein Scharnier: dreht den ersten Körper gegen den zweiten mit speed (Bogenmaß pro Sekunde) und
    ! höchstens dem Drehmoment torque. torque 0: kein Antrieb.
    module subroutine drive_joint(self, joint, speed, torque)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint
        real(c_float), intent(in) :: speed, torque

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) /= JOINT_HINGE) return
        self%joint_speed(joint) = speed
        self%joint_torque(joint) = max(torque, 0.0_c_float)
        self%wake(self%joint_a(joint)) = .true.
    end subroutine drive_joint

    ! Grenzen für ein Kegelgelenk (Bogenmaß): Die Achse des ersten Körpers schwenkt höchstens swing von der
    ! Kegelachse des zweiten weg (ab Pi: ohne Grenze), und er dreht sich um die eigene Achse höchstens twist nach
    ! beiden Seiten aus der Lage beim Anlegen (unter 0 oder ab Pi: ohne Grenze). Die Kegelachse ist die Achse vom
    ! Anlegen, im Raum des zweiten Körpers erst um dessen x-Achse um tilt_x, dann um dessen z-Achse um tilt_z
    ! gekippt (eine Schulter schwingt nach vorn weiter als nach hinten).
    module subroutine cone_joint(self, joint, swing, twist, tilt_x, tilt_z)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint
        real(c_float), intent(in) :: swing, twist, tilt_x, tilt_z

        real(c_float) :: axis(3), tilted(3)

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) /= JOINT_CONE) return
        self%joint_swing(joint) = min(max(swing, 0.0_c_float), PI)
        self%joint_low(joint) = 1.0_c_float
        self%joint_high(joint) = -1.0_c_float
        if (twist >= 0.0_c_float .and. twist < PI) then
            self%joint_low(joint) = -twist
            self%joint_high(joint) = twist
        end if
        axis = self%joint_axis_b(:, joint)
        tilted = [axis(1), cos(tilt_x) * axis(2) - sin(tilt_x) * axis(3), sin(tilt_x) * axis(2) + cos(tilt_x) * axis(3)]
        self%joint_cone_b(:, joint) = [cos(tilt_z) * tilted(1) - sin(tilt_z) * tilted(2), &
                                       sin(tilt_z) * tilted(1) + cos(tilt_z) * tilted(2), tilted(3)]
        self%joint_mark_c(:, joint) = swung_along(self%joint_mark_b(:, joint), axis, self%joint_cone_b(:, joint))
        self%joint_kept_limit(:, joint) = 0.0_c_float
        self%wake(self%joint_a(joint)) = .true.
    end subroutine cone_joint

    ! Reibung für ein Gelenk gleich welcher Art: bremst die Drehung der beiden Körper gegeneinander mit höchstens
    ! dem Drehmoment torque, bis sie steht. 0: keine Reibung.
    module subroutine rub_joint(self, joint, torque)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint
        real(c_float), intent(in) :: torque

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) == JOINT_NONE) return
        self%joint_friction(joint) = max(torque, 0.0_c_float)
        self%wake(self%joint_a(joint)) = .true.
    end subroutine rub_joint

    ! Bezieht die Grenzen eines Gelenks auf eine andere Lage als die beim Anlegen: relative führt eine Richtung aus
    ! dem Raum des ersten Körpers in den des zweiten (ohne zweiten: in die Welt), so wie beide in der Bezugslage
    ! zueinander stehen (die Ruhelage eines Gerüsts, während das Gelenk mitten in einer Bewegung entsteht). Der
    ! Winkel 0 der Anschläge und der Verdrehung und die Kegelachse gelten danach für diese Lage; ein Scharnier
    ! zieht seine Achsen dorthin, wo sie in ihr lägen. Die Ankerpunkte bleiben. Eine gekippte Kegelachse
    ! (cone_joint) ist danach neu zu setzen.
    module subroutine refer_joint(self, joint, relative)
        class(body_world), intent(inout) :: self
        integer, intent(in) :: joint
        real(c_float), intent(in) :: relative(3, 3)

        if (joint < 1 .or. joint > JOINT_CAPACITY) return
        if (self%joint_kind(joint) == JOINT_NONE) return
        self%joint_axis_b(:, joint) = matmul(relative, self%joint_axis_a(:, joint))
        self%joint_mark_b(:, joint) = matmul(relative, self%joint_mark_a(:, joint))
        self%joint_cone_b(:, joint) = self%joint_axis_b(:, joint)
        self%joint_mark_c(:, joint) = self%joint_mark_b(:, joint)
        self%joint_kept_turn(:, joint) = 0.0_c_float
        self%joint_kept_limit(:, joint) = 0.0_c_float
        self%wake(self%joint_a(joint)) = .true.
    end subroutine refer_joint

    ! Ob ein Gelenk die Körper auf den Plätzen a und b verbindet.
    pure module function connected(self, a, b) result(linked)
        type(body_world), intent(in) :: self
        integer, intent(in) :: a, b
        logical :: linked

        integer :: i

        linked = .false.
        do i = 1, self%joint_count
            if (self%joint_kind(i) == JOINT_NONE) cycle
            if ((self%joint_a(i) == a .and. self%joint_b(i) == b) .or. (self%joint_a(i) == b .and. self%joint_b(i) == a)) then
                linked = .true.
                return
            end if
        end do
    end function connected

    ! Ein Durchgang über alle Gelenke, der Reihe nach: gerade Durchgänge vorwärts, ungerade rückwärts.
    ! pass: 0 bringt nur auf, was jedes Gelenk im vorigen Teilschritt getragen hat; ab 1 wird aufgelöst.
    ! ahead: ein Durchgang vor dem Bewegen der Körper. Er rechnet mit der Geschwindigkeit, die jeder Körper nach
    ! der Schwerkraft dieses Teilschritts hätte, und löst an der Lage, von der aus bewegt wird. Feder und Antrieb
    ! wirken einmal je Teilschritt, im ersten Durchgang nach dem Bewegen.
    ! which: JOINTS_EARLY löst nur die Gelenke zwischen Körpern, die erst fallen und dann aufgelöst werden,
    ! JOINTS_LATE nur die an Körpern, die aufliegen (late; mit ahead sind das ihre Runden nach dem Bewegen, vor den
    ! Durchgängen mit den Berührungen: Ihre Schwerkraft steckt dann schon in der Geschwindigkeit), JOINTS_ALL alle.
    module subroutine solve_joints(self, scale, pass, ahead, which)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(in) :: scale(:)
        integer, intent(in) :: pass, which
        logical, intent(in) :: ahead

        real(c_float) :: weight_a, weight_b, inertia_a(3, 3), inertia_b(3, 3), axes_a(3, 3), axes_b(3, 3)
        real(c_float) :: arm_a(3), arm_b(3), velocity_a(3), velocity_b(3), spin_a(3), spin_b(3)
        real(c_float) :: drift(3), response(3, 3), settled(3, 3), turning(3, 3), impulse(3), pull, length, carried
        real(c_float) :: axis_a(3), axis_b(3), twist(3), side(3, 2), share, amount, angle, rate
        real(c_float) :: cone(3), around(3), bend, rub(3), cap, coming_a(3), coming_b(3)
        integer :: joint, a, b, k, visit
        logical :: moves_a, moves_b, sprung, driven, bounded, first, warm, fresh, resting

        first = pass == 1 .and. .not. ahead
        warm = pass == 0
        ! Lage und Trägheit der Körper ändern sich zwischen den Durchgängen einer Folge nicht (vor dem Bewegen
        ! bewegt sich nichts, danach schieben die Berührungen nur, ohne zu drehen): Was allein davon abhängt, wird
        ! im ersten Durchgang der Folge gerechnet und für die übrigen gemerkt (joint_frame). Sonst wäre das der
        ! größte Teil der Rechenzeit der Gelenke.
        fresh = warm .or. first
        ! Der gemerkte Stoß gilt für die Länge des Teilschritts, in dem er entstand.
        carried = 1.0_c_float
        if (self%joint_kept_h > 0.0_c_float) carried = self%step_h / self%joint_kept_h
        do visit = 1, self%joint_count
            joint = merge(visit, self%joint_count + 1 - visit, mod(pass, 2) == 0)
            if (self%joint_kind(joint) == JOINT_NONE) cycle
            a = self%joint_a(joint)
            b = self%joint_b(joint)
            moves_a = movable(self, a)
            moves_b = .false.
            if (b > 0) moves_b = movable(self, b)
            ! Schlafen beide, bleibt gemerkt, was das Gelenk trug: Beim Aufwachen hängt die Last noch daran, und
            ! ohne das sackte eine Kette bei jedem Nachsehen der Schlafenden ein Stück durch.
            if (.not. (moves_a .or. moves_b)) cycle
            ! Nur die Gelenke, nach denen gefragt ist: Eines gilt als aufliegend, wenn einer seiner Körper es tut.
            resting = self%late(a)
            if (b > 0) resting = resting .or. self%late(b)
            if ((which == JOINTS_EARLY .and. resting) .or. (which == JOINTS_LATE .and. .not. resting)) cycle
            ! Bewegt sich der eine, wacht der andere auf: Sonst hinge ein Pendel an einem Schlafenden wie an der Wand.
            if (b > 0) then
                if (moves_a .and. self%asleep(b)) then
                    if (speed_of(a) > WAKE_SPEED) self%wake(b) = .true.
                end if
                if (moves_b .and. self%asleep(a)) then
                    if (speed_of(b) > WAKE_SPEED) self%wake(a) = .true.
                end if
            end if

            if (self%diagnostics%enabled) then
                if (pass > 0) self%diagnostics%counters(DIAG_JOINT_ROUNDS) = &
                    self%diagnostics%counters(DIAG_JOINT_ROUNDS) + 1_int64
            end if
            weight_a = merge(self%inverse_mass(a), 0.0_c_float, moves_a)
            if (fresh) then
                inertia_a = 0.0_c_float
                if (moves_a .and. rigid(self, a)) inertia_a = world_inertia(self, a, scale(a))
                axes_a = orientation(self, a)
                arm_a = matmul(axes_a, self%joint_at_a(:, joint))
                axis_a = matmul(axes_a, self%joint_axis_a(:, joint))
            else
                inertia_a = self%joint_frame(:, :, 1, joint)
                axes_a = self%joint_frame(:, :, 3, joint)
                arm_a = self%joint_frame(:, 1, 7, joint)
                axis_a = self%joint_frame(:, 2, 7, joint)
            end if
            velocity_a = 0.0_c_float
            coming_a = 0.0_c_float
            if (moves_a .and. ahead) coming_a = coming(a)
            if (moves_a) velocity_a = [self%velocity_x(a), self%velocity_y(a), self%velocity_z(a)] + coming_a
            spin_a = 0.0_c_float
            if (moves_a .and. rigid(self, a)) spin_a = self%angular(:, a)

            weight_b = 0.0_c_float
            inertia_b = 0.0_c_float
            velocity_b = 0.0_c_float
            coming_b = 0.0_c_float
            spin_b = 0.0_c_float
            if (b > 0) then
                if (moves_b) weight_b = self%inverse_mass(b)
                if (moves_b .and. rigid(self, b)) spin_b = self%angular(:, b)
                if (fresh) then
                    if (moves_b .and. rigid(self, b)) inertia_b = world_inertia(self, b, scale(b))
                    axes_b = orientation(self, b)
                    arm_b = matmul(axes_b, self%joint_at_b(:, joint))
                    axis_b = matmul(axes_b, self%joint_axis_b(:, joint))
                    cone = matmul(axes_b, self%joint_cone_b(:, joint))
                else
                    inertia_b = self%joint_frame(:, :, 2, joint)
                    axes_b = self%joint_frame(:, :, 4, joint)
                    arm_b = self%joint_frame(:, 3, 7, joint)
                    axis_b = self%joint_frame(:, 1, 8, joint)
                    cone = self%joint_frame(:, 2, 8, joint)
                end if
                ! Auch ein geführter Körper ohne Masse nimmt mit, was an ihm hängt.
                if (moves_b .and. ahead) coming_b = coming(b)
                if (moves_b) velocity_b = [self%velocity_x(b), self%velocity_y(b), self%velocity_z(b)] + coming_b
            else
                arm_b = 0.0_c_float
                axis_b = self%joint_axis_b(:, joint)
                cone = self%joint_cone_b(:, joint)
            end if
            if (weight_a + weight_b <= 0.0_c_float) cycle

            pull = JOINT_PULL / self%step_h
            if (fresh) then
                response = point_response(weight_a + weight_b, inertia_a, arm_a, inertia_b, arm_b)
                settled = inverse3(response)
                self%joint_frame(:, :, 1, joint) = inertia_a
                self%joint_frame(:, :, 2, joint) = inertia_b
                self%joint_frame(:, :, 3, joint) = axes_a
                if (b > 0) self%joint_frame(:, :, 4, joint) = axes_b
                self%joint_frame(:, :, 5, joint) = settled
                self%joint_frame(:, 1, 7, joint) = arm_a
                self%joint_frame(:, 2, 7, joint) = axis_a
                self%joint_frame(:, 3, 7, joint) = arm_b
                self%joint_frame(:, 1, 8, joint) = axis_b
                self%joint_frame(:, 2, 8, joint) = cone
            else
                settled = self%joint_frame(:, :, 5, joint)
            end if
            if (warm) then
                ! Durchgang 0: der Stoß am Punkt und der Drehstoß des Scharniers aus dem vorigen Teilschritt.
                self%joint_rub(:, joint) = 0.0_c_float
                self%joint_kept(:, joint) = self%joint_kept(:, joint) * carried
                self%joint_kept_turn(:, joint) = self%joint_kept_turn(:, joint) * carried
                impulse = self%joint_kept(:, joint)
                velocity_a = velocity_a - weight_a * impulse
                velocity_b = velocity_b + weight_b * impulse
                spin_a = spin_a - matmul(inertia_a, cross_product(arm_a, impulse)) + matmul(inertia_a, self%joint_kept_turn(:, joint))
                spin_b = spin_b + matmul(inertia_b, cross_product(arm_b, impulse)) - matmul(inertia_b, self%joint_kept_turn(:, joint))
            else
                ! Der gemeinsame Punkt: Die beiden Ankerpunkte sollen sich nicht gegeneinander bewegen. Wo sie
                ! auseinanderliegen, rückt sie settle_joints zusammen, nicht die Geschwindigkeit.
                drift = velocity_b + cross_product(spin_b, arm_b) - velocity_a - cross_product(spin_a, arm_a)
                impulse = matmul(settled, -drift)
                velocity_a = velocity_a - weight_a * impulse
                velocity_b = velocity_b + weight_b * impulse
                spin_a = spin_a - matmul(inertia_a, cross_product(arm_a, impulse))
                spin_b = spin_b + matmul(inertia_b, cross_product(arm_b, impulse))
                self%joint_kept(:, joint) = self%joint_kept(:, joint) + impulse
            end if

            ! Wie die gegenseitige Drehung auf einen Drehstoß antwortet, wenn der Punkt dabei hält: für Grenzen und
            ! Reibung.
            bounded = self%joint_low(joint) <= self%joint_high(joint)
            if (bounded .or. self%joint_friction(joint) > 0.0_c_float &
                .or. (self%joint_kind(joint) == JOINT_CONE .and. self%joint_swing(joint) < PI)) then
                if (fresh) then
                    do k = 1, 3
                        twist = 0.0_c_float
                        twist(k) = 1.0_c_float
                        turning(:, k) = answer(twist)
                    end do
                    self%joint_frame(:, :, 6, joint) = turning
                else
                    turning = self%joint_frame(:, :, 6, joint)
                end if
            end if

            ! Das Scharnier: Um die beiden Richtungen quer zur Achse drehen sich die Körper nicht gegeneinander.
            if (self%joint_kind(joint) == JOINT_HINGE .and. .not. warm) then
                twist = cross_product(axis_a, axis_b) * pull
                side(:, 1) = cross_product(axis_a, merge([1.0_c_float, 0.0_c_float, 0.0_c_float], &
                                                         [0.0_c_float, 1.0_c_float, 0.0_c_float], abs(axis_a(1)) < 0.7_c_float))
                side(:, 1) = side(:, 1) / norm2(side(:, 1))
                side(:, 2) = cross_product(axis_a, side(:, 1))
                do k = 1, 2
                    share = dot_product(side(:, k), matmul(inertia_a + inertia_b, side(:, k)))
                    if (share <= 1.0e-12_c_float) cycle
                    amount = -(dot_product(spin_b - spin_a, side(:, k)) + dot_product(twist, side(:, k))) / share
                    spin_a = spin_a - matmul(inertia_a, side(:, k)) * amount
                    spin_b = spin_b + matmul(inertia_b, side(:, k)) * amount
                    ! Gemerkt wird nur, was die Drehung hält, nicht der Anteil, der die Achsen zusammenzieht.
                    self%joint_kept_turn(:, joint) = self%joint_kept_turn(:, joint) &
                                                     - side(:, k) * (amount + dot_product(twist, side(:, k)) / share)
                end do
                share = dot_product(axis_a, matmul(inertia_a + inertia_b, axis_a))
                sprung = self%joint_stiffness(joint) > 0.0_c_float .or. self%joint_damping(joint) > 0.0_c_float
                driven = self%joint_torque(joint) > 0.0_c_float
                if ((sprung .or. driven) .and. first .and. share > 1.0e-12_c_float) then
                    angle = turned_about(axis_a, .false.)
                    rate = dot_product(spin_a - spin_b, axis_a)
                    ! Feder: zieht zum Ruhewinkel und bremst die Drehung. Härte und Dämpfung sind nach oben so
                    ! begrenzt, dass ein Teilschritt nicht über das Ziel hinausschießt (sonst schaukelt sie sich auf).
                    if (sprung) then
                        amount = (-min(self%joint_stiffness(joint), 0.5_c_float / (self%step_h**2 * share)) &
                                  * (angle - self%joint_rest(joint)) &
                                  - min(self%joint_damping(joint), 0.5_c_float / (self%step_h * share)) * rate) * self%step_h
                        spin_a = spin_a + matmul(inertia_a, axis_a) * amount
                        spin_b = spin_b - matmul(inertia_b, axis_a) * amount
                        rate = dot_product(spin_a - spin_b, axis_a)
                        ! Solange die Feder noch arbeitet, schläft nichts ein.
                        if (abs(angle - self%joint_rest(joint)) > 0.01_c_float .or. abs(rate) > 0.05_c_float) then
                            self%restless(a) = .true.
                            if (b > 0) self%restless(b) = .true.
                        end if
                    end if
                    ! Antrieb: bringt die Drehung um die Achse auf sein Tempo, mit höchstens seinem Drehmoment.
                    if (driven) then
                        amount = (self%joint_speed(joint) - rate) / share
                        amount = min(max(amount, -self%joint_torque(joint) * self%step_h), self%joint_torque(joint) * self%step_h)
                        spin_a = spin_a + matmul(inertia_a, axis_a) * amount
                        spin_b = spin_b - matmul(inertia_b, axis_a) * amount
                        self%restless(a) = .true.
                        if (b > 0) self%restless(b) = .true.
                    end if
                end if
            end if

            ! Der Kegel: Schwenkt die Achse des ersten Körpers weiter von der Kegelachse weg als erlaubt oder läuft
            ! sie in diesem Schritt hinaus, bremst ein Drehstoß um die Richtung quer zu beiden.
            if (self%joint_kind(joint) == JOINT_CONE .and. self%joint_swing(joint) < PI) then
                around = cross_product(cone, axis_a)
                length = norm2(around)
                if (length > 1.0e-5_c_float) then
                    bend = atan2(length, dot_product(cone, axis_a))
                    call bound(around / length, bend - self%joint_swing(joint), self%joint_kept_limit(1, joint))
                else if (dot_product(cone, axis_a) < 0.0_c_float) then
                    ! Im Gegenlauf geben beide Achsen keine eindeutige Drehrichtung vor.
                    around = 0.0_c_float
                    around(minloc(abs(cone), dim=1)) = 1.0_c_float
                    around = cross_product(cone, around)
                    call bound(around / norm2(around), PI - self%joint_swing(joint), self%joint_kept_limit(1, joint))
                else
                    self%joint_kept_limit(1, joint) = 0.0_c_float
                end if
            end if
            ! Anschläge des Scharniers und Grenze der Verdrehung im Kegelgelenk, beide um die Achse des ersten Körpers.
            if (bounded .and. self%joint_kind(joint) /= JOINT_BALL) then
                angle = turned_about(axis_a, self%joint_kind(joint) == JOINT_CONE)
                call bound(axis_a, angle - self%joint_high(joint), self%joint_kept_limit(2, joint))
                call bound(-axis_a, self%joint_low(joint) - angle, self%joint_kept_limit(3, joint))
            end if

            ! Reibung: bremst die gegenseitige Drehung, über die Durchgänge eines Teilschritts zusammen mit höchstens
            ! Drehmoment mal Zeit. Sie hält auch, was ruht, und macht nichts unruhig.
            if (self%joint_friction(joint) > 0.0_c_float .and. .not. warm) then
                rub = self%joint_rub(:, joint) + solve3(turning, spin_b - spin_a)
                cap = self%joint_friction(joint) * self%step_h
                length = norm2(rub)
                if (length > cap) rub = rub * (cap / length)
                call twist_by(rub - self%joint_rub(:, joint))
                self%joint_rub(:, joint) = rub
            end if

            if (moves_a) then
                velocity_a = velocity_a - coming_a
                self%velocity_x(a) = velocity_a(1)
                self%velocity_y(a) = velocity_a(2)
                self%velocity_z(a) = velocity_a(3)
                if (rigid(self, a)) self%angular(:, a) = spin_a
            end if
            if (weight_b > 0.0_c_float) then
                velocity_b = velocity_b - coming_b
                self%velocity_x(b) = velocity_b(1)
                self%velocity_y(b) = velocity_b(2)
                self%velocity_z(b) = velocity_b(3)
                if (rigid(self, b)) self%angular(:, b) = spin_b
            end if
        end do

    contains

        ! Was die Schwerkraft dem Körper in diesem Teilschritt an Geschwindigkeit geben wird (move_range).
        pure function coming(slot) result(gain)
            integer, intent(in) :: slot
            real(c_float) :: gain(3)

            gain = 0.0_c_float
            if (which == JOINTS_LATE) return
            ! Im Weckschritt nach dem Laden bringt move_range keine Schwerkraft auf (accelerate, restore_contacts).
            if (self%inverse_mass(slot) > 0.0_c_float .and. .not. self%climbing(slot) &
                .and. .not. self%restore_contacts(slot)) then
                gain = self%gravity * self%gravity_scale(slot) * self%step_h
            end if
        end function coming

        pure function speed_of(slot) result(speed)
            integer, intent(in) :: slot
            real(c_float) :: speed

            speed = sqrt(self%velocity_x(slot)**2 + self%velocity_y(slot)**2 + self%velocity_z(slot)**2)
        end function speed_of

        ! Der Stoß am Punkt, der zu einem Drehstoß torque auf den ersten Körper (und seinem Gegenstück auf den
        ! zweiten) gehört, damit sich die Ankerpunkte danach so wenig gegeneinander bewegen wie davor.
        pure function holding(torque) result(push)
            real(c_float), intent(in) :: torque(3)
            real(c_float) :: push(3)

            push = matmul(settled, cross_product(matmul(inertia_b, torque), arm_b) &
                                   + cross_product(matmul(inertia_a, torque), arm_a))
        end function holding

        ! Um wie viel sich die Drehung des ersten Körpers gegen den zweiten durch den Drehstoß torque ändert,
        ! samt dem Stoß, der den Punkt hält.
        pure function answer(torque) result(change)
            real(c_float), intent(in) :: torque(3)
            real(c_float) :: change(3)

            real(c_float) :: push(3)

            push = holding(torque)
            change = matmul(inertia_a + inertia_b, torque) - matmul(inertia_a, cross_product(arm_a, push)) &
                     - matmul(inertia_b, cross_product(arm_b, push))
        end function answer

        ! Bringt den Drehstoß torque auf (auf den ersten Körper, umgekehrt auf den zweiten) samt dem Stoß am Punkt.
        subroutine twist_by(torque)
            real(c_float), intent(in) :: torque(3)

            real(c_float) :: push(3)

            push = holding(torque)
            velocity_a = velocity_a - weight_a * push
            velocity_b = velocity_b + weight_b * push
            spin_a = spin_a + matmul(inertia_a, torque) - matmul(inertia_a, cross_product(arm_a, push))
            spin_b = spin_b - matmul(inertia_b, torque) + matmul(inertia_b, cross_product(arm_b, push))
            self%joint_kept(:, joint) = self%joint_kept(:, joint) + push
        end subroutine twist_by

        ! Eine Grenze: Der Winkel um die Richtung around (gegenseitige Drehung des ersten Körpers gegen den
        ! zweiten) steht um over über ihr (negativ: so weit davor). Der Drehstoß bremst nur, zieht nie: kept ist,
        ! was die Grenze in diesem Teilschritt schon aufgebracht hat (nie über 0), und ein späterer Durchgang kann
        ! davon zurücknehmen. Im Durchgang 0 kommt der Stand des vorigen Teilschritts, solange die Grenze nah ist.
        subroutine bound(around, over, kept)
            real(c_float), intent(in) :: around(3), over
            real(c_float), intent(inout) :: kept

            real(c_float) :: effect, aim, total

            effect = dot_product(around, matmul(turning, around))
            if (effect <= 1.0e-12_c_float) then
                kept = 0.0_c_float
                return
            end if
            if (warm) then
                kept = merge(kept * carried, 0.0_c_float, over > -0.05_c_float)
                call twist_by(around * kept)
                return
            end if
            ! Über der Grenze kommt der Winkel mit einem Anteil je Teilschritt zurück; davor darf er gerade so
            ! schnell laufen, dass er sie in diesem Teilschritt erreicht.
            aim = merge(-over * pull, -over / self%step_h, over > 0.0_c_float)
            total = min(kept + (aim - dot_product(spin_a - spin_b, around)) / effect, 0.0_c_float)
            call twist_by(around * (total - kept))
            kept = total
        end subroutine bound

        ! Winkel, um den der erste Körper gegen den zweiten um axis gedreht ist, gemessen zwischen den beiden
        ! Marken vom Anlegen. swung: Die Marke des zweiten schwenkt vorher auf kürzestem Weg mit, von der
        ! Kegelachse auf die Achse des ersten (Kegelgelenk); übrig bleibt die Verdrehung.
        function turned_about(axis, swung) result(twisted)
            real(c_float), intent(in) :: axis(3)
            logical, intent(in) :: swung
            real(c_float) :: twisted

            real(c_float) :: from(3), to(3)

            to = matmul(axes_a, self%joint_mark_a(:, joint))
            if (swung) then
                from = self%joint_mark_c(:, joint)
                if (b > 0) from = matmul(axes_b, from)
                from = swung_along(from, cone, axis)
            else
                from = self%joint_mark_b(:, joint)
                if (b > 0) from = matmul(axes_b, from)
            end if
            twisted = atan2(dot_product(cross_product(from, to), axis), dot_product(from, to))
        end function turned_about

    end subroutine solve_joints

    ! Die Lageebene, einmal je Teilschritt nach allen Durchgängen: Wo die Ankerpunkte eines Gelenks
    ! auseinanderliegen, rücken und drehen sich die beiden Körper zusammen, wie es ein Stoß am Punkt täte (der
    ! leichtere weiter), aber ohne dass Geschwindigkeit entsteht. Über die Geschwindigkeit nachgezogen schaukelte
    ! eine Kette mit schwerer Last auf und ab und blieb gedehnt. SETTLE_ROUNDS Runden, abwechselnd vorwärts und
    ! rückwärts über die Gelenke.
    module subroutine settle_joints(self, px, py, pz, scale)
        type(body_world), intent(inout) :: self
        real(c_float), contiguous, intent(inout) :: px(:), py(:), pz(:)
        real(c_float), contiguous, intent(in) :: scale(:)

        real(c_float) :: gap(3), weight_a, weight_b, length, inertia_a(3, 3), inertia_b(3, 3), arm_a(3), arm_b(3), push(3)
        integer :: joint, a, b, visit, round
        logical :: turns_a, turns_b

        do round = 1, SETTLE_ROUNDS
            do visit = 1, self%joint_count
                joint = merge(visit, self%joint_count + 1 - visit, mod(round, 2) == 1)
                if (self%joint_kind(joint) == JOINT_NONE) cycle
                a = self%joint_a(joint)
                b = self%joint_b(joint)
                weight_a = 0.0_c_float
                if (movable(self, a)) weight_a = self%inverse_mass(a)
                turns_a = weight_a > 0.0_c_float .and. rigid(self, a)
                arm_a = matmul(orientation(self, a), self%joint_at_a(:, joint))
                weight_b = 0.0_c_float
                arm_b = 0.0_c_float
                turns_b = .false.
                if (b > 0) then
                    if (movable(self, b)) weight_b = self%inverse_mass(b)
                    turns_b = weight_b > 0.0_c_float .and. rigid(self, b)
                    arm_b = matmul(orientation(self, b), self%joint_at_b(:, joint))
                    gap = [px(b), py(b), pz(b)] + arm_b
                else
                    gap = self%joint_at_b(:, joint)
                end if
                if (weight_a + weight_b <= 0.0_c_float) cycle
                if (self%diagnostics%enabled) self%diagnostics%counters(DIAG_SETTLE_ROUNDS) = &
                    self%diagnostics%counters(DIAG_SETTLE_ROUNDS) + 1_int64
                gap = gap - [px(a), py(a), pz(a)] - arm_a
                length = norm2(gap)
                if (length <= JOINT_SLACK) cycle
                ! Solange ein Gelenk sichtbar klafft, schläft nichts ein: Im Schlaf bliebe es so.
                if (length > JOINT_GAPING) then
                    self%restless(a) = .true.
                    if (b > 0) self%restless(b) = .true.
                end if
                ! Die Trägheiten erst hier: Die meisten Gelenke klaffen nicht, und für sie war das die ganze Arbeit.
                inertia_a = 0.0_c_float
                inertia_b = 0.0_c_float
                if (turns_a) inertia_a = world_inertia(self, a, scale(a))
                if (turns_b) inertia_b = world_inertia(self, b, scale(b))
                ! Je Teilschritt höchstens so weit, wie das größte Tempo des Nachziehens reicht.
                gap = gap * (JOINT_SETTLE * min(1.0_c_float, JOINT_SPEED * self%step_h / length))
                push = matmul(inverse3(point_response(weight_a + weight_b, inertia_a, arm_a, inertia_b, arm_b)), -gap)
                px(a) = px(a) - push(1) * weight_a
                py(a) = py(a) - push(2) * weight_a
                pz(a) = pz(a) - push(3) * weight_a
                if (turns_a) call turn(self%spin(:, a), -matmul(inertia_a, cross_product(arm_a, push)))
                if (weight_b > 0.0_c_float) then
                    px(b) = px(b) + push(1) * weight_b
                    py(b) = py(b) + push(2) * weight_b
                    pz(b) = pz(b) + push(3) * weight_b
                    if (turns_b) call turn(self%spin(:, b), matmul(inertia_b, cross_product(arm_b, push)))
                end if
            end do
        end do
    end subroutine settle_joints

    ! Die Richtung mark, auf kürzestem Weg mitgeschwenkt, wenn die Richtung from (Länge 1) auf to (Länge 1) schwenkt.
    ! Stehen beide fast genau entgegengesetzt, gibt es keinen kürzesten Weg; dann bleibt mark, wie sie ist.
    pure function swung_along(mark, from, to) result(moved)
        real(c_float), intent(in) :: mark(3), from(3), to(3)
        real(c_float) :: moved(3)

        real(c_float) :: across(3), along

        moved = mark
        along = dot_product(from, to)
        across = cross_product(from, to)
        if (along > -0.99_c_float) then
            moved = mark * along + cross_product(across, mark) + across * (dot_product(across, mark) / (1.0_c_float + along))
        end if
    end function swung_along

    ! Wie die gegenseitige Geschwindigkeit der beiden Ankerpunkte auf einen Stoß antwortet (Matrix mal Stoß).
    pure function point_response(weight, inertia_a, arm_a, inertia_b, arm_b) result(response)
        real(c_float), intent(in) :: weight, inertia_a(3, 3), arm_a(3), inertia_b(3, 3), arm_b(3)
        real(c_float) :: response(3, 3)

        real(c_float) :: skew(3, 3)
        integer :: i

        response = 0.0_c_float
        do i = 1, 3
            response(i, i) = weight
        end do
        skew = skew_of(arm_a)
        response = response + matmul(skew, matmul(inertia_a, transpose(skew)))
        skew = skew_of(arm_b)
        response = response + matmul(skew, matmul(inertia_b, transpose(skew)))
    end function point_response

    ! Matrix, die mal v das Kreuzprodukt r mal v ergibt.
    pure function skew_of(r) result(m)
        real(c_float), intent(in) :: r(3)
        real(c_float) :: m(3, 3)

        m = reshape([0.0_c_float, r(3), -r(2), -r(3), 0.0_c_float, r(1), r(2), -r(1), 0.0_c_float], [3, 3])
    end function skew_of

    ! Kehrmatrix einer Matrix mit drei Zeilen; ist sie nicht umkehrbar, kommt 0 zurück.
    pure function inverse3(m) result(inverse)
        real(c_float), intent(in) :: m(3, 3)
        real(c_float) :: inverse(3, 3)

        real(c_float) :: determinant, c1(3), c2(3), c3(3)

        c1 = cross_product(m(:, 2), m(:, 3))
        c2 = cross_product(m(:, 3), m(:, 1))
        c3 = cross_product(m(:, 1), m(:, 2))
        determinant = dot_product(m(:, 1), c1)
        inverse = 0.0_c_float
        if (abs(determinant) < 1.0e-20_c_float) return
        inverse(1, :) = c1 / determinant
        inverse(2, :) = c2 / determinant
        inverse(3, :) = c3 / determinant
    end function inverse3

    ! Löst m mal x gleich rhs für eine Matrix mit drei Zeilen; ist sie nicht umkehrbar, kommt 0 zurück.
    pure function solve3(m, rhs) result(x)
        real(c_float), intent(in) :: m(3, 3), rhs(3)
        real(c_float) :: x(3)

        real(c_float) :: determinant, c1(3), c2(3), c3(3)

        c1 = cross_product(m(:, 2), m(:, 3))
        c2 = cross_product(m(:, 3), m(:, 1))
        c3 = cross_product(m(:, 1), m(:, 2))
        determinant = dot_product(m(:, 1), c1)
        x = 0.0_c_float
        if (abs(determinant) < 1.0e-20_c_float) return
        x = [dot_product(c1, rhs), dot_product(c2, rhs), dot_product(c3, rhs)] / determinant
    end function solve3

end submodule bodies_joints
