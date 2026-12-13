! Abläufe spiegeln (Zeile mirror axis=x der <Quelle>.clips) an der Ebene x = 0 des Modells (Figuren blicken entlang
! +z), relativ zur Ruhelage wie Unreal. M = diag(−1, 1, 1), π(i) der Partner von i (Arm links ↔ Arm rechts; ohne
! Partner der Knoten selbst), W0 die Ruhelage im Raum des Modells.
! Je Knoten die feste Ruhekorrektur K(i) = M · W0(π(i))⁻¹ · M · W0(i) (ihr Drehteil k(i)); der Kanal des Partners wird
! L'(i) = K(p)⁻¹ · M · L(π(i)) · M · K(i) mit p dem Elternknoten von i. Damit ist die Drehung jedes Knotens relativ zu
! seiner Ruhelage im Raum des Modells genau das Spiegelbild der seines Partners im Original: R'(i) · R0(i)⁻¹ =
! M · R(π(i)) · R0(π(i))⁻¹ · M, für jedes Gerüst (auch Knochen mit x entlang des Knochens wie das 3ds-Max-Biped, auch
! ein Mittelknoten mit gekippten Achsen). Orte: ein Ortskanal wird (−x, y, z) im Raum der Korrektur des Elternknotens;
! der Ortsteil von K entfällt, also stimmen die Weltorte genau, wo die Ruhelage im Ort spiegelgleich ist; sonst weicht
! jeder Knochen um die Unsymmetrie seines Ruhe-Knochenvektors ab (mit der Bewegung gedreht), Schranke ist die Summe dieser
! Unsymmetrien entlang der Kette (an echten Figuren Finger bis 3,4 cm). Ist ein Gerüst spiegelgleich, ist K die
! Einheit (bis 1e-6) und das Ergebnis Bit für Bit das einfache Spiegeln (Ort x und Drehung y, z negiert).
!
! Abgelehnt (Ablauf bleibt ungespiegelt, der Bericht nennt den Knoten): ein Knoten mit Kanal, dessen Elternknoten nicht
! zum Partner passt (Partner des Elternknotens ≠ Elternknoten des Partners; etwa eine Waffe mit eigenem Kanal unter der
! rechten Hand), auch über die Vorfahren eines Knotens mit Kanal (Schultern ohne Kanal unter verschiedenen Eltern), ein
! Knoten ohne Partner mit Kanal unter einem Vorfahren mit Partner (Waffe unter einem Griff an der Hand), und ein Knoten
! mit Kanal, der seitlich steht (|x| der Ruhelage über 0,5 % der Größe des Gerüsts) und keinen Partner hat (Namensregeln
! greifen nicht oder nur für einen Teil). Knoten ohne Partner und ohne Kanal unter einem Knoten mit Partner folgen der
! Seite ihres Elternknotens (Waffe an der rechten Hand bleibt dort, während die Hände die Rollen tauschen); der Bericht
! nennt sie. Kein Retargeting.
!
! Paare kommen aus Namensregeln (eingebaut: .L/.R, _L/_R, -L/-R und klein, Left/Right, left/right, links/rechts,
! Links/Rechts, " L "/" R " des Biped, Vorsilben L_/R_, l_/r_, "L "/"R ", Nachsilbe " L"/" R"; eine Zeile mirror-names ersetzt sie). Ein Stück
! passt, wenn es als ganzer Wortteil vorkommt (davor und danach Anfang, Ende, Leerzeichen, '.', '_', '-', ':' oder ein
! Wechsel klein → groß wie in LeftArm) und der Partnername im Gerüst genau einmal steht.
!
! Rein (keine Datei, keine Engine).
module clip_mirror
    use, intrinsic :: iso_c_binding, only: c_float
    use :: animation, only: clip, NODE_NAME_LENGTH, PATH_ROTATION, PATH_TRANSLATION, quaternion_matrix
    implicit none
    private

    public :: mirror_rule, mirror_frame, builtin_mirror_rules, mirror_name, mirror_pairs, prepare_mirror_frame, &
        mirror_problem, mirror_clip, mirror_event_names

    ! So weit seitlich steht ein Knoten, der einen Partner bräuchte, als Anteil der Größe des Gerüsts in Ruhe (größte
    ! Ausdehnung der Knotenorte über eine Achse), damit Modelle in Zentimetern wie in Metern gelten: 0,5 % sind an einer
    ! 1,8-m-Figur 9 mm. Mittelknochen echter Figuren stehen bis rund 1 mm daneben (Kopf 1,1 mm), die nächsten
    ! Seitenknochen (Hüfte, Schlüsselbein) mehrere Zentimeter.
    real(c_float), parameter, public :: MIRROR_SIDE = 5.0e-3_c_float
    ! So nah an der Einheit gilt eine Ruhekorrektur als keine (spiegelgleiches Gerüst: Bit für Bit einfach gespiegelt).
    real(c_float), parameter :: PLAIN_TURN = 1.0e-6_c_float

    ! Eine Namensregel: zwei Stücke, die einander vertreten (in beiden Richtungen).
    type :: mirror_rule
        character(len=:), allocatable :: left
        character(len=:), allocatable :: right
    end type mirror_rule

    ! Was das Spiegeln je Gerüst braucht: Partner, Eltern, Drehteil der Ruhekorrektur k (Quaternion x, y, z, w) und ob
    ! sie die Einheit ist, ob der Knoten seitlich steht, ob sein Elternknoten zum Partner passt.
    type :: mirror_frame
        integer, allocatable :: partner(:)
        integer, allocatable :: parent(:)
        real(c_float), allocatable :: turn(:, :)
        logical, allocatable :: plain(:)
        logical, allocatable :: side(:)
        ! Knoten ohne Partner mit einem Vorfahren mit Partner (Waffengriff an der Hand): Ohne Kanal folgen sie der Seite
        ! ihres Elternknotens; der Bericht nennt sie.
        logical, allocatable :: follows(:)
        logical, allocatable :: fitting(:)
    end type mirror_frame

contains

    ! Die eingebauten Regeln in ihrer Folge: Blender, Rigify, Mixamo, Unreal, 3ds-Max-Biped und weitere übliche
    ! Schreibweisen.
    function builtin_mirror_rules() result(rules)
        type(mirror_rule), allocatable :: rules(:)

        allocate (rules(15))
        call put(1, ".L", ".R")
        call put(2, "_L", "_R")
        call put(3, "-L", "-R")
        call put(4, ".l", ".r")
        call put(5, "_l", "_r")
        call put(6, "-l", "-r")
        call put(7, "Left", "Right")
        call put(8, "left", "right")
        call put(9, "links", "rechts")
        call put(10, "Links", "Rechts")
        call put(11, " L ", " R ")
        ! Vorsilben (Maya: L_Arm, l_arm; „L Hand“).
        call put(12, "L_", "R_")
        call put(13, "l_", "r_")
        call put(14, "L ", "R ")
        ! Nachsilbe am Ende („Hand L“).
        call put(15, " L", " R")

    contains

        subroutine put(at, left, right)
            integer, intent(in) :: at
            character(len=*), intent(in) :: left, right

            rules(at)%left = left
            rules(at)%right = right
        end subroutine put
    end function builtin_mirror_rules

    pure logical function separator(c)
        character, intent(in) :: c

        separator = c == ' ' .or. c == '.' .or. c == '_' .or. c == '-' .or. c == ':'
    end function separator

    pure logical function upper(c)
        character, intent(in) :: c

        upper = c >= 'A' .and. c <= 'Z'
    end function upper

    pure logical function lower_or_digit(c)
        character, intent(in) :: c

        lower_or_digit = (c >= 'a' .and. c <= 'z') .or. (c >= '0' .and. c <= '9')
    end function lower_or_digit

    pure logical function letter(c)
        character, intent(in) :: c

        letter = (c >= 'a' .and. c <= 'z') .or. (c >= 'A' .and. c <= 'Z')
    end function letter

    ! Ob das Stück piece an der Stelle at von name als ganzer Wortteil steht.
    pure logical function fits(name, at, piece)
        character(len=*), intent(in) :: name, piece
        integer, intent(in) :: at

        integer :: last
        character :: c

        last = at + len(piece) - 1
        fits = .false.
        if (len(piece) == 0 .or. at < 1 .or. last > len(name)) return
        ! Davor: Das Stück beginnt selbst mit einem Trenner, oder Anfang, Trenner, Wechsel klein → groß (LeftArm).
        if (.not. separator(piece(1:1)) .and. at > 1) then
            c = name(at - 1:at - 1)
            if (.not. separator(c)) then
                if (.not. upper(piece(1:1))) return
                if (.not. lower_or_digit(c)) return
            end if
        end if
        ! Danach: Das Stück endet mit einem Trenner, oder Ende, Trenner, ein neues Wort (Großbuchstabe, Ziffer).
        if (.not. separator(piece(len(piece):len(piece))) .and. last < len(name)) then
            c = name(last + 1:last + 1)
            if (.not. separator(c)) then
                if (.not. letter(piece(len(piece):len(piece)))) return
                if (.not. (upper(c) .or. (c >= '0' .and. c <= '9'))) return
            end if
        end if
        fits = .true.
    end function fits

    ! Der Name der anderen Seite: die erste passende Stelle der ersten passenden Regel (Folge der Regeln, je Regel erst
    ! links → rechts, dann rechts → links) ersetzt; ohne Treffer der Name selbst (changed falsch).
    function mirror_name(name, rules, changed) result(out)
        character(len=*), intent(in) :: name
        type(mirror_rule), intent(in) :: rules(:)
        logical, intent(out), optional :: changed
        character(len=:), allocatable :: out

        integer :: r, way

        out = name
        if (present(changed)) changed = .false.
        do r = 1, size(rules)
            do way = 1, 2
                if (way == 1) then
                    if (replaced(rules(r)%left, rules(r)%right)) return
                else
                    if (replaced(rules(r)%right, rules(r)%left)) return
                end if
            end do
        end do

    contains

        logical function replaced(from, to)
            character(len=*), intent(in) :: from, to

            integer :: at, start, found

            replaced = .false.
            if (len(from) == 0) return
            start = 1
            do while (start <= len(name) - len(from) + 1)
                found = index(name(start:), from)
                if (found == 0) exit
                at = start + found - 1
                if (fits(name, at, from)) then
                    out = name(:at - 1) // to // name(at + len(from):)
                    if (present(changed)) changed = .true.
                    replaced = .true.
                    return
                end if
                start = at + 1
            end do
        end function replaced
    end function mirror_name

    ! Partner je Knoten (0 ohne Partner) nach den Regeln: Der Name der anderen Seite muss im Gerüst genau einmal stehen.
    ! Doppelte Namen (wie bei Animationsquellen) geben kein Paar; doubled zählt die Knoten, deren Paar daran scheitert,
    ! doubled_name nennt den ersten. Die Paare sind gegenseitig (π(π(i)) = i), sonst fällt das Paar weg.
    subroutine mirror_pairs(names, rules, partner, doubled, doubled_name)
        character(len=NODE_NAME_LENGTH), intent(in) :: names(:)
        type(mirror_rule), intent(in) :: rules(:)
        integer, intent(out) :: partner(:)
        integer, intent(out) :: doubled
        character(len=NODE_NAME_LENGTH), intent(out), optional :: doubled_name

        integer :: i, j, guess(size(names))
        logical :: changed
        character(len=:), allocatable :: other

        partner = 0
        guess = 0
        doubled = 0
        if (present(doubled_name)) doubled_name = ""
        do i = 1, size(names)
            if (len_trim(names(i)) == 0) cycle
            other = mirror_name(trim(names(i)), rules, changed)
            if (.not. changed) cycle
            if (count_named(names, trim(names(i))) > 1) then
                call note_doubled(names(i))
                cycle
            end if
            j = 0
            if (count_named(names, other) == 1) then
                do j = 1, size(names)
                    if (trim(names(j)) == other) exit
                end do
            else if (count_named(names, other) > 1) then
                call note_doubled(names(i))
                cycle
            end if
            if (j >= 1 .and. j <= size(names) .and. j /= i) guess(i) = j
        end do
        do i = 1, size(names)
            j = guess(i)
            if (j < 1) cycle
            if (guess(j) == i) partner(i) = j
        end do

    contains

        subroutine note_doubled(name)
            character(len=*), intent(in) :: name

            doubled = doubled + 1
            if (present(doubled_name)) then
                if (len_trim(doubled_name) == 0) doubled_name = name
            end if
        end subroutine note_doubled
    end subroutine mirror_pairs

    pure integer function count_named(names, name) result(n)
        character(len=NODE_NAME_LENGTH), intent(in) :: names(:)
        character(len=*), intent(in) :: name

        integer :: k

        n = 0
        do k = 1, size(names)
            if (trim(names(k)) == name) n = n + 1
        end do
    end function count_named

    ! Bereitet das Spiegeln eines Gerüsts vor: Ruhelage im Raum des Modells (Drehung als Produkt, Ort samt Größe der
    ! Vorfahren), Ruhekorrektur je Knoten, seitliche Knoten, passende Eltern.
    subroutine prepare_mirror_frame(frame, parent, translation, rotation, scale, partner)
        type(mirror_frame), intent(out) :: frame
        integer, intent(in) :: parent(:), partner(:)
        real(c_float), intent(in) :: translation(:, :), rotation(:, :), scale(:, :)

        real(c_float) :: world(4, 4), rest(4, size(parent)), place(3, size(parent)), extent
        real(c_float) :: q(4)
        integer :: i, n, other, up, steps

        n = size(parent)
        allocate (frame%partner(n), frame%parent(n), frame%turn(4, n), frame%plain(n), frame%side(n), frame%fitting(n), &
                  frame%follows(n))
        frame%partner = partner(:n)
        frame%parent = parent
        do i = 1, n
            call rest_world(parent, translation, rotation, scale, i, world, rest(:, i))
            place(:, i) = world(1:3, 4)
        end do
        extent = 0.0_c_float
        if (n > 0) extent = maxval(maxval(place, dim=2) - minval(place, dim=2))
        do i = 1, n
            frame%side(i) = abs(place(1, i)) > MIRROR_SIDE * extent
            frame%follows(i) = .false.
            if (partner(i) > 0) cycle
            up = parent(i)
            steps = 0
            do while (up >= 1 .and. up <= n .and. steps < n)
                if (partner(up) > 0) frame%follows(i) = .true.
                up = parent(up)
                steps = steps + 1
            end do
        end do
        do i = 1, n
            other = mate(frame, i)
            q = quat_mul(conjugate(flip(rest(:, other))), rest(:, i))
            q = q / sqrt(sum(q * q))
            frame%plain(i) = maxval(abs(q(1:3))) <= PLAIN_TURN
            if (frame%plain(i)) q = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
            frame%turn(:, i) = q
            ! Der Elternknoten des Partners muss der Partner des Elternknotens sein (an der Wurzel beide ohne).
            up = parent(i)
            if (up >= 1 .and. up <= n) then
                frame%fitting(i) = parent(other) == mate(frame, up)
            else
                frame%fitting(i) = .not. (parent(other) >= 1 .and. parent(other) <= n)
            end if
        end do
    end subroutine prepare_mirror_frame

    ! Der Partner des Knotens oder er selbst.
    pure integer function mate(frame, node) result(other)
        type(mirror_frame), intent(in) :: frame
        integer, intent(in) :: node

        other = node
        if (node >= 1 .and. node <= size(frame%partner)) then
            if (frame%partner(node) > 0) other = frame%partner(node)
        end if
    end function mate

    pure function flip(q) result(m)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: m(4)

        m = [q(1), -q(2), -q(3), q(4)]
    end function flip

    pure function conjugate(q) result(c)
        real(c_float), intent(in) :: q(4)
        real(c_float) :: c(4)

        c = [-q(1), -q(2), -q(3), q(4)]
    end function conjugate

    ! Den Vektor v mit der Einheitsdrehung q drehen.
    pure function rotate(q, v) result(out)
        real(c_float), intent(in) :: q(4), v(3)
        real(c_float) :: out(3)

        real(c_float) :: r(4)

        r = quat_mul(quat_mul(q, [v(1), v(2), v(3), 0.0_c_float]), conjugate(q))
        out = r(1:3)
    end function rotate

    ! Warum ein Ablauf über diesem Gerüst nicht gespiegelt werden kann ("" wenn er es kann): ein Knoten mit Kanal (oder
    ! dessen Partner einen hat), dessen Elternknoten nicht zum Partner passt, oder der seitlich steht und keinen Partner
    ! hat. Die Namen kommen aus names.
    function mirror_problem(target, frame, names) result(reason)
        type(clip), intent(in) :: target
        type(mirror_frame), intent(in) :: frame
        character(len=NODE_NAME_LENGTH), intent(in) :: names(:)
        character(len=:), allocatable :: reason

        integer :: c, node, k, i, steps, own

        reason = ""
        if (.not. allocated(target%channels)) return
        do c = 1, size(target%channels)
            node = target%channels(c)%node
            if (node < 1 .or. node > size(frame%parent)) cycle
            ! Ein Knoten ohne Partner mit Kanal unter einem Vorfahren mit Partner.
            if (frame%partner(node) == 0 .and. frame%follows(node)) then
                i = frame%parent(node)
                do while (frame%partner(i) == 0)
                    i = frame%parent(i)
                end do
                reason = trim(names(node)) // " hat keinen Partner, hängt aber an einem Knoten mit Partner (" // &
                    trim(names(i)) // ") und trägt einen Kanal"
                return
            end if
            do k = 1, 2
                own = node
                if (k == 2) own = mate(frame, node)
                ! Auch die Vorfahren (Schultern ohne Kanal unter verschiedenen Eltern).
                i = own
                steps = 0
                do while (i >= 1 .and. i <= size(frame%parent) .and. steps <= size(frame%parent))
                    if (.not. frame%fitting(i)) then
                        if (frame%partner(i) == 0) then
                            reason = trim(names(i)) // " hat keinen Partner, hängt aber an einem Knoten mit Partner (" // &
                                trim(names(frame%parent(i))) // ") und trägt einen Kanal"
                        else
                            reason = "die Elternknoten von " // trim(names(i)) // " und " // &
                                trim(names(frame%partner(i))) // " sind keine Partner"
                        end if
                        return
                    end if
                    i = frame%parent(i)
                    steps = steps + 1
                end do
                if (frame%partner(own) == 0 .and. frame%side(own)) then
                    reason = trim(names(own)) // " steht seitlich und hat keinen Partner (Namensregeln, mirror-names)"
                    return
                end if
            end do
        end do
    end function mirror_problem

    ! Lage des Knotens node in der Ruhelage im Raum des Modells (Matrix samt Größe) und seine Drehung (Quaternion).
    pure subroutine rest_world(parent, translation, rotation, scale, node, world, turn)
        integer, intent(in) :: parent(:), node
        real(c_float), intent(in) :: translation(:, :), rotation(:, :), scale(:, :)
        real(c_float), intent(out) :: world(4, 4), turn(4)

        real(c_float) :: local(4, 4)
        integer :: k, steps, axis

        world = 0.0_c_float
        do axis = 1, 4
            world(axis, axis) = 1.0_c_float
        end do
        turn = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
        k = node
        steps = 0
        do while (k >= 1 .and. k <= size(parent) .and. steps <= size(parent))
            local = quaternion_matrix(rotation(:, k))
            do axis = 1, 3
                local(1:3, axis) = local(1:3, axis) * scale(axis, k)
            end do
            local(1:3, 4) = translation(:, k)
            world = matmul(local, world)
            turn = quat_mul(rotation(:, k), turn)
            k = parent(k)
            steps = steps + 1
        end do
    end subroutine rest_world

    pure function quat_mul(a, b) result(q)
        real(c_float), intent(in) :: a(4), b(4)
        real(c_float) :: q(4)

        q(1) = a(4) * b(1) + a(1) * b(4) + a(2) * b(3) - a(3) * b(2)
        q(2) = a(4) * b(2) - a(1) * b(3) + a(2) * b(4) + a(3) * b(1)
        q(3) = a(4) * b(3) + a(1) * b(2) - a(2) * b(1) + a(3) * b(4)
        q(4) = a(4) * b(4) - a(1) * b(1) - a(2) * b(2) - a(3) * b(3)
    end function quat_mul

    ! Spiegelt die Kanäle und die Wegspur eines Ablaufs (Formel im Kopf): Kanal des Knotens n gehört danach π(n) = i;
    ! Drehung k(p)⁻¹ · (x, −y, −z, w) · k(i), Ort k(p)⁻¹ · (−x, y, z) · k(p), Größe und Gewichte unverändert; Wegspur
    ! x → −x, Gier → −Gier, ihr Knoten π. Mit Ruhekorrektur Einheit nur Tausch und Negation: zweimal gespiegelt ist der
    ! Ablauf dann Bit für Bit der alte. Ereignisnamen: mirror_event_names. Vorher mirror_problem fragen.
    subroutine mirror_clip(target, frame)
        type(clip), intent(inout) :: target
        type(mirror_frame), intent(in) :: frame

        integer :: c, node, i, up, k
        real(c_float) :: back(4), q(4)
        logical :: up_plain

        if (allocated(target%channels)) then
            do c = 1, size(target%channels)
                associate (track => target%channels(c))
                    node = track%node
                    i = node
                    if (node >= 1 .and. node <= size(frame%parent)) i = mate(frame, node)
                    track%node = i
                    back = [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float]
                    up_plain = .true.
                    up = 0
                    if (i >= 1 .and. i <= size(frame%parent)) up = frame%parent(i)
                    if (up >= 1 .and. up <= size(frame%parent)) then
                        up_plain = frame%plain(up)
                        back = conjugate(frame%turn(:, up))
                    end if
                    if (allocated(track%values)) then
                        if (track%path == PATH_TRANSLATION .and. size(track%values, 1) == 3) then
                            track%values(1, :) = -track%values(1, :)
                            if (.not. up_plain) then
                                do k = 1, size(track%values, 2)
                                    track%values(:, k) = rotate(back, track%values(:, k))
                                end do
                            end if
                        else if (track%path == PATH_ROTATION .and. size(track%values, 1) == 4) then
                            track%values(2, :) = -track%values(2, :)
                            track%values(3, :) = -track%values(3, :)
                            if (i >= 1 .and. i <= size(frame%parent)) then
                                if (.not. (up_plain .and. frame%plain(i))) then
                                    do k = 1, size(track%values, 2)
                                        q = quat_mul(back, quat_mul(track%values(:, k), frame%turn(:, i)))
                                        track%values(:, k) = q
                                    end do
                                end if
                            end if
                        end if
                    end if
                end associate
            end do
        end if
        if (allocated(target%root_values)) then
            target%root_values(1, :) = -target%root_values(1, :)
            target%root_values(4, :) = -target%root_values(4, :)
        end if
        node = target%root_node
        if (node >= 1 .and. node <= size(frame%parent)) target%root_node = mate(frame, node)
    end subroutine mirror_clip

    ! Ereignisnamen durch dieselben Regeln („Schritt links“ → „Schritt rechts“); Namen ohne Treffer bleiben.
    subroutine mirror_event_names(target, rules)
        type(clip), intent(inout) :: target
        type(mirror_rule), intent(in) :: rules(:)

        integer :: e

        if (.not. allocated(target%event_names)) return
        do e = 1, size(target%event_names)
            target%event_names(e) = mirror_name(trim(target%event_names(e)), rules)
        end do
    end subroutine mirror_event_names

end module clip_mirror
