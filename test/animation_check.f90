! Area: animation
! Modultest für animation: Übergänge zwischen Zeitpunkten, Drehungen auf dem kürzesten Weg, verkettete Knoten,
! Ereignisse in Abläufen (auch über das Ende hinaus, ohne Schleife, rückwärts), Maske, Zielen nach oben und unten und
! Neigen als Mischprogramm.
program animation_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: animation
    use :: math3d, only: identity, rotation_x, rotation_z, translation
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float)
    real(c_float), parameter :: NO_TURN(4) = [0.0, 0.0, 0.0, 1.0]
    type(channel) :: track
    type(channel) :: keyed
    type(rig) :: skeleton, body
    real(c_float) :: matrices(4, 4, 2), quarter(4), half(4), q(4), p(4), posed(4, 4, 4), angle
    type(clip) :: steps
    integer :: failures, fired(16), count
    type(rig) :: chain
    real(c_float) :: held(4, 4, 2), again(4, 4, 2), led(4, 4, 2), figure(4, 4), limb(4, 4, 1), offset(4, 4, 1), expected(4, 4)
    integer :: nobody(0)
    real(c_float) :: nothing(4, 4, 0)

    failures = 0
    quarter = [0.0_c_float, 0.0_c_float, sin(PI / 4), cos(PI / 4)]       ! Vierteldrehung um z
    half = [0.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float]          ! halbe Drehung um z

    track%path = PATH_TRANSLATION
    track%times = [1.0, 2.0, 4.0]
    track%values = reshape([0.0, 0.0, 0.0, 10.0, 0.0, 0.0, 10.0, 20.0, 0.0], [3, 3])
    call check("vor dem ersten Zeitpunkt gilt der erste Wert", close_to(sample_channel(track, 0.0_c_float), [0.0, 0.0, 0.0]))
    call check("genau auf einem Zeitpunkt", close_to(sample_channel(track, 2.0_c_float), [10.0, 0.0, 0.0]))
    call check("in der Mitte zwischen zwei Zeitpunkten", close_to(sample_channel(track, 1.5_c_float), [5.0, 0.0, 0.0]))
    call check("ungleiche Abstände", close_to(sample_channel(track, 2.5_c_float), [10.0, 5.0, 0.0]))
    call check("nach dem letzten Zeitpunkt gilt der letzte Wert", close_to(sample_channel(track, 9.0_c_float), [10.0, 20.0, 0.0]))
    track%stepped = .true.
    call check("springende Werte bleiben bis zum nächsten Zeitpunkt", close_to(sample_channel(track, 1.9_c_float), [0.0, 0.0, 0.0]))

    ! Gleiche innere Schlüsselzeiten. Der Nenner ist nie null: vor der Gruppe wird gegen ihren ersten Schlüssel
    ! gemischt, ab der Zeit selbst ist ihr letzter der untere Schlüssel des folgenden Intervalls.
    keyed%path = PATH_ROTATION
    keyed%times = [0.0_c_float, 1.0_c_float, 1.0_c_float, 2.0_c_float]
    keyed%values = reshape([NO_TURN, quarter, half, NO_TURN], [4, 4])
    call check("gleiche innere Zeiten: knapp davor gegen den ersten der Gruppe", &
               close_to(sample_channel(keyed, 0.999_c_float), slerp(NO_TURN, quarter, 0.999_c_float)))
    call check("gleiche innere Zeiten: genau auf der Zeit gilt der letzte der Gruppe", &
               close_to(sample_channel(keyed, 1.0_c_float), half))
    call check("gleiche innere Zeiten: danach ist der letzte der Gruppe der untere Schlüssel", &
               close_to(sample_channel(keyed, 1.001_c_float), slerp(half, NO_TURN, 0.001_c_float)))
    ! Grenze der Duldung: Liegt die Gruppe am Anfang, liefert die erste Zeit den ersten Schlüssel.
    keyed%times = [0.5_c_float, 0.5_c_float, 1.5_c_float]
    keyed%values = reshape([NO_TURN, quarter, half], [4, 3])
    call check("Gruppe am Anfang: die erste Zeit liefert den ersten Schlüssel", &
               close_to(sample_channel(keyed, 0.5_c_float), NO_TURN))
    keyed%times = [0.0_c_float, 1.0_c_float, 1.0_c_float, 2.0_c_float]
    keyed%values = reshape([NO_TURN, quarter, half, NO_TURN], [4, 4])
    keyed%stepped = .true.
    call check("gleiche Zeiten mit STEP: genau auf der Zeit der letzte, davor der erste", &
               close_to(sample_channel(keyed, 1.0_c_float), half) .and. &
               close_to(sample_channel(keyed, 0.999_c_float), NO_TURN))
    ! Ort und Größe mischen linear, mit demselben unteren Schlüssel.
    keyed%path = PATH_TRANSLATION
    keyed%stepped = .false.
    keyed%values = reshape([0.0, 0.0, 0.0, 10.0, 0.0, 0.0, 20.0, 0.0, 0.0, 30.0, 0.0, 0.0], [3, 4])
    call check("gleiche Zeiten beim Ort: genau auf der Zeit gilt der letzte", &
               close_to(sample_channel(keyed, 1.0_c_float), [20.0, 0.0, 0.0]) .and. &
               close_to(sample_channel(keyed, 1.5_c_float), [25.0, 0.0, 0.0]) .and. &
               close_to(sample_channel(keyed, 0.5_c_float), [5.0, 0.0, 0.0]))

    q = slerp(NO_TURN, quarter, 0.5_c_float)
    call check("halber Weg zur Vierteldrehung ist eine Achteldrehung", close_to(q, [0.0, 0.0, sin(PI / 8), cos(PI / 8)]))
    call check("Anfang und Ende des Übergangs", close_to(slerp(NO_TURN, quarter, 0.0_c_float), NO_TURN) .and. &
               close_to(slerp(NO_TURN, quarter, 1.0_c_float), quarter))
    q = slerp(NO_TURN, -quarter, 0.5_c_float)
    call check("das negative Quaternion ist dieselbe Drehung: kurzer Weg", close_to(abs(q), [0.0, 0.0, sin(PI / 8), cos(PI / 8)]))
    call check("fast gleiche Drehungen ohne Division durch null", close_to(slerp(quarter, quarter, 0.3_c_float), quarter))
    call check("Quaternion als Matrix", maxval(abs(quaternion_matrix(quarter) - rotation_z(PI / 2))) < 1.0e-5)

    ! Zwei Knoten: der zweite hängt eine Einheit entlang x am ersten; der erste dreht sich im Ablauf um z.
    skeleton%parent = [0, 1]
    skeleton%translation = reshape([0.0, 0.0, 0.0, 1.0, 0.0, 0.0], [3, 2])
    skeleton%rotation = reshape([NO_TURN, NO_TURN], [4, 2])
    skeleton%scale = reshape([1.0, 1.0, 1.0, 1.0, 1.0, 1.0], [3, 2])
    allocate (skeleton%clips(1))
    skeleton%clips(1)%name = "Drehen"
    skeleton%clips(1)%duration = 2.0
    allocate (skeleton%clips(1)%channels(2))
    skeleton%clips(1)%channels(1)%node = 1
    skeleton%clips(1)%channels(1)%path = PATH_ROTATION
    skeleton%clips(1)%channels(1)%times = [0.0, 2.0]
    skeleton%clips(1)%channels(1)%values = reshape([NO_TURN, half], [4, 2])
    skeleton%clips(1)%channels(2)%node = 2
    skeleton%clips(1)%channels(2)%path = PATH_SCALE
    skeleton%clips(1)%channels(2)%times = [0.0, 2.0]
    skeleton%clips(1)%channels(2)%values = reshape([1.0, 1.0, 1.0, 3.0, 3.0, 3.0], [3, 2])

    call pose_matrices(skeleton, 0, 0.0_c_float, matrices)
    call check("Ruhelage: Kind eine Einheit entlang x", maxval(abs(matrices(:, :, 2) - translation([1.0, 0.0, 0.0]))) < 1.0e-6)

    call pose_matrices(skeleton, 1, 1.0_c_float, matrices)
    p = matmul(matrices(:, :, 2), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("Vierteldrehung des Elternknotens trägt das Kind nach y", close_to(p(1:3), [0.0, 1.0, 0.0]))
    p = matmul(matrices(:, :, 2), [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("Skalierung des Kinds (Faktor 2 zur Halbzeit) wirkt nur beim Kind", close_to(p(1:3), [0.0, 3.0, 0.0]))
    p = matmul(matrices(:, :, 1), [1.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("der Elternknoten selbst ist nur gedreht", close_to(p(1:3), [0.0, 1.0, 0.0]))

    ! Überblenden aus der Ruhelage (Ablauf 0) in die Vierteldrehung des Ablaufs 1.
    call pose_matrices(skeleton, 1, 1.0_c_float, matrices, 0, 0.0_c_float, 0.0_c_float)
    p = matmul(matrices(:, :, 2), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("Überblenden: Anteil 0 ist die alte Pose", close_to(p(1:3), [1.0, 0.0, 0.0]))
    call pose_matrices(skeleton, 1, 1.0_c_float, matrices, 0, 0.0_c_float, 1.0_c_float)
    p = matmul(matrices(:, :, 2), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("Überblenden: Anteil 1 ist die neue Pose", close_to(p(1:3), [0.0, 1.0, 0.0]))
    call pose_matrices(skeleton, 1, 1.0_c_float, matrices, 0, 0.0_c_float, 0.5_c_float)
    p = matmul(matrices(:, :, 2), [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("Überblenden: auf halbem Weg eine Achteldrehung, kein gerader Schnitt durch den Kreis", &
               close_to(p(1:3), [cos(PI / 4), sin(PI / 4), 0.0]))

    call pose_matrices(skeleton, 7, 1.0_c_float, matrices)
    call check("unbekannter Ablauf ergibt die Ruhelage", maxval(abs(matrices(:, :, 2) - translation([1.0, 0.0, 0.0]))) < 1.0e-6)

    ! Ein Ablauf für einen Teil des Gerüsts (Maske). Vier Knoten: die Wurzel, an ihr die Beine (bei x = 1) und der
    ! Rumpf (bei y = 1), am Rumpf der Arm. "Gehen" schiebt die Beine nach x = 2 und den Arm nach x = 5; "Zielen"
    ! schiebt den Arm nach z = 3 und (was nicht gelten darf) die Beine weit fort.
    body%parent = [0, 1, 1, 3]
    body%names = [character(len=NODE_NAME_LENGTH) :: "Figur", "Beine", "Rumpf", "Arm"]
    body%translation = reshape([0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 1.0, 0.0, 0.0], [3, 4])
    body%rotation = reshape([NO_TURN, NO_TURN, NO_TURN, NO_TURN], [4, 4])
    allocate (body%scale(3, 4))
    body%scale = 1.0_c_float
    allocate (body%clips(2))
    body%clips(1) = moving("Gehen", [2.0, 0.0, 0.0], [5.0, 0.0, 0.0])
    body%clips(2) = moving("Zielen", [9.0, 9.0, 9.0], [0.0, 0.0, 3.0])
    call check("Knoten finden sich beim Namen", node_find(body, "Rumpf") == 3 .and. node_find(body, "Arm") == 4 &
               .and. node_find(body, "Schweif") == 0)
    ! Eine Maske ab dem Rumpf mit Neigen darüber (layered), wie ein Animationsgraph sie schreibt.
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, posed)
    call check("Maske: Der Arm unter dem Rumpf folgt dem Ablauf darüber", close_to(posed(1:3, 4, 4), [0.0, 1.0, 3.0]))
    call check("die Beine bleiben beim Grundablauf", close_to(posed(1:3, 4, 2), [2.0, 0.0, 0.0]))
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 0.5_c_float, 0.0_c_float, 0.0_c_float, posed)
    call check("zur Hälfte eingeblendet liegt der Arm zwischen beiden", close_to(posed(1:3, 4, 4), [2.5, 1.0, 1.5]))
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, posed)
    call check("ausgeblendet gilt überall der Grundablauf", close_to(posed(1:3, 4, 4), [5.0, 1.0, 0.0]))

    ! Zielen: Rumpf und Arm drehen sich um 30 Grad nach oben, um den Ort des Rumpfs; die Beine nicht.
    angle = PI / 6
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 1.0_c_float, 0.0_c_float, angle, posed)
    call check("nach oben gezielt: Der Lauf (die z-Achse des Arms) zeigt um den Winkel nach oben", &
               close_to(posed(1:3, 3, 4), [0.0, sin(angle), cos(angle)]))
    call check("der Arm schwenkt um den Rumpf", close_to(posed(1:3, 4, 4), [0.0, 1.0 + 3.0 * sin(angle), 3.0 * cos(angle)]))
    call check("die Beine zielen nicht mit", close_to(posed(1:3, 4, 2), [2.0, 0.0, 0.0]) &
               .and. close_to(posed(1:3, 3, 2), [0.0, 0.0, 1.0]))
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 1.0_c_float, 0.0_c_float, -angle, posed)
    call check("nach unten ebenso", close_to(posed(1:3, 3, 4), [0.0, -sin(angle), cos(angle)]))
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 0.5_c_float, 0.0_c_float, angle, posed)
    call check("zur Hälfte eingeblendet um den halben Winkel", close_to(posed(1:3, 3, 4), [0.0, sin(angle / 2), cos(angle / 2)]))

    ! Neigung zur Seite (Lehnen): Rumpf und Arm drehen sich um 30 Grad um die Längsachse (+z), um den Ort des Rumpfs.
    ! Was über dem Knoten liegt, geht nach -x (die rechte Seite einer Figur, die entlang +z blickt): Die Hochachse
    ! des Arms zeigt dann nach (-sin, cos, 0). Der Arm sitzt auf der Längsachse durch den Rumpf und bleibt am Ort.
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 1.0_c_float, angle, 0.0_c_float, posed)
    call check("zur Seite geneigt: Die Hochachse des Arms kippt nach rechts (-x)", &
               close_to(posed(1:3, 2, 4), [-sin(angle), cos(angle), 0.0]) &
               .and. close_to(posed(1:3, 1, 4), [cos(angle), sin(angle), 0.0]))
    call check("der Arm auf der Längsachse bleibt am Ort, der Lauf zeigt weiter nach vorn", &
               close_to(posed(1:3, 4, 4), [0.0, 1.0, 3.0]) .and. close_to(posed(1:3, 3, 4), [0.0, 0.0, 1.0]))
    call check("die Beine neigen sich nicht mit", close_to(posed(1:3, 4, 2), [2.0, 0.0, 0.0]) &
               .and. close_to(posed(1:3, 2, 2), [0.0, 1.0, 0.0]))
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 1.0_c_float, -angle, 0.0_c_float, posed)
    call check("nach links ebenso", close_to(posed(1:3, 2, 4), [sin(angle), cos(angle), 0.0]))
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 0.5_c_float, angle, 0.0_c_float, posed)
    call check("zur Hälfte eingeblendet um die halbe Neigung", close_to(posed(1:3, 2, 4), [-sin(angle / 2), cos(angle / 2), 0.0]))
    ! Geneigt und gezielt: Die Neigung gilt zuerst, das Zielen danach um die Querachse des Modells. Der Lauf zeigt
    ! dorthin wie ohne Neigung, die Hochachse des Arms ist dazu geneigt.
    call layered(body, 1, 0.0_c_float, 3, 2, 0.0_c_float, 1.0_c_float, angle, angle, posed)
    call check("geneigt gezielt: Der Lauf zeigt wie ohne Neigung nach oben", &
               close_to(posed(1:3, 3, 4), [0.0, sin(angle), cos(angle)]) &
               .and. close_to(posed(1:3, 4, 4), [0.0, 1.0 + 3.0 * sin(angle), 3.0 * cos(angle)]))
    call check("und der Arm ist dabei zur Seite geneigt", abs(posed(1, 2, 4) + sin(angle)) < 1.0e-4)

    ! Ereignisse: bei 0, 0,5 und 1,5 Sekunden eines Ablaufs von 2 Sekunden, dazu eines genau am Ende.
    steps%duration = 2.0_c_float
    call add_event(steps, 0.0_c_float, "Start")
    call add_event(steps, 0.5_c_float, "Schritt")
    call add_event(steps, 1.5_c_float, "Schritt")
    call check("Ereignisse hängen am Ablauf", size(steps%event_times) == 3 .and. steps%event_names(2) == "Schritt")
    call crossed_events(steps%event_times, 0.0_c_float, 0.4_c_float, 2.0_c_float, .true., fired, count)
    call check("vom Beginn an: das Ereignis bei 0", count == 1 .and. fired(1) == 1)
    call crossed_events(steps%event_times, 0.4_c_float, 0.5_c_float, 2.0_c_float, .true., fired, count)
    call check("dann der Schritt bei 0,5, einmal", count == 1 .and. fired(1) == 2)
    call crossed_events(steps%event_times, 0.9_c_float, 0.6_c_float, 2.0_c_float, .true., fired, count)
    call check("nichts dazwischen", count == 0)
    call crossed_events(steps%event_times, 1.9_c_float, 0.4_c_float, 2.0_c_float, .true., fired, count)
    call check("in Schleife über das Ende: wieder das bei 0", count == 1 .and. fired(1) == 1)
    call crossed_events(steps%event_times, 0.2_c_float, 4.5_c_float, 2.0_c_float, .true., fired, count)
    call check("mehrere Runden in einem Schritt: jedes so oft, wie es überschritten wird, der Reihe nach", count == 7 &
               .and. all(fired(:7) == [2, 3, 1, 2, 3, 1, 2]))
    call crossed_events(steps%event_times, 1.0_c_float, -0.6_c_float, 2.0_c_float, .true., fired, count)
    call check("rückwärts: der Schritt bei 0,5", count == 1 .and. fired(1) == 2)
    call add_event(steps, 2.0_c_float, "Ende")
    call crossed_events(steps%event_times, 1.8_c_float, 0.5_c_float, 2.0_c_float, .false., fired, count)
    call check("ohne Schleife: am Ende das Ereignis dort", count == 1 .and. fired(1) == 4)
    call crossed_events(steps%event_times, 2.0_c_float, 0.5_c_float, 2.0_c_float, .false., fired, count)
    call check("und danach, am Ende stehend, nicht noch einmal", count == 0)
    call crossed_events(steps%event_times, 0.3_c_float, 0.0_c_float, 2.0_c_float, .true., fired, count)
    call check("angehalten: nichts", count == 0)

    ! Knoten folgen Entities (held_pose, hold_pose). Ein Gerüst aus zwei Knoten: der erste bei (0, 1, 0), sein Kind
    ! 0,5 darüber. Der gehaltene Stand aus der Ruhelage sind diese beiden Verschiebungen.
    chain%parent = [0, 1]
    chain%translation = reshape([0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, 0.5_c_float, 0.0_c_float], [3, 2])
    chain%rotation = reshape([NO_TURN, NO_TURN], [4, 2])
    chain%scale = reshape([1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float], [3, 2])
    allocate (chain%clips(0))
    call pose_matrices(chain, 0, 0.0_c_float, matrices)
    call hold_pose(chain, matrices, held)
    call check("gehaltener Stand der Ruhelage: je Knoten seine Lage zum Elternknoten", &
               maxval(abs(held(:, :, 1) - translation([0.0_c_float, 1.0_c_float, 0.0_c_float]))) < 1.0e-6 &
               .and. maxval(abs(held(:, :, 2) - translation([0.0_c_float, 0.5_c_float, 0.0_c_float]))) < 1.0e-6)
    figure = translation([1.0_c_float, 0.0_c_float, 0.0_c_float])
    call held_pose(chain, held, figure, nobody, nothing, nothing, again)
    call check("ohne Glied ergibt der gehaltene Stand wieder die Pose", maxval(abs(again - matrices)) < 1.0e-6)
    ! Die Entity des Gerüsts steht bei (1, 0, 0). Das Glied steht bei (2, 3, 4), um 90 Grad um x gedreht (y wird
    ! zu z, z zu -y); der Knoten sitzt 0,25 unter seiner Mitte. Von Hand: Der Knoten liegt in der Welt bei
    ! (2, 3, 4) + (0, 0, -0,25), im Raum des Modells also bei (1, 3, 3,75), gedreht wie das Glied.
    limb(:, :, 1) = matmul(translation([2.0_c_float, 3.0_c_float, 4.0_c_float]), rotation_x(PI / 2))
    offset(:, :, 1) = translation([0.0_c_float, -0.25_c_float, 0.0_c_float])
    call held_pose(chain, held, figure, [1], limb, offset, led)
    expected = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
                        0.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                        0.0_c_float, -1.0_c_float, 0.0_c_float, 0.0_c_float, &
                        1.0_c_float, 3.0_c_float, 3.75_c_float, 1.0_c_float], [4, 4])
    call check("Knoten mit Glied, um 90 Grad um x gedreht: die von Hand gerechnete Matrix", &
               maxval(abs(led(:, :, 1) - expected)) < 1.0e-5)
    ! Das Kind ohne Glied folgt mit seiner gehaltenen Lage: 0,5 entlang der y-Achse des Knotens, die jetzt nach z
    ! zeigt, also bei (1, 3, 4,25), gedreht wie sein Elternknoten.
    expected(1:3, 4) = [1.0_c_float, 3.0_c_float, 4.25_c_float]
    call check("ein Kind ohne Glied folgt mit seiner gehaltenen Lage", maxval(abs(led(:, :, 2) - expected)) < 1.0e-5)
    ! Folgt das Kind einem Glied und der Elternknoten nicht, steht der Elternknoten in Ruhe und das Kind am Glied.
    call held_pose(chain, held, figure, [2], limb, offset, again)
    expected(1:3, 4) = [1.0_c_float, 3.0_c_float, 3.75_c_float]
    call check("ein Kind mit Glied unter einem Elternknoten ohne", maxval(abs(again(:, :, 1) - matrices(:, :, 1))) < 1.0e-6 &
               .and. maxval(abs(again(:, :, 2) - expected)) < 1.0e-5)
    ! Lösen: Der Stand der geführten Pose wird festgehalten; ohne Glied ergibt er dieselbe Pose, auch wenn das
    ! Glied danach woanders ist. Das Kind hat seine Lage zum Elternknoten behalten.
    call hold_pose(chain, led, held)
    call held_pose(chain, held, figure, nobody, nothing, nothing, again)
    call check("Lösen hält den Stand", maxval(abs(again - led)) < 1.0e-5)
    call check("das Kind steht dabei zum Elternknoten wie zuvor", &
               maxval(abs(held(:, :, 2) - translation([0.0_c_float, 0.5_c_float, 0.0_c_float]))) < 1.0e-5)
    ! Der gehaltene Stand gilt im Raum des Modells: Steht die Entity woanders, bleibt die Pose dieselbe.
    call held_pose(chain, held, identity(), nobody, nothing, nothing, again)
    call check("der gehaltene Stand hängt nicht am Ort der Entity", maxval(abs(again - led)) < 1.0e-5)

    ! Zurück zum Ablauf (pose_matrices mit einem gehaltenen Stand als Quelle): Der Stand von eben hält den ersten
    ! Knoten bei (1; 3; 3,75), um 90 Grad um x gedreht; die Ruhelage hat ihn bei (0; 1; 0) ungedreht.
    call pose_matrices(chain, 0, 0.0_c_float, again, source=held, source_share=0.0_c_float)
    call check("aus dem gehaltenen Stand: Anteil 0 ist genau der Stand", maxval(abs(again - led)) < 1.0e-5)
    call pose_matrices(chain, 0, 0.0_c_float, again, source=held, source_share=1.0_c_float)
    call check("Anteil 1 ist genau die Pose des Ablaufs", maxval(abs(again - matrices)) < 1.0e-6)
    ! Auf halbem Weg von Hand: Ort in der Mitte (0,5; 2; 1,875), um 45 Grad um x gedreht; das Kind 0,5 entlang der
    ! gedrehten y-Achse (0; 0,7071; 0,7071) weiter.
    call pose_matrices(chain, 0, 0.0_c_float, again, source=held, source_share=0.5_c_float)
    expected = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
                        0.0_c_float, sqrt(0.5_c_float), sqrt(0.5_c_float), 0.0_c_float, &
                        0.0_c_float, -sqrt(0.5_c_float), sqrt(0.5_c_float), 0.0_c_float, &
                        0.5_c_float, 2.0_c_float, 1.875_c_float, 1.0_c_float], [4, 4])
    call check("auf halbem Weg: Ort in der Mitte, halbe Drehung", maxval(abs(again(:, :, 1) - expected)) < 1.0e-5)
    expected(1:3, 4) = [0.5_c_float, 2.0_c_float + 0.5_c_float * sqrt(0.5_c_float), 1.875_c_float + 0.5_c_float * sqrt(0.5_c_float)]
    call check("und das Kind folgt dem Elternknoten", maxval(abs(again(:, :, 2) - expected)) < 1.0e-5)

    ! Gespiegelte Figur: Der gehaltene Stand hat eine negative Determinante, die Ruhelage eine negative Größe auf
    ! x. Ohne das Vorzeichen aus der Determinante stünde die Größe bei Anteil 0,5 auf null (flaches Netz,
    ! singuläre Normalen); mit ihm bleibt sie -1.
    chain%scale(1, 1) = -1.0_c_float
    call pose_matrices(chain, 0, 0.0_c_float, matrices)
    call hold_pose(chain, matrices, held)
    call pose_matrices(chain, 0, 0.0_c_float, again, source=held, source_share=0.5_c_float)
    call check("gespiegelter gehaltener Stand: halb zur Ruhelage keine flache Geometrie", &
               abs(again(1, 1, 1) + 1.0_c_float) < 1.0e-5 .and. abs(again(2, 2, 1) - 1.0_c_float) < 1.0e-5 &
               .and. abs(again(3, 3, 1) - 1.0_c_float) < 1.0e-5)

    if (failures > 0) then
        print '(a, i0, a)', "animation_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "animation_check: alle Prüfungen bestanden"

contains

    ! Ein Ablauf über einem Teil des Gerüsts als Mischprogramm: Maske ab root mit Gewicht weight, danach Neigen um
    ! lean und pitch mit demselben Gewicht, wie ein Animationsgraph es schreibt.
    subroutine layered(skeleton, base_clip, base_time, root, layer_clip, layer_time, weight, lean, pitch, posed)
        type(rig), intent(in) :: skeleton
        integer, intent(in) :: base_clip, root, layer_clip
        real(c_float), intent(in) :: base_time, layer_time, weight, lean, pitch
        real(c_float), intent(out) :: posed(:, :, :)

        integer, parameter :: NO_EXCEPT(0) = 0
        type(mix_plan) :: plan
        type(mix_work) :: work
        real(c_float) :: mask(size(skeleton%parent), 1)

        call subtree_mask(skeleton, root, NO_EXCEPT, mask(:, 1))
        plan%player_clip(1:2) = [base_clip, layer_clip]
        plan%player_time(1:2) = [base_time, layer_time]
        plan%ramp(1:3) = [weight, lean, pitch]
        plan%mask_root(1) = root
        plan%steps = 4
        plan%op_code(1:4) = [MIX_POSE, MIX_POSE, MIX_MASK, MIX_TILT]
        plan%op_out(1:4) = [1, 2, 1, 0]
        plan%op_a(1:4) = [1, 2, 1, 0]
        plan%op_b(1:4) = [0, 0, 2, 3]
        plan%op_c(1:4) = [0, 0, 0, 1]
        plan%op_ramp(1:4) = [0, 0, 1, 2]
        plan%op_mask(1:4) = [0, 0, 1, 1]
        call reserve_mix(work, size(skeleton%parent))
        call run_plan(skeleton, plan, mask, work, posed)
    end subroutine layered

    ! Ein Ablauf, der die Beine (Knoten 2) und den Arm (Knoten 4) an feste Orte schiebt.
    function moving(name, legs, arm) result(made)
        character(len=*), intent(in) :: name
        real, intent(in) :: legs(3), arm(3)
        type(clip) :: made

        made%name = name
        made%duration = 1.0_c_float
        allocate (made%channels(2))
        made%channels(1)%node = 2
        made%channels(1)%path = PATH_TRANSLATION
        made%channels(1)%times = [0.0_c_float]
        made%channels(1)%values = reshape(real(legs, c_float), [3, 1])
        made%channels(2)%node = 4
        made%channels(2)%path = PATH_TRANSLATION
        made%channels(2)%times = [0.0_c_float]
        made%channels(2)%values = reshape(real(arm, c_float), [3, 1])
    end function moving

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-5_c_float
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program animation_check
