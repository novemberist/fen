! Area: navigation
! Modultest für nav_grid: Gitter aus Böden in Lagen, Abstand zu Kanten, Wegsuche um Hindernisse, über Rampen in ein
! anderes Stockwerk und um dünne Wände, die nur als getrennte Verbindungen bekannt sind; Sichtlinien und Deckung
! hinter Mauern und unter Decken; Türen, die sich öffnen, schließen und verschließen lassen; Leitern auf ein Dach.
program nav_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: nav_grid
    implicit none

    integer, parameter :: N = 40
    real(c_float), parameter :: CORNER(2) = [-20.0_c_float, -20.0_c_float]
    type(nav_field) :: field, moved, back
    real(c_float) :: heights(2, N, N), points(3, MAX_PATH_POINTS), before(3, MAX_PATH_POINTS), height, length
    real(c_float) :: single(3, 1)
    integer :: counts(N, N), crossed(MAX_PATH_POINTS), before_count, one
    logical :: walkable, all_walkable, through_gap, over_ramp, truncated
    integer :: failures, checks, count, k, i, j, door, ladder, foot

    failures = 0
    checks = 0
    ! Ebener Boden von 40 mal 40 Einheiten (Zellen von 1), Ecke bei (-20, -20). Quer hindurch eine Mauer bei
    ! x von 0 bis 1 (3 hoch), mit einer Lücke bei z von 10 bis 14; dazu ein Loch im Boden bei x 8..10, z -10..-8.
    heights = 0.0_c_float
    counts = 1
    heights(1, 21, :) = 3.0_c_float
    heights(1, 21, 31:34) = 0.0_c_float
    counts(29:30, 11:12) = 0
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)

    call field%height_at(-10.5_c_float, 1.0_c_float, 0.5_c_float, height, walkable)
    call check("freier Boden ist begehbar", walkable .and. height == 0.0_c_float)
    call field%height_at(0.5_c_float, 4.0_c_float, 0.5_c_float, height, walkable)
    call check("auf der Mauer steht niemand: Rundum fällt sie zu steil ab", .not. walkable)
    call field%height_at(-0.5_c_float, 1.0_c_float, 0.5_c_float, height, walkable)
    call check("die Zelle neben der Mauer ist zu nah an ihr", .not. walkable)
    call field%height_at(-1.5_c_float, 1.0_c_float, 0.5_c_float, height, walkable)
    call check("eine Zelle weiter geht es", walkable)
    call field%height_at(7.5_c_float, 1.0_c_float, -9.5_c_float, height, walkable)
    call check("auch vom Loch hält die Figur Abstand", .not. walkable)
    call field%height_at(100.0_c_float, 1.0_c_float, 0.0_c_float, height, walkable)
    call check("außerhalb des Gitters ist nichts begehbar", .not. walkable)

    call field%find_path(at(-10.5, 1.0, -5.5), at(-3.5, 1.0, -5.5), points, count)
    call check("freie Sicht: ein einziger Wegpunkt, das Ziel", count == 1 .and. abs(points(1, 1) + 3.5_c_float) < 1.0e-4 &
               .and. abs(points(3, 1) + 5.5_c_float) < 1.0e-4)

    call field%find_path(at(-10.5, 1.0, -5.5), at(10.5, 1.0, -5.5), points, count, truncated=truncated)
    call check("um die Mauer herum gibt es einen vollständigen Weg", count >= 2 .and. .not. truncated)
    call walk(at(-10.5, 1.0, -5.5))
    call check("alle Wegpunkte liegen auf begehbarem Boden", all_walkable)
    call check("der Weg endet am Ziel", abs(points(1, count) - 10.5_c_float) < 1.0e-4 &
               .and. abs(points(3, count) + 5.5_c_float) < 1.0e-4)
    ! Geradeaus wären es 21; durch die Lücke bei z = 12 sind es gut 40. Viel länger wäre ein Umweg.
    call check("der Weg ist nahe am kürzesten durch die Lücke", length > 38.0_c_float .and. length < 46.0_c_float)
    call check("geglättet: wenige Wegpunkte statt einer je Zelle", count <= 6)
    ! Reicht der Ausgabepuffer für einen Punkt, ist das der letzte sichtbare; ihn durch das Ziel zu ersetzen
    ! führte geradewegs durch die Mauer.
    call field%find_path(at(-10.5, 1.0, -5.5), at(10.5, 1.0, -5.5), single, one, truncated=truncated)
    call check("knapper Ausgabepuffer: der eine Punkt liegt diesseits der Mauer, nicht auf dem Ziel", &
               one == 1 .and. single(1, 1) < 0.0_c_float .and. truncated)
    ! Ziel auf der Mauer, Start in der begehbaren Zelle davor: Der Weg endet an der Ersatzzelle, nicht auf
    ! den Koordinaten des unbegehbaren Ziels.
    call field%height_at(-1.5_c_float, 1.0_c_float, -5.5_c_float, height, walkable)
    call field%find_path(at(-1.5, 1.0, -5.5), at(0.5, 1.0, -5.5), points, count)
    call check("Ziel unbegehbar: der Weg endet an der Ersatzzelle, nicht auf der Wand", walkable .and. count == 1 .and. &
               abs(points(1, 1) + 1.5_c_float) < 1.0e-4 .and. abs(points(3, 1) + 5.5_c_float) < 1.0e-4)

    ! Sichtlinien: Die Mauer verdeckt, die Lücke und das Loch im Boden nicht.
    call check("Sicht: über freien Boden", field%sees(at(-10.5, 0.0, -5.5), at(-3.5, 0.0, -5.5)))
    call check("Sicht: nicht durch die Mauer", .not. field%sees(at(-10.5, 0.0, -5.5), at(10.5, 0.0, -5.5)) &
               .and. .not. field%sees(at(10.5, 0.0, -5.5), at(-10.5, 0.0, -5.5)))
    call check("Sicht: durch die Lücke", field%sees(at(-5.5, 0.0, 12.5), at(5.5, 0.0, 12.5)))
    call check("Sicht: über das Loch hinweg", field%sees(at(5.5, 0.0, -9.5), at(12.5, 0.0, -9.5)))
    call check("Sicht: über die Mauer hinweg von weit oben", field%sees(at(-10.5, 0.0, -5.5), at(10.5, 0.0, -5.5), &
                                                                         eye=8.0_c_float))
    ! Deckung: Wer östlich der Lücke steht und von Osten durch sie gesehen wird, geht durch die Lücke hinter die Mauer.
    call field%find_cover(at(3.5, 0.0, 12.5), at(15.5, 0.0, 12.5), 15.0_c_float, points, count)
    call walk(at(3.5, 0.0, 12.5))
    call check("Deckung hinter der Mauer, nah an der Lücke", count >= 1 .and. all_walkable .and. length <= 15.5_c_float)
    if (count >= 1) call check("die Deckung liegt westlich der Mauer und ist vom Gegner aus nicht zu sehen", &
                               points(1, count) < 0.0_c_float .and. .not. field%sees(points(:, count), at(15.5, 0.0, 12.5)))
    call field%find_cover(at(5.5, 0.0, -5.5), at(15.5, 0.0, -5.5), 10.0_c_float, points, count)
    call check("keine Deckung in Reichweite: kein Ergebnis", count == 0)
    call field%find_cover(at(5.5, 0.0, -5.5), at(15.5, 0.0, -5.5), 60.0_c_float, points, count)
    call walk(at(5.5, 0.0, -5.5))
    call check("mit großer Reichweite: durch die Lücke hinter die Mauer", count >= 2 .and. through_gap &
               .and. length <= 60.5_c_float)
    if (count >= 1) call check("und endet westlich der Mauer", points(1, count) < 0.0_c_float)
    call field%find_cover(at(-5.5, 0.0, -5.5), at(15.5, 0.0, -5.5), 10.0_c_float, points, count)
    call check("schon gedeckt: bleibt, wo er ist", count == 1 .and. abs(points(1, 1) + 5.5_c_float) < 0.51_c_float &
               .and. abs(points(3, 1) + 5.5_c_float) < 0.51_c_float)

    ! Die Lücke zumauern: kein Weg mehr.
    heights(1, 21, :) = 3.0_c_float
    counts = 1
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)
    call field%find_path(at(-10.5, 1.0, -5.5), at(10.5, 1.0, -5.5), points, count)
    call check("ohne Lücke gibt es keinen Weg", count == 0)

    ! Auf freiem Feld gibt es keine Deckung.
    heights = 0.0_c_float
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)
    call field%find_cover(at(0.5, 0.0, 0.5), at(10.5, 0.0, 10.5), 30.0_c_float, points, count)
    call check("auf freiem Feld keine Deckung", count == 0)

    ! Eine Rampe statt der Mauer: Höhen steigen sanft, also begehbar.
    do k = 1, N
        heights(1, k, :) = 0.2_c_float * real(k, c_float)
    end do
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)
    call field%find_path(at(-10.5, 3.0, -5.5), at(10.5, 7.0, -5.5), points, count)
    call check("eine sanfte Steigung geht die Figur hinauf", count == 1 .and. abs(points(2, 1) - 6.2_c_float) < 1.0e-3)

    ! Eine dünne Wand, die den Höhen nicht anzusehen ist: ebener Boden, aber zwischen x = 0 und x = 1 ist jede
    ! Verbindung getrennt, außer bei z von 10 bis 14.
    heights = 0.0_c_float
    counts = 1
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    do j = 1, N
        if (j >= 31 .and. j <= 34) cycle
        call field%cut(1, 20, j, TO_EAST)
    end do
    call check("getrennt ist in beiden Richtungen", field%neighbour(1, 20, 5, 1, 0) == 0 &
               .and. field%neighbour(1, 21, 5, -1, 0) == 0 .and. field%neighbour(1, 20, 32, 1, 0) == 1)
    call check("am Ende der Wand geht es nicht schräg um die Ecke", field%neighbour(1, 20, 30, 1, 1) == 0 &
               .and. field%neighbour(1, 20, 31, 1, 1) == 1)
    call field%settle(1)
    call field%height_at(-0.5_c_float, 1.0_c_float, -5.5_c_float, height, walkable)
    call check("von der dünnen Wand hält die Figur Abstand", .not. walkable)
    call field%find_path(at(-10.5, 1.0, -5.5), at(10.5, 1.0, -5.5), points, count)
    call walk(at(-10.5, 1.0, -5.5))
    call check("um die dünne Wand führt der Weg durch die Lücke", count >= 2 .and. through_gap &
               .and. length > 38.0_c_float .and. length < 46.0_c_float)

    ! Zwei Stockwerke: unten überall Boden auf 0, darüber eine Decke auf 3 für x von -10 bis 5 und z von -10 bis 10.
    ! Östlich davon führt eine Rampe von 3 hinab auf 0 (x von 5 bis 15, z von -2 bis 2); unter ihr ist kein Platz.
    heights = 0.0_c_float
    counts = 1
    do j = 11, 30
        do i = 11, 25
            counts(i, j) = 2
            heights(1, i, j) = 3.0_c_float
        end do
    end do
    do i = 26, 35
        heights(1, i, 19:22) = 3.0_c_float - 0.3_c_float * real(i - 25, c_float)
    end do
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)
    call field%height_at(-2.5_c_float, 4.0_c_float, 0.5_c_float, height, walkable)
    call check("über der Decke gilt das obere Stockwerk", walkable .and. abs(height - 3.0_c_float) < 1.0e-5)
    call field%height_at(-2.5_c_float, 1.0_c_float, 0.5_c_float, height, walkable)
    call check("unter der Decke das untere", walkable .and. height == 0.0_c_float)
    call field%height_at(-9.5_c_float, 4.0_c_float, 0.5_c_float, height, walkable)
    call check("vom Rand der Decke hält die Figur Abstand", .not. walkable)
    call field%find_path(at(-15.5, 1.0, 0.5), at(-2.5, 1.0, 0.5), points, count)
    call check("unten geht es geradewegs unter die Decke", count == 1 .and. points(2, 1) == 0.0_c_float)
    call field%find_path(at(-15.5, 1.0, 0.5), at(-2.5, 4.0, 0.5), points, count)
    call walk(at(-15.5, 1.0, 0.5))
    call check("nach oben führt der Weg über die Rampe", count >= 3 .and. over_ramp &
               .and. abs(points(2, count) - 3.0_c_float) < 1.0e-5)
    ! Außen herum zur Rampe (x = 15), hinauf und zurück: deutlich länger als die 13 in der Luftlinie.
    call check("der Weg nach oben ist der Umweg über die Rampe", length > 45.0_c_float .and. length < 75.0_c_float)
    call field%find_path(at(-2.5, 4.0, 0.5), at(-2.5, 1.0, 0.5), points, count)
    call check("von oben nach unten an denselben Ort: auch das geht nur über die Rampe", count >= 3 &
               .and. points(2, count) == 0.0_c_float)

    ! Unter der Decke ist Deckung vor jemandem, der oben an ihrem Rand steht; draußen sieht er einen.
    call check("vom Rand der Decke sieht man hinab ins Freie", field%sees(at(-8.5, 4.0, 0.5), at(-15.5, 0.0, 0.5)))
    call check("aber nicht unter die Decke", .not. field%sees(at(-8.5, 4.0, 0.5), at(-4.5, 0.0, 0.5)))
    call check("unter der Decke sieht man waagerecht ins Freie", field%sees(at(-4.5, 0.0, 0.5), at(-15.5, 0.0, 0.5)))
    call field%find_cover(at(-15.5, 0.0, 0.5), at(-8.5, 4.0, 0.5), 20.0_c_float, points, count)
    call walk(at(-15.5, 0.0, 0.5))
    call check("Deckung unter dem Rand der Decke", count >= 1 .and. all_walkable .and. length <= 20.5_c_float)
    ! Der Rand der Decke verdeckt schon den Boden gleich vor dem Haus: Dort ist die nächste Deckung.
    if (count >= 1) call check("unten, am Haus, und von oben nicht zu sehen", points(2, count) == 0.0_c_float &
                               .and. points(1, count) > -12.0_c_float .and. points(1, count) < 5.0_c_float &
                               .and. .not. field%sees(points(:, count), at(-8.5, 4.0, 0.5)))

    ! Ohne Rampe ist das obere Stockwerk eine Insel; keep behält nur, was vom Boden aus erreichbar ist.
    do i = 26, 35
        heights(1, i, 19:22) = 0.0_c_float
    end do
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)
    call field%find_path(at(-15.5, 1.0, 0.5), at(-2.5, 4.0, 0.5), points, count)
    call check("ohne Rampe gibt es keinen Weg nach oben", count == 0)
    call field%height_at(-2.5_c_float, 4.0_c_float, 0.5_c_float, height, walkable)
    call check("die Insel gilt zunächst als begehbar", walkable)
    call field%keep(at(-15.5, 1.0, 0.5))
    call field%height_at(-2.5_c_float, 4.0_c_float, 0.5_c_float, height, walkable)
    call check("nach keep nicht mehr", .not. walkable)
    call field%height_at(-2.5_c_float, 1.0_c_float, 0.5_c_float, height, walkable)
    call check("der Boden darunter bleibt", walkable)

    ! Türen: eine dünne Wand bei x = 0 quer durchs Feld, eine Tür darin bei z von 10 bis 13, ein offener Durchgang
    ! weit im Süden (z von -20 bis -18) für den Umweg.
    heights = 0.0_c_float
    counts = 1
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    do j = 3, N
        call field%cut(1, 20, j, TO_EAST)
    end do
    door = field%add_door(at(-0.2, -1.0, 10.0), at(0.2, 1.0, 13.0))
    call field%settle(1)
    call check("eine Tür entsteht und ist zu, wie die Wand", door == 1 .and. .not. field%door_open(door) &
               .and. field%neighbour(1, 20, 32, 1, 0) == 0)
    call check("eine Tür ohne Verbindungen gibt es nicht", field%add_door(at(5.2, -1.0, 10.0), at(5.4, 1.0, 12.0)) == 0)
    call field%height_at(-0.5_c_float, 0.0_c_float, 11.5_c_float, height, walkable)
    call check("vor der geschlossenen Tür kann man stehen", walkable)
    call field%height_at(-0.5_c_float, 0.0_c_float, 5.5_c_float, height, walkable)
    call check("an der Wand daneben nicht", .not. walkable)
    ! Nur 2 cm diesseits und jenseits der geschnittenen Wand: kürzer als eine Viertelzelle, also ohne
    ! Zwischenpunkt; der Blick darf trotzdem nicht hindurchgehen.
    call check("kurze Sicht über die Wand: verdeckt", &
               .not. field%sees(at(-0.01, 0.0, 0.5), at(0.01, 0.0, 0.5)))
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call walk(at(-10.5, 0.0, 11.5))
    call check("geschlossene Tür: Umweg durch den Süden", count >= 2 .and. length > 55.0_c_float)
    call check("geschlossene Tür verdeckt", .not. field%sees(at(-5.5, 0.0, 11.5), at(5.5, 0.0, 11.5)))
    call field%set_door(door, .true.)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call walk(at(-10.5, 0.0, 11.5))
    call check("offene Tür: geradewegs hindurch", field%door_open(door) .and. count >= 1 .and. length < 22.0_c_float)
    call check("durch die offene Tür sieht man", field%sees(at(-5.5, 0.0, 11.5), at(5.5, 0.0, 11.5)))
    call field%set_door(door, .false.)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=5.0_c_float, doors=crossed)
    call walk(at(-10.5, 0.0, 11.5))
    call check("wer Türen öffnen kann, geht durch die geschlossene, wenn der Umweg länger ist", &
               count >= 2 .and. length < 25.0_c_float .and. any(crossed(:count) == door))
    call check("und die Tür bleibt dabei zu", .not. field%door_open(door) .and. field%neighbour(1, 20, 32, 1, 0) == 0)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=100.0_c_float, doors=crossed)
    call walk(at(-10.5, 0.0, 11.5))
    call check("ist das Öffnen teurer als der Umweg, geht es außen herum", count >= 2 .and. length > 55.0_c_float &
               .and. all(crossed(:count) == 0))
    ! Ohne Durchgang im Süden: zu ist zu, außer für wen Türen kein Hindernis sind.
    call field%cut(1, 20, 1, TO_EAST)
    call field%cut(1, 20, 2, TO_EAST)
    call field%settle(1)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call check("ohne Umweg und mit geschlossener Tür kein Weg", count == 0)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=100.0_c_float)
    call check("mit Aufschlag durch die geschlossene Tür", count >= 2)
    ! Verschlossen: ein dritter Zustand. Kein Weg hindurch, auch nicht mit Aufschlag; öffnen lässt sie sich nicht;
    ! begehbar bleibt alles, vor ihr und hinter ihr, auch wenn keep nur das Erreichbare behält.
    before = points
    before_count = count
    call field%lock_door(door, .true.)
    call check("eine verschlossene Tür ist verschlossen und zu", field%door_locked(door) .and. .not. field%door_open(door))
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=100.0_c_float)
    call check("verschlossen: auch mit Aufschlag kein Weg", count == 0)
    call field%find_path(at(-10.5, 0.0, 11.5), at(-0.5, 0.0, 11.5), points, count, door_cost=100.0_c_float)
    call check("bis vor die verschlossene Tür führt der Weg weiter", count >= 1)
    call field%set_door(door, .true.)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call check("verschlossen lässt sie sich nicht öffnen", count == 0 .and. .not. field%door_open(door))
    call field%keep(at(-10.5, 0.0, 11.5))
    call field%height_at(10.5_c_float, 0.0_c_float, 11.5_c_float, height, walkable)
    call check("hinter der verschlossenen Tür bleibt der Boden begehbar, auch mit keep", walkable)
    call field%find_path(at(10.5, 0.0, 11.5), at(5.5, 0.0, -5.5), points, count)
    call check("und wer dort steht, findet seine Wege diesseits der Tür", count >= 1)
    call field%lock_door(door, .false.)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call check("aufgeschlossen ist sie eine geschlossene Tür: ohne Aufschlag kein Weg", &
               count == 0 .and. .not. field%door_locked(door))
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=100.0_c_float)
    call check("mit Aufschlag derselbe Weg wie vor dem Verschließen, Zahl für Zahl", &
               count == before_count .and. all(points(:, :count) == before(:, :count)))
    ! Eine offene Tür schließt beim Verschließen.
    call field%set_door(door, .true.)
    call field%lock_door(door, .true.)
    call field%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call check("eine offene Tür schließt, wenn sie verschlossen wird", count == 0 .and. .not. field%door_open(door))
    call check("eine Tür, die es nicht gibt, ist nicht verschlossen", .not. field%door_locked(7))

    ! Leiter: ein massiver Block von 3 Höhe (x von 5 bis 15, z von -2 bis 2) auf ebenem Boden, eine Leiter an seiner
    ! Westseite vom Boden bei x = 3,5 auf das Dach bei x = 6,5.
    heights = 0.0_c_float
    counts = 1
    heights(1, 26:35, 19:22) = 3.0_c_float
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    call field%settle(1)
    call field%keep(at(-10.5, 0.0, 0.5))
    call field%find_path(at(-10.5, 0.0, 0.5), at(10.5, 3.0, 0.5), points, count)
    call check("ohne Leiter kein Weg aufs Dach", count == 0 .or. points(2, max(count, 1)) < 1.0_c_float)
    call check("eine Leiter ohne Boden an einem Ende gibt es nicht", field%add_ladder(at(3.5, 0.0, 0.5), at(30.5, 3.0, 30.5)) == 0)
    ladder = field%add_ladder(at(3.5, 0.0, 0.5), at(6.5, 3.0, 0.5))
    call check("die Leiter entsteht", ladder == 1)
    call field%height_at(10.5_c_float, 3.5_c_float, 0.5_c_float, height, walkable)
    call check("über die Leiter ist das Dach erreichbar, keep behält es", walkable .and. height == 3.0_c_float)
    call field%find_path(at(-10.5, 0.0, 0.5), at(10.5, 3.0, 0.5), points, count)
    foot = 0
    do k = 1, count - 1
        if (all(abs(points(:, k) - at(3.5, 0.0, 0.5)) < 0.01_c_float) &
            .and. all(abs(points(:, k + 1) - at(6.5, 3.0, 0.5)) < 0.01_c_float)) foot = k
    end do
    call check("der Weg aufs Dach führt über die Leiter: ihr Fuß und ihr Ende sind Wegpunkte", foot > 0 &
               .and. abs(points(2, count) - 3.0_c_float) < 0.01_c_float)
    call field%find_path(at(12.5, 3.0, 0.5), at(-10.5, 0.0, 0.5), points, count)
    foot = 0
    do k = 1, count - 1
        if (all(abs(points(:, k) - at(6.5, 3.0, 0.5)) < 0.01_c_float) &
            .and. all(abs(points(:, k + 1) - at(3.5, 0.0, 0.5)) < 0.01_c_float)) foot = k
    end do
    call check("und hinab ebenso", foot > 0 .and. abs(points(2, count)) < 0.01_c_float)
    call field%remove_ladder(ladder)
    call field%height_at(10.5_c_float, 3.5_c_float, 0.5_c_float, height, walkable)
    call check("ohne die Leiter ist das Dach wieder fort", .not. walkable)

    ! Das Gitter wandert mit: Dieselbe Welt (Block mit Leiter, dazu eine Mauer bei x = 0 mit Tür) einmal um den
    ! Ursprung, einmal um 20 nach Osten verschoben. Türen und Leitern gehen mit ihren Nummern ins neue Gitter über.
    call world_heights(0)
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    do j = 1, N
        if (j < 31 .or. j > 34) call field%cut(1, 20, j, TO_EAST)
    end do
    door = field%add_door(at(-0.2, -1.0, 10.0), at(0.2, 1.0, 15.0))
    ladder = field%add_ladder(at(3.5, 0.0, 0.5), at(6.5, 3.0, 0.5))
    call field%settle(1)
    call field%set_door(door, .true.)
    call field%find_path(at(5.5, 0.0, 10.5), at(30.5, 0.0, 10.5), points, count)
    call check("im alten Gitter gibt es keinen Weg über seinen Rand hinaus", count == 0)
    call world_heights(20)
    call moved%build(CORNER + [20.0_c_float, 0.0_c_float], 1.0_c_float, heights, counts, 0.4_c_float)
    call moved%settle(1)
    call moved%carry(field)
    call check("im neuen Gitter haben Tür und Leiter ihre Nummern", moved%door_count == door &
               .and. moved%ladder_count == ladder .and. moved%door_open(door))
    call moved%find_path(at(5.5, 0.0, 10.5), at(30.5, 0.0, 10.5), points, count)
    call check("im neuen Gitter führt der Weg über die alte Grenze", count >= 1 &
               .and. abs(points(1, count) - 30.5_c_float) < 0.01_c_float)
    call moved%find_path(at(1.5, 0.0, 0.5), at(10.5, 3.0, 0.5), points, count)
    call check("die übertragene Leiter führt aufs Dach", count >= 2 .and. abs(points(2, count) - 3.0_c_float) < 0.01_c_float)
    ! Zurück: Die Tür hatte im verschobenen Gitter keine Verbindungen (ihre Mauer liegt an seinem Rand), steht aber
    ! weiter unter ihrer Nummer und bekommt sie im Gitter um den Ursprung wieder, offen wie zuvor.
    call moved%set_door(door, .false.)
    call world_heights(0)
    call back%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    do j = 1, N
        if (j < 31 .or. j > 34) call back%cut(1, 20, j, TO_EAST)
    end do
    call back%settle(1)
    call back%carry(moved)
    call back%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call check("zurück hat die Tür wieder Verbindungen, zu wie zuletzt gesetzt", count == 0 .and. back%door_count == door)
    call back%set_door(door, .true.)
    call back%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count)
    call check("und lässt sich öffnen", count >= 1)
    ! Das Schloss geht mit ins neue Gitter.
    call back%lock_door(door, .true.)
    call world_heights(0)
    call moved%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    do j = 1, N
        if (j < 31 .or. j > 34) call moved%cut(1, 20, j, TO_EAST)
    end do
    call moved%settle(1)
    call moved%carry(back)
    call moved%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=1.0_c_float)
    call check("im neuen Gitter ist die Tür verschlossen wie im alten", moved%door_locked(door) .and. count == 0)
    call moved%lock_door(door, .false.)
    call moved%find_path(at(-10.5, 0.0, 11.5), at(10.5, 0.0, 11.5), points, count, door_cost=1.0_c_float)
    call check("und lässt sich dort aufschließen", count >= 1)

    ! Die schräge Verbindung ist günstiger als die oktile Grundlinie. Der erste Schritt führt seitlich von der
    ! Grundlinie weg. Eine oktile Schätzung am Leiterfuß überschätzt dort den Rest und lässt A* am teureren Ziel enden.
    heights = 0.0_c_float
    counts = 1
    call field%build(CORNER, 1.0_c_float, heights, counts, 0.4_c_float)
    ladder = field%add_ladder(at(-8.5, 0.0, -5.5), at(1.5, 0.0, -1.5))
    call field%find_path(at(-8.5, 1.0, -6.5), at(1.5, 1.0, -1.5), points, count)
    call check("die günstigere schräge Leiter wird trotz des seitlichen ersten Schritts gewählt", &
               ladder > 0 .and. count == 2 .and. abs(points(1, 1) + 8.5_c_float) < 0.01_c_float &
               .and. abs(points(3, 1) + 5.5_c_float) < 0.01_c_float)

    if (failures == 0) then
        print '(a)', "nav_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "nav_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    ! Höhen der Welt für die Prüfung des Wanderns: ebener Boden, der Block von 3 Höhe bei x von 5 bis 15 und z von
    ! -2 bis 2; das Gitter beginnt shift Einheiten östlich von CORNER.
    subroutine world_heights(shift)
        integer, intent(in) :: shift

        integer :: first, last

        heights = 0.0_c_float
        counts = 1
        first = max(1, 26 - shift)
        last = 35 - shift
        if (last >= 1) heights(1, first:last, 19:22) = 3.0_c_float
    end subroutine world_heights

    pure function at(x, y, z) result(point)
        real, intent(in) :: x, y, z
        real(c_float) :: point(3)

        point = real([x, y, z], c_float)
    end function at

    ! Geht die Wegpunkte der letzten Suche ab: Länge im Grundriss von start aus, ob alle auf begehbarem Boden
    ! liegen, ob einer in der Lücke der Wand liegt (x um 0, z von 10 bis 14) und einer auf der Rampe.
    subroutine walk(start)
        real(c_float), intent(in) :: start(3)

        real(c_float) :: before(2), ground
        logical :: fine
        integer :: step

        length = 0.0_c_float
        all_walkable = .true.
        through_gap = .false.
        over_ramp = .false.
        before = start([1, 3])
        do step = 1, count
            call field%height_at(points(1, step), points(2, step) + 0.2_c_float, points(3, step), ground, fine)
            if (.not. fine) all_walkable = .false.
            length = length + norm2(points([1, 3], step) - before)
            before = points([1, 3], step)
            if (abs(points(1, step)) < 2.0_c_float .and. points(3, step) > 10.0_c_float &
                .and. points(3, step) < 14.0_c_float) through_gap = .true.
            if (points(1, step) > 5.0_c_float .and. abs(points(3, step)) < 2.0_c_float) over_ramp = .true.
        end do
    end subroutine walk

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        checks = checks + 1
        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program nav_check
