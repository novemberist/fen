! Area: animation
! Modultest für reach: eine Kette aus zwei Knochen an einen Punkt führen. Von Hand gerechnete Fälle (rechter Winkel,
! gestreckt, außer Reichweite, zu nah, Ziel auf der Achse, Polrichtung links und rechts, Gewicht 0 und 0,5, Drehung
! des Endes, gestrecktes Gerüst, Zwischenknoten), dann zufällige Ziele in Reichweite aus einer festen Folge (das
! Ende trifft, die Längen bleiben, das Gelenk liegt auf der Seite der Polrichtung) und ein wanderndes Ziel (kein
! Gelenk springt, auch über die Grenze der Reichweite hinweg; hart begrenzt spränge es).
program reach_check
    use, intrinsic :: iso_c_binding, only: c_float
    use, intrinsic :: iso_fortran_env, only: real64
    use :: math3d, only: identity, rotation_x, rotation_y, rotation_z, scaling, translation
    use :: reach
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float)
    real(c_float), parameter :: NO_POLE(3) = 0.0_c_float
    real(c_float), parameter :: PLAIN(3, 3) = reshape([1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0], [3, 3])
    integer, parameter :: ARM(4) = [0, 1, 2, 3]
    real(c_float) :: pose(4, 4, 4), before(4, 4, 4), long_pose(4, 4, 5), quarter(3, 3), goal(3), pole(3), away(3)
    real(c_float) :: side, largest, sharpest, finer, miss, stretch, wrong_side, span
    real(real64) :: previous, now, distance
    integer :: failures, round, seed, k, sided

    failures = 0

    ! Die Kette: Schulter im Ursprung, Ellbogen und Hand je eine Einheit weiter entlang x, ein Finger 0,2 hinter
    ! der Hand. bent(w) beugt den Ellbogen um w um z.
    call check("eine Kette: Mitte unter der Wurzel, Ende unter der Mitte", chain_fits(ARM, 1, 2, 3) .and. chain_fits(ARM, 1, 3, 4))
    call check("keine Kette: verdreht, doppelt, außerhalb", .not. chain_fits(ARM, 2, 1, 3) .and. .not. chain_fits(ARM, 1, 2, 2) &
               .and. .not. chain_fits(ARM, 0, 1, 2) .and. .not. chain_fits(ARM, 1, 2, 5))
    call check("node_under: der Knoten selbst und alles darunter", node_under(ARM, 2, 2) .and. node_under(ARM, 4, 2) &
               .and. .not. node_under(ARM, 1, 2) .and. .not. node_under(ARM, 9, 2))

    ! Rechter Winkel: Ziel (1, 1, 0) ist Wurzel 2 entfernt. Die Polrichtung entscheidet zwischen den beiden Lösungen.
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.0, 1.0, 0.0], 1.0_c_float, pose, [1.0, -1.0, 0.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("rechter Winkel, Pol rechts unten: Ellbogen bleibt bei (1, 0, 0)", near(place(pose, 2), [1.0, 0.0, 0.0]))
    call check("  die Hand liegt im Ziel", near(place(pose, 3), [1.0, 1.0, 0.0]))
    call check("  der Finger folgt der Hand: sie zeigt jetzt entlang y", near(place(pose, 4), [1.0, 1.2, 0.0]))
    call check("  die Schulter bleibt am Ort", near(place(pose, 1), [0.0, 0.0, 0.0]))
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.0, 1.0, 0.0], 1.0_c_float, pose, [-1.0, 1.0, 0.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("rechter Winkel, Pol links oben: Ellbogen bei (0, 1, 0)", near(place(pose, 2), [0.0, 1.0, 0.0]) &
               .and. near(place(pose, 3), [1.0, 1.0, 0.0]) .and. near(place(pose, 4), [1.2, 1.0, 0.0]))

    ! Gestreckt: aus gebeugter Pose auf ein Ziel in voller Länge, hart begrenzt.
    pose = bent(0.5_c_float * PI)
    call reach_chain(ARM, 1, 2, 3, [0.0, 0.0, 2.0], 1.0_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("gestreckt: Ellbogen auf halbem Weg, Hand im Ziel", near(place(pose, 2), [0.0, 0.0, 1.0], 1.0e-4_c_float) &
               .and. near(place(pose, 3), [0.0, 0.0, 2.0]))

    ! Außer Reichweite: Die Kette streckt sich in Richtung des Ziels.
    pose = bent(0.5_c_float * PI)
    call reach_chain(ARM, 1, 2, 3, [3.0, 4.0, 0.0], 1.0_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("außer Reichweite, hart: gestreckt auf das Ziel zu", near(place(pose, 3), [1.2, 1.6, 0.0]) &
               .and. near(place(pose, 2), [0.6, 0.8, 0.0], 1.0e-4_c_float))
    pose = bent(0.5_c_float * PI)
    call reach_chain(ARM, 1, 2, 3, [3.0, 4.0, 0.0], 1.0_c_float, pose, NO_POLE, DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
    call check("außer Reichweite, weich: weit draußen dasselbe", near(place(pose, 3), [1.2, 1.6, 0.0], 1.0e-4_c_float))
    ! Genau an der Grenze fehlt weich noch ein Stück: 2 - 0,1 / e = 1,96321.
    pose = bent(0.5_c_float * PI)
    call reach_chain(ARM, 1, 2, 3, [1.2, 1.6, 0.0], 1.0_c_float, pose, NO_POLE, DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
    span = 2.0 - 0.1 * exp(-1.0)
    call check("an der Grenze, weich: Abstand 1,96321 in Richtung des Ziels", near(place(pose, 3), span * [0.6, 0.8, 0.0]))
    call check("  die Knochen sind so lang wie zuvor", lengths_kept(pose, bent(0.0_c_float)))

    ! Zu nah: Ein kurzer Unterarm (halb so lang) kann sich nur bis auf 0,5 an die Schulter falten.
    pose = short_arm()
    before = pose
    call reach_chain(ARM, 1, 2, 3, [0.0, 0.1, 0.0], 1.0_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("zu nah, hart: die Hand bleibt 0,5 vor der Schulter, in Richtung des Ziels", &
               near(place(pose, 3), [0.0, 0.5, 0.0]) .and. lengths_kept(pose, before))
    pose = bent(0.5_c_float * PI)
    before = pose
    call reach_chain(ARM, 1, 2, 3, [0.0, 0.0, 0.0], 1.0_c_float, pose, NO_POLE, DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
    call check("Ziel in der Schulter: endlich, die Längen bleiben", all(abs(pose) < 10.0) .and. lengths_kept(pose, before) &
               .and. norm2(place(pose, 3)) < 0.2)

    ! Ziel auf der Achse der gestreckten Pose: Die Pose kennt keine Beugeseite, die Polrichtung sagt sie.
    ! Kosinussatz: Winkel an der Schulter mit cos = 1,5 / 2 = 0,75; Ellbogen (0,75, 0,66144, 0).
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.5, 0.0, 0.0], 1.0_c_float, pose, [0.0, 1.0, 0.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("Ziel auf der Achse, Pol oben: Ellbogen (0,75, 0,66144, 0)", near(place(pose, 2), [0.75, 0.66144, 0.0]) &
               .and. near(place(pose, 3), [1.5, 0.0, 0.0]))
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.5, 0.0, 0.0], 1.0_c_float, pose, [0.0, 0.0, -2.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("  Pol hinten: Ellbogen (0,75, 0, -0,66144)", near(place(pose, 2), [0.75, 0.0, -0.66144]) &
               .and. near(place(pose, 3), [1.5, 0.0, 0.0]))
    ! Ohne Polrichtung beugt die gestreckte Pose um eine Achse des Ellbogens; die Hand trifft trotzdem.
    pose = bent(0.0_c_float)
    before = pose
    call reach_chain(ARM, 1, 2, 3, [1.5, 0.0, 0.0], 1.0_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("  ohne Pol: Hand im Ziel, Längen bleiben", near(place(pose, 3), [1.5, 0.0, 0.0]) .and. lengths_kept(pose, before))
    ! Die Polrichtung zeigt genau zum Ziel: Sie sagt nichts; die Hand trifft, nichts wird unendlich.
    pose = bent(0.3_c_float)
    before = pose
    call reach_chain(ARM, 1, 2, 3, [0.0, 1.2, 0.0], 1.0_c_float, pose, [0.0, 3.0, 0.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("Polrichtung zeigt zum Ziel: Hand im Ziel, Längen bleiben", near(place(pose, 3), [0.0, 1.2, 0.0]) &
               .and. lengths_kept(pose, before))

    ! Polrichtung links und rechts: Ziel vorn (entlang z), der Ellbogen liegt auf der genannten Seite, gespiegelt.
    pose = bent(0.4_c_float)
    call reach_chain(ARM, 1, 2, 3, [0.0, 0.0, 1.2], 1.0_c_float, pose, [1.0, 0.0, 0.0], 0.0_c_float, PLAIN, 0.0_c_float)
    away = place(pose, 2)
    call check("Pol links (+x): Ellbogen (0,8, 0, 0,6)", near(away, [0.8, 0.0, 0.6]) .and. near(place(pose, 3), [0.0, 0.0, 1.2]))
    pose = bent(0.4_c_float)
    call reach_chain(ARM, 1, 2, 3, [0.0, 0.0, 1.2], 1.0_c_float, pose, [-1.0, 0.0, 0.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("Pol rechts (-x): gespiegelt", near(place(pose, 2), [-0.8, 0.0, 0.6]) .and. near(place(pose, 3), [0.0, 0.0, 1.2]))

    ! Ohne Polrichtung bleibt die Beugeseite der Pose: Aus einer nach +y gebeugten Pose (Hand über der Linie) liegt
    ! der Ellbogen für ein Ziel entlang x unter ihr, aus einer nach -y gebeugten darüber.
    pose = bent(0.5_c_float * PI)
    call reach_chain(ARM, 1, 2, 3, [1.5, 0.0, 0.0], 1.0_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("ohne Pol: Beugeseite der Pose bleibt (Ellbogen unten)", near(place(pose, 2), [0.75, -0.66144, 0.0]) &
               .and. near(place(pose, 3), [1.5, 0.0, 0.0]))
    pose = bent(-0.5_c_float * PI)
    call reach_chain(ARM, 1, 2, 3, [1.5, 0.0, 0.0], 1.0_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("  und gespiegelt (Ellbogen oben)", near(place(pose, 2), [0.75, 0.66144, 0.0]))

    ! Gewicht 0: nichts geschieht, Bit für Bit; auch ein Gewicht, das keine Zahl ist, und eine Kette, die keine ist.
    pose = bent(0.7_c_float)
    before = pose
    call reach_chain(ARM, 1, 2, 3, [0.3, 0.9, -0.4], 0.0_c_float, pose, [0.0, 1.0, 0.0], DEFAULT_SOFTNESS, PLAIN, 1.0_c_float)
    call check("Gewicht 0: die Pose bleibt Bit für Bit", all(pose == before))
    call reach_chain(ARM, 1, 2, 3, [0.3, 0.9, -0.4], -1.0_c_float, pose, NO_POLE, DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
    call reach_chain(ARM, 3, 2, 1, [0.3, 0.9, -0.4], 1.0_c_float, pose, NO_POLE, DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
    call check("negatives Gewicht und verdrehte Kette: ebenso", all(pose == before))

    ! Gewicht 0,5: Die gestreckte Kette entlang x soll nach (0, 2, 0), eine Vierteldrehung um z; halb ist es eine
    ! Achteldrehung.
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [0.0, 2.0, 0.0], 0.5_c_float, pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("Gewicht 0,5: Achteldrehung, Hand bei (1,41421, 1,41421, 0)", &
               near(place(pose, 3), [sqrt(2.0), sqrt(2.0), 0.0]) .and. near(place(pose, 2), [sqrt(0.5), sqrt(0.5), 0.0]))
    ! Aus gebeugter Pose halb zum rechten Winkel auf der anderen Seite: Beugung von 90 Grad auf 90 Grad anders herum
    ! wäre ein Sprung; hier bleibt die Seite, und halb gemischt ändert sich die Hand stetig mit dem Gewicht.
    largest = 0.0
    pose = bent(0.9_c_float)
    away = place(pose, 3)
    do k = 1, 100
        pose = bent(0.9_c_float)
        call reach_chain(ARM, 1, 2, 3, [-0.5, 0.4, 1.1], 0.01 * k, pose, [0.0, -1.0, 0.0], DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
        largest = max(largest, norm2(place(pose, 3) - away))
        away = place(pose, 3)
    end do
    call check("Gewicht in hundert Stufen von 0 bis 1: kein Sprung der Hand", largest < 0.04)
    call check("  und am Ende im Ziel", near(away, [-0.5, 0.4, 1.1]))

    ! Drehung des Endes. Im Fall des rechten Winkels dreht sich die Hand mit dem Unterarm um eine Vierteldrehung
    ! (Finger bei (1, 1,2, 0)). Mit der Vorgabe „unverdreht“ zeigt sie ganz wieder entlang x, halb dazwischen.
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.0, 1.0, 0.0], 1.0_c_float, pose, [1.0, -1.0, 0.0], 0.0_c_float, PLAIN, 1.0_c_float)
    call check("Drehung des Endes ganz: der Finger zeigt entlang x", near(place(pose, 4), [1.2, 1.0, 0.0]) &
               .and. near(place(pose, 3), [1.0, 1.0, 0.0]) .and. near(pose(1:3, 1, 3), [1.0, 0.0, 0.0]))
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.0, 1.0, 0.0], 1.0_c_float, pose, [1.0, -1.0, 0.0], 0.0_c_float, PLAIN, 0.5_c_float)
    call check("Drehung des Endes halb: der Finger zeigt schräg", near(place(pose, 4), [1.0 + 0.2 * sqrt(0.5), 1.0 + 0.2 * sqrt(0.5), 0.0]))
    quarter = reshape([0.0, 0.0, -1.0, 0.0, 1.0, 0.0, 1.0, 0.0, 0.0], [3, 3])     ! x zeigt nach -z
    pose = bent(0.0_c_float)
    call reach_chain(ARM, 1, 2, 3, [1.0, 1.0, 0.0], 1.0_c_float, pose, [1.0, -1.0, 0.0], 0.0_c_float, quarter, 1.0_c_float)
    call check("Drehung des Endes auf eine andere Vorgabe: der Finger zeigt nach -z", near(place(pose, 4), [1.0, 1.0, -0.2]) &
               .and. near(pose(1:3, 1:3, 3), quarter))
    call check("  Ellbogen und Hand bleiben davon unberührt", near(place(pose, 2), [1.0, 0.0, 0.0]) &
               .and. near(place(pose, 3), [1.0, 1.0, 0.0]))

    ! Ein gestrecktes Gerüst: Die Schulter ist ungleich gestreckt (x doppelt, y halb). Die Längen der Pose gelten
    ! (2 und 2), die Hand trifft, und jede Achse behält ihre Länge.
    pose = stretched()
    before = pose
    call reach_chain(ARM, 1, 2, 3, [0.5, 2.5, 1.0], 1.0_c_float, pose, [0.0, 0.0, 1.0], 0.0_c_float, PLAIN, 0.0_c_float)
    call check("gestrecktes Gerüst: Hand im Ziel, Längen der Pose bleiben", near(place(pose, 3), [0.5, 2.5, 1.0]) &
               .and. lengths_kept(pose, before))
    call check("  die Streckung der Knoten bleibt", axes_kept(pose, before))

    ! Drei ausdrücklich genannte Knoten mit einem Zwischenknoten (Schulter, Drehknochen, Ellbogen, Hand, Finger):
    ! Der Drehknochen dreht sich starr mit der Wurzel.
    long_pose(:, :, 1) = identity()
    long_pose(:, :, 2) = translation([0.5, 0.0, 0.0])
    long_pose(:, :, 3) = translation([1.0, 0.0, 0.0])
    long_pose(:, :, 4) = translation([2.0, 0.0, 0.0])
    long_pose(:, :, 5) = translation([2.2, 0.0, 0.0])
    call reach_chain([0, 1, 2, 3, 4], 1, 3, 4, [1.0, 1.0, 0.0], 1.0_c_float, long_pose, [-1.0, 1.0, 0.0], 0.0_c_float, PLAIN, &
                     0.0_c_float)
    call check("Zwischenknoten: liegt auf halbem Weg zum Ellbogen (0, 1, 0)", near(place(long_pose, 2), [0.0, 0.5, 0.0]) &
               .and. near(place(long_pose, 3), [0.0, 1.0, 0.0]) .and. near(place(long_pose, 4), [1.0, 1.0, 0.0]) &
               .and. near(place(long_pose, 5), [1.2, 1.0, 0.0]))
    ! Knoten vor der Kette und neben ihr bleiben, wie sie sind: Kette ab dem zweiten Knoten.
    long_pose(:, :, 1) = identity()
    long_pose(:, :, 2) = translation([0.5, 0.0, 0.0])
    long_pose(:, :, 3) = translation([1.0, 0.0, 0.0])
    long_pose(:, :, 4) = translation([2.0, 0.0, 0.0])
    long_pose(:, :, 5) = translation([0.0, 3.0, 0.0])
    call reach_chain([0, 1, 2, 3, 1], 2, 3, 4, [0.5, 1.2, 0.0], 1.0_c_float, long_pose, NO_POLE, 0.0_c_float, PLAIN, 0.0_c_float)
    call check("Knoten außerhalb der Kette bleiben Bit für Bit", all(long_pose(:, :, 1) == identity()) &
               .and. all(long_pose(:, :, 5) == translation([0.0, 3.0, 0.0])) .and. near(place(long_pose, 4), [0.5, 1.2, 0.0]))

    ! soft_span: stetig, wachsend, nie die volle Länge, innen genau der Abstand.
    previous = soft_span(0.0_real64, 1.0_real64, 0.6_real64, DEFAULT_SOFTNESS)
    largest = 0.0
    sided = 0
    do k = 1, 4000
        distance = 0.001_real64 * k
        now = soft_span(distance, 1.0_real64, 0.6_real64, DEFAULT_SOFTNESS)
        if (now < previous .or. now >= 1.6_real64 .or. now <= 0.4_real64) sided = sided + 1
        largest = max(largest, real(now - previous, c_float))
        if (distance > 0.5_real64 .and. distance < 1.5_real64 .and. now /= distance) sided = sided + 1
        previous = now
    end do
    call check("soft_span: wächst, bleibt zwischen 0,4 und 1,6, innen genau", sided == 0)
    call check("  nie schneller als der Abstand", largest <= 0.001001)
    call check("  hart begrenzt: genau die Grenzen", soft_span(9.0_real64, 1.0_real64, 0.6_real64, 0.0_c_float) == 1.6_real64 &
               .and. soft_span(0.1_real64, 1.0_real64, 0.6_real64, 0.0_c_float) == 0.4_real64)

    ! Zufällige Ziele in Reichweite (feste Folge), aus zufälligen Posen, mit und ohne Polrichtung: Ein Arm mit
    ! Knochen von 0,30 und 0,27 trifft genau, solange das Ziel zwischen 0,06 und 0,54 von der Schulter liegt.
    seed = 20261013
    miss = 0.0
    stretch = 0.0
    wrong_side = 0.0
    sided = 0
    do round = 1, 4000
        pose = real_arm(2.6 * roll() - 0.2, 6.0 * roll(), 3.0 * roll())
        before = pose
        away = [roll() - 0.5, roll() - 0.5, roll() - 0.5]
        away = away / norm2(away) * (0.06 + 0.48 * roll())
        goal = place(pose, 1) + away
        pole = NO_POLE
        if (mod(round, 2) == 0) pole = [roll() - 0.5, roll() - 0.5, roll() - 0.5]
        call reach_chain(ARM, 1, 2, 3, goal, 1.0_c_float, pose, pole, DEFAULT_SOFTNESS, PLAIN, 0.0_c_float)
        miss = max(miss, norm2(place(pose, 3) - goal))
        stretch = max(stretch, abs(norm2(place(pose, 2) - place(pose, 1)) - 0.30), abs(norm2(place(pose, 3) - place(pose, 2)) - 0.27), &
                      abs(norm2(place(pose, 4) - place(pose, 3)) - 0.08), norm2(place(pose, 1) - place(before, 1)))
        if (mod(round, 2) == 0) then
            ! Auf der Seite der Polrichtung, wo beide etwas sagen: quer zur Linie Schulter-Ziel gemessen.
            side = pole_side(place(pose, 1), place(pose, 2), goal, pole)
            if (side > -2.0) then
                sided = sided + 1
                wrong_side = max(wrong_side, 1.0 - side)
            end if
        end if
    end do
    call check("4000 zufällige Ziele: die Hand trifft auf ein Hunderttausendstel", miss < 1.0e-5)
    call check("  Knochenlängen und Schulter bleiben", stretch < 1.0e-5)
    call check("  der Ellbogen liegt genau in Polrichtung, wo sie etwas sagt (über 1500 Fälle)", sided > 1500 .and. wrong_side < 1.0e-4)

    ! Ein stetig wanderndes Ziel: auf einer Schleife um die Schulter, dabei hinaus über die Reichweite und zurück,
    ! in Schritten von höchstens gut einem Millimeter, dann von einem Viertel davon.
    call wander(DEFAULT_SOFTNESS, NO_POLE, 12000, sharpest)
    call check("wanderndes Ziel ohne Pol: höchstens 0,5 Grad je Schritt von einem Millimeter", sharpest < 0.5 * PI / 180.0)
    call wander(DEFAULT_SOFTNESS, NO_POLE, 48000, finer)
    call check("  kein Sprung: mit einem Viertel der Schrittweite ein Viertel der Drehung", finer < 0.3 * sharpest)
    print '(a, f6.3, a, f6.3, a)', "reach_check: größte Drehung je Schritt ohne Pol ", sharpest * 180.0 / PI, " Grad, fein ", &
        finer * 180.0 / PI, " Grad"
    call wander(DEFAULT_SOFTNESS, [0.3, -1.0, -0.4], 12000, largest)
    call check("wanderndes Ziel mit Pol: höchstens 1,5 Grad je Schritt", largest < 1.5 * PI / 180.0)
    call wander(DEFAULT_SOFTNESS, [0.3, -1.0, -0.4], 48000, finer)
    call check("  kein Sprung: mit einem Viertel der Schrittweite ein Viertel der Drehung", finer < 0.3 * largest)
    print '(a, f6.3, a, f6.3, a)', "reach_check: größte Drehung je Schritt mit Pol ", largest * 180.0 / PI, " Grad, fein ", &
        finer * 180.0 / PI, " Grad"
    ! Die Gegenprobe: Hart begrenzt knickt das Gelenk an der Grenze der Reichweite, und je feiner der Schritt, desto
    ! weniger hilft es (die Drehung geht dort mit der Wurzel des Wegs).
    call wander(0.0_c_float, NO_POLE, 12000, largest)
    call wander(0.0_c_float, NO_POLE, 48000, finer)
    call check("Gegenprobe: hart begrenzt dreht ein Schritt an der Grenze mehr als dreimal so weit", largest > 3.0 * sharpest)
    call check("  und ein Viertel der Schrittweite bringt dort nur die Hälfte", finer > 0.4 * largest)
    print '(a, f6.3, a, f6.3, a)', "reach_check: hart begrenzt ", largest * 180.0 / PI, " Grad, fein ", finer * 180.0 / PI, " Grad"

    if (failures > 0) then
        print '(a, i0, a)', "reach_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "reach_check: alle Prüfungen bestanden"

contains

    subroutine check(name, condition)
        character(len=*), intent(in) :: name
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", name
    end subroutine check

    ! Feste Folge von Zahlen zwischen 0 und 1.
    function roll() result(value)
        real(c_float) :: value

        seed = mod(seed * 1103 + 12345, 1048573)
        value = real(seed, c_float) / 1048573.0_c_float
    end function roll

    pure function place(matrices, node) result(position)
        real(c_float), intent(in) :: matrices(:, :, :)
        integer, intent(in) :: node
        real(c_float) :: position(3)

        position = matrices(1:3, 4, node)
    end function place

    pure function bent(angle) result(matrices)
        real(c_float), intent(in) :: angle
        real(c_float) :: matrices(4, 4, 4)

        matrices(:, :, 1) = identity()
        matrices(:, :, 2) = matmul(translation([1.0, 0.0, 0.0]), rotation_z(angle))
        matrices(:, :, 3) = matmul(matrices(:, :, 2), translation([1.0, 0.0, 0.0]))
        matrices(:, :, 4) = matmul(matrices(:, :, 3), translation([0.2, 0.0, 0.0]))
    end function bent

    ! Oberarm 1, Unterarm 0,5, im rechten Winkel.
    pure function short_arm() result(matrices)
        real(c_float) :: matrices(4, 4, 4)

        matrices(:, :, 1) = identity()
        matrices(:, :, 2) = matmul(translation([1.0, 0.0, 0.0]), rotation_z(0.5 * PI))
        matrices(:, :, 3) = matmul(matrices(:, :, 2), translation([0.5, 0.0, 0.0]))
        matrices(:, :, 4) = matmul(matrices(:, :, 3), translation([0.2, 0.0, 0.0]))
    end function short_arm

    ! Die Schulter ungleich gestreckt: Der Ellbogen liegt bei (2, 0, 0), die Hand nach einer Vierteldrehung um z,
    ! die mitgestreckt wird, bei (2, 0,5 * ..., 0); die Längen sind die der fertigen Pose.
    pure function stretched() result(matrices)
        real(c_float) :: matrices(4, 4, 4)

        matrices(:, :, 1) = scaling([2.0, 0.5, 1.0])
        matrices(:, :, 2) = matmul(matrices(:, :, 1), matmul(translation([1.0, 0.0, 0.0]), rotation_z(0.5 * PI)))
        matrices(:, :, 3) = matmul(matrices(:, :, 2), translation([4.0, 0.0, 0.0]))
        matrices(:, :, 4) = matmul(matrices(:, :, 3), translation([0.2, 0.0, 0.0]))
    end function stretched

    ! Ein Arm in den Maßen einer Figur (0,30 und 0,27, Finger 0,08), die Schulter irgendwo und irgendwie gedreht,
    ! der Ellbogen um bend gebeugt.
    pure function real_arm(bend, swing, lift) result(matrices)
        real(c_float), intent(in) :: bend, swing, lift
        real(c_float) :: matrices(4, 4, 4)

        matrices(:, :, 1) = matmul(translation([0.2, 1.4, -0.1]), matmul(rotation_y(swing), rotation_x(lift)))
        matrices(:, :, 2) = matmul(matrices(:, :, 1), matmul(translation([0.0, -0.30, 0.0]), rotation_x(-bend)))
        matrices(:, :, 3) = matmul(matrices(:, :, 2), translation([0.0, -0.27, 0.0]))
        matrices(:, :, 4) = matmul(matrices(:, :, 3), translation([0.0, -0.08, 0.0]))
    end function real_arm

    logical function near(a, b, tolerance)
        real(c_float), intent(in) :: a(..), b(..)
        real(c_float), intent(in), optional :: tolerance

        real(c_float) :: bound

        bound = 2.0e-5_c_float
        if (present(tolerance)) bound = tolerance
        near = .false.
        select rank (a)
        rank (1)
            select rank (b)
            rank (1)
                near = maxval(abs(a - b)) < bound
            end select
        rank (2)
            select rank (b)
            rank (2)
                near = maxval(abs(a - b)) < bound
            end select
        end select
    end function near

    ! Ob die Abstände Schulter-Ellbogen, Ellbogen-Hand und Hand-Finger in beiden Posen dieselben sind.
    logical function lengths_kept(after, original)
        real(c_float), intent(in) :: after(:, :, :), original(:, :, :)

        integer :: node

        lengths_kept = .true.
        do node = 2, 4
            if (abs(norm2(place(after, node) - place(after, node - 1)) &
                    - norm2(place(original, node) - place(original, node - 1))) > 2.0e-5) lengths_kept = .false.
        end do
    end function lengths_kept

    ! Ob jede Achse jedes Knotens so lang ist wie zuvor und die Achsen eines Knotens zueinander stehen wie zuvor.
    logical function axes_kept(after, original)
        real(c_float), intent(in) :: after(:, :, :), original(:, :, :)

        integer :: node

        axes_kept = .true.
        do node = 1, size(after, 3)
            if (maxval(abs(matmul(transpose(after(1:3, 1:3, node)), after(1:3, 1:3, node)) &
                           - matmul(transpose(original(1:3, 1:3, node)), original(1:3, 1:3, node)))) > 1.0e-4) axes_kept = .false.
        end do
    end function axes_kept

    ! Kosinus des Winkels zwischen dem Ellbogen und der Polrichtung, beide quer zur Linie Schulter-Ziel; -9, wo
    ! einer von beiden kaum quer steht (dort sagt die Polrichtung nichts oder blendet aus).
    function pole_side(shoulder, elbow, target_point, direction) result(cosine)
        real(c_float), intent(in) :: shoulder(3), elbow(3), target_point(3), direction(3)
        real(c_float) :: cosine

        real(c_float) :: line(3), out(3), wanted(3)

        cosine = -9.0
        line = (target_point - shoulder) / norm2(target_point - shoulder)
        out = elbow - shoulder
        out = out - dot_product(out, line) * line
        wanted = direction / norm2(direction)
        wanted = wanted - dot_product(wanted, line) * line
        if (norm2(out) < 0.06 * 0.30 .or. norm2(wanted) < 0.12) return
        cosine = dot_product(out, wanted) / (norm2(out) * norm2(wanted))
    end function pole_side

    ! Führt den Arm einer Figur einem Ziel nach, das in kleinen Schritten wandert, immer aus derselben Pose (wie ein
    ! stehender Ablauf), und nennt die größte Drehung eines der drei Knoten von einem Schritt zum nächsten (Bogenmaß).
    subroutine wander(softness, direction, steps, sharp)
        real(c_float), intent(in) :: softness, direction(3)
        integer, intent(in) :: steps
        real(c_float), intent(out) :: sharp

        real(c_float) :: arm_pose(4, 4, 4), last(4, 4, 4), origin(3), point(3), radius, phase
        integer :: step, node

        sharp = 0.0
        arm_pose = real_arm(1.1_c_float, 0.4_c_float, 0.3_c_float)
        origin = place(arm_pose, 1)
        do step = 0, steps
            ! Der Abstand schwingt zwischen 0,25 und 0,85 (Reichweite 0,57), die Richtung läuft über eine halbe
            ! Kugel vor der Figur.
            phase = real(step, c_float) / steps
            radius = 0.55 + 0.30 * sin(2.0 * PI * 5.0 * phase)
            point = origin + radius * [0.8 * sin(2.0 * PI * phase), -0.35 + 0.5 * cos(2.0 * PI * 2.0 * phase), &
                                       0.6 + 0.3 * cos(2.0 * PI * phase)] &
                    / norm2([0.8 * sin(2.0 * PI * phase), -0.35 + 0.5 * cos(2.0 * PI * 2.0 * phase), &
                             0.6 + 0.3 * cos(2.0 * PI * phase)])
            arm_pose = real_arm(1.1_c_float, 0.4_c_float, 0.3_c_float)
            call reach_chain(ARM, 1, 2, 3, point, 1.0_c_float, arm_pose, direction, softness, PLAIN, 0.0_c_float)
            if (step > 0) then
                do node = 1, 3
                    sharp = max(sharp, turned(last(1:3, 1:3, node), arm_pose(1:3, 1:3, node)))
                end do
            end if
            last = arm_pose
        end do
    end subroutine wander

    ! Winkel der Drehung zwischen zwei Drehmatrizen.
    pure function turned(a, b) result(angle)
        real(c_float), intent(in) :: a(3, 3), b(3, 3)
        real(c_float) :: angle

        real(c_float) :: both(3, 3), sine

        both = matmul(transpose(a), b)
        ! Aus dem schiefen Teil: für kleine Winkel genauer als über die Spur.
        sine = 0.5 * norm2([both(3, 2) - both(2, 3), both(1, 3) - both(3, 1), both(2, 1) - both(1, 2)])
        angle = atan2(sine, 0.5 * (both(1, 1) + both(2, 2) + both(3, 3) - 1.0))
    end function turned

end program reach_check
