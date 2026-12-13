! Area: physics
! Modultest für rigid_contacts: Berührungen gedrehter Quader und Kapseln an Fällen, deren Ergebnis sich ausrechnen
! lässt.
program rigid_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: rigid_contacts
    implicit none

    real(c_float), parameter :: PI = acos(-1.0_c_float), MARGIN = 0.01_c_float
    real(c_float), parameter :: UNIT(3, 3) = reshape([1.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 1.0], [3, 3])
    real(c_float), parameter :: FLOOR_CENTER(3) = [0.0, -0.5, 0.0], FLOOR_HALF(3) = [5.0, 0.5, 5.0], CUBE(3) = 0.5
    real(c_float) :: points(3, MAX_POINTS), normal(3), depths(MAX_POINTS), turn(3, 3), point(3), depth, tri(3, 3)
    real(c_float), parameter :: ALONG_X(3) = [1.0, 0.0, 0.0], ALONG_Y(3) = [0.0, 1.0, 0.0], ALONG_Z(3) = [0.0, 0.0, 1.0]
    real(c_float), parameter :: ORIGIN(3) = 0.0
    real(c_float) :: tilted(3)
    integer :: count, failures
    logical :: touching, interior

    failures = 0

    turn = rotation_matrix([0.0_c_float, 0.0_c_float, sin(PI / 4.0_c_float), cos(PI / 4.0_c_float)])
    call check("Quaternion für eine Vierteldrehung um z: x wird y", close_to(turn(:, 1), [0.0, 1.0, 0.0]) &
               .and. close_to(turn(:, 2), [-1.0, 0.0, 0.0]) .and. close_to(turn(:, 3), [0.0, 0.0, 1.0]))

    ! Ein Würfel der Kantenlänge 1, flach auf dem Boden, 0,05 eingesunken.
    call box_box([0.0_c_float, 0.45_c_float, 0.0_c_float], UNIT, CUBE, FLOOR_CENTER, UNIT, FLOOR_HALF, MARGIN, count, points, &
                 normal, depths)
    call check("flach aufliegend: vier Auflagepunkte", count == 4)
    call check("die Normale zeigt vom Würfel zum Boden", close_to(normal, [0.0, -1.0, 0.0]))
    call check("jeder Punkt ist 0,05 tief", all(abs(depths(:count) - 0.05_c_float) < 1.0e-4))
    call check("die Punkte sind die Ecken der Unterseite", all(abs(abs(points(1, :count)) - 0.5_c_float) < 1.0e-4) &
               .and. all(abs(abs(points(3, :count)) - 0.5_c_float) < 1.0e-4) .and. abs(sum(points(1, :count))) < 1.0e-4 &
               .and. abs(sum(points(3, :count))) < 1.0e-4)

    ! Derselbe Würfel, um 45 Grad um die Hochachse gedreht: weiter vier Punkte, jetzt auf den Achsen.
    turn = rotation_matrix([0.0_c_float, sin(PI / 8.0_c_float), 0.0_c_float, cos(PI / 8.0_c_float)])
    call box_box([0.0_c_float, 0.45_c_float, 0.0_c_float], turn, CUBE, FLOOR_CENTER, UNIT, FLOOR_HALF, MARGIN, count, points, &
                 normal, depths)
    call check("um die Hochachse gedreht: weiter vier Punkte", count == 4 .and. close_to(normal, [0.0, -1.0, 0.0]))
    call check("sie liegen eine halbe Diagonale von der Mitte", &
               all(abs(sqrt(points(1, :count)**2 + points(3, :count)**2) - sqrt(0.5_c_float)) < 1.0e-3))

    ! Auf der Kante stehend (45 Grad um z): Die untere Kante liegt auf, zwei Punkte.
    turn = rotation_matrix([0.0_c_float, 0.0_c_float, sin(PI / 8.0_c_float), cos(PI / 8.0_c_float)])
    call box_box([0.0_c_float, sqrt(0.5_c_float) - 0.02_c_float, 0.0_c_float], turn, CUBE, FLOOR_CENTER, UNIT, FLOOR_HALF, MARGIN, &
                 count, points, normal, depths)
    call check("auf der Kante: zwei Punkte entlang der Kante", count == 2 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. all(abs(points(1, :count)) < 1.0e-3) .and. abs(points(3, 1) + points(3, 2)) < 1.0e-3 &
               .and. all(abs(depths(:count) - 0.02_c_float) < 1.0e-3))

    ! Schweben und knapp darüber.
    call box_box([0.0_c_float, 0.7_c_float, 0.0_c_float], UNIT, CUBE, FLOOR_CENTER, UNIT, FLOOR_HALF, MARGIN, count, points, &
                 normal, depths)
    call check("mit Abstand: keine Berührung", count == 0)
    call box_box([0.0_c_float, 0.505_c_float, 0.0_c_float], UNIT, CUBE, FLOOR_CENTER, UNIT, FLOOR_HALF, MARGIN, count, points, &
                 normal, depths)
    call check("knapp darüber: berührend mit negativer Tiefe", count == 4 .and. all(depths(:count) < 0.0_c_float))

    ! Über den Rand ragend: Die Unterseite wird an der Kante des Bodens abgeschnitten.
    call box_box([5.2_c_float, 0.45_c_float, 0.0_c_float], UNIT, CUBE, FLOOR_CENTER, UNIT, FLOOR_HALF, MARGIN, count, points, &
                 normal, depths)
    call check("über den Rand ragend: Die Auflage endet an der Kante", count == 4 .and. maxval(points(1, :count)) < 5.0001_c_float &
               .and. minval(points(1, :count)) > 4.6999_c_float)

    ! Zwei Würfel über Kreuz, Kante auf Kante: der obere um 45 Grad um x gedreht, der untere um 45 Grad um z, sodass
    ! sich eine Kante des einen und eine des anderen kreuzen.
    turn = rotation_matrix([sin(PI / 8.0_c_float), 0.0_c_float, 0.0_c_float, cos(PI / 8.0_c_float)])
    call box_box([0.0_c_float, 2.0_c_float * sqrt(0.5_c_float) - 0.03_c_float, 0.0_c_float], turn, CUBE, &
                 [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                 rotation_matrix([0.0_c_float, 0.0_c_float, sin(PI / 8.0_c_float), cos(PI / 8.0_c_float)]), CUBE, MARGIN, &
                 count, points, normal, depths)
    call check("Kante auf Kante: ein Punkt in der Mitte", count == 1 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. abs(points(1, 1)) < 1.0e-3 .and. abs(points(3, 1)) < 1.0e-3 .and. abs(depths(1) - 0.03_c_float) < 1.0e-3)

    ! Kugel auf dem gedrehten Würfel und in ihm.
    turn = rotation_matrix([0.0_c_float, sin(PI / 8.0_c_float), 0.0_c_float, cos(PI / 8.0_c_float)])
    call box_sphere([0.0_c_float, 0.0_c_float, 0.0_c_float], turn, CUBE, [0.1_c_float, 0.75_c_float, 0.0_c_float], &
                    0.3_c_float, MARGIN, touching, point, normal, depth)
    call check("Kugel auf der Oberseite: Normale nach oben, 0,05 tief", touching .and. close_to(normal, [0.0, 1.0, 0.0]) &
               .and. abs(depth - 0.05_c_float) < 1.0e-4 .and. close_to(point, [0.1, 0.5, 0.0]))
    call box_sphere([0.0_c_float, 0.0_c_float, 0.0_c_float], turn, CUBE, [0.0_c_float, 0.4_c_float, 0.0_c_float], &
                    0.3_c_float, MARGIN, touching, point, normal, depth)
    call check("Kugel mit dem Mittelpunkt im Würfel: hinaus durch die nächste Fläche", touching &
               .and. close_to(normal, [0.0, 1.0, 0.0]) .and. abs(depth - 0.4_c_float) < 1.0e-4)
    call box_sphere([0.0_c_float, 0.0_c_float, 0.0_c_float], turn, CUBE, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                    0.3_c_float, MARGIN, touching, point, normal, depth)
    call check("Kugel mit Abstand: keine Berührung", .not. touching)

    ! Würfel auf einem großen Dreieck in der Ebene y = 0.
    tri = reshape([-10.0, 0.0, -10.0, 10.0, 0.0, -10.0, 0.0, 0.0, 10.0], [3, 3])
    call box_triangle([0.0_c_float, 0.47_c_float, 0.0_c_float], UNIT, CUBE, tri, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                      MARGIN, count, points, normal, depths)
    call check("Würfel auf einem Dreieck: vier Ecken liegen auf", count == 4 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. all(abs(depths(:count) - 0.03_c_float) < 1.0e-4))
    call box_triangle([0.0_c_float, 0.47_c_float, 0.0_c_float], UNIT, CUBE, tri, [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                      MARGIN, count, points, normal, depths)
    call check("gleich, wie herum die Normale des Dreiecks zeigt", count == 4 .and. close_to(normal, [0.0, -1.0, 0.0]))
    call box_triangle([30.0_c_float, 0.47_c_float, 0.0_c_float], UNIT, CUBE, tri, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                      MARGIN, count, points, normal, depths)
    call check("neben dem Dreieck: keine Berührung", count == 0)
    ! Auf der Ecke stehend: nur die unterste Ecke.
    turn = matmul(rotation_matrix([0.0_c_float, 0.0_c_float, sin(PI / 8.0_c_float), cos(PI / 8.0_c_float)]), &
                  rotation_matrix([sin(0.3_c_float), 0.0_c_float, 0.0_c_float, cos(0.3_c_float)]))
    call box_triangle([0.0_c_float, 0.75_c_float, 0.0_c_float], turn, CUBE, tri, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                      MARGIN, count, points, normal, depths)
    call check("schräg auf einer Ecke: ein Punkt", count == 1 .and. depths(1) > 0.0_c_float)

    ! Über einer Kante: Das Dreieck endet bei z = 0, der Würfel steht um 45 Grad um x gekippt daneben, und die Kante
    ! des Dreiecks steckt 0,04 tief in seiner schrägen Seite. Seine unterste Kante hängt frei.
    tri = reshape([-10.0, 0.0, 0.0, 10.0, 0.0, 0.0, 0.0, 0.0, -10.0], [3, 3])
    turn = rotation_matrix([sin(PI / 8.0_c_float), 0.0_c_float, 0.0_c_float, cos(PI / 8.0_c_float)])
    call box_triangle([0.0_c_float, 0.25_c_float, 0.4_c_float], turn, CUBE, tri, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                      MARGIN, count, points, normal, depths)
    call check("Kante eines Dreiecks in der Seite des Würfels: zwei Punkte, schräg hinaus", count == 2 &
               .and. close_to(normal, [0.0, -sqrt(0.5), -sqrt(0.5)]) .and. all(abs(depths(:count) - 0.04_c_float) < 2.0e-3) &
               .and. all(abs(points(3, :count)) < 0.05_c_float))
    ! Eben auf zwei Dreiecken mit gemeinsamer Naht, einen Millimeter über die Naht ragend: Auch das zweite Dreieck
    ! antwortet mit seiner Ebene, nicht mit einer Seite des Würfels.
    tri = reshape([0.499, 0.0, -10.0, 0.499, 0.0, 10.0, 10.0, 0.0, 0.0], [3, 3])
    call box_triangle([0.0_c_float, 0.498_c_float, 0.0_c_float], UNIT, CUBE, tri, [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                      MARGIN, count, points, normal, depths)
    call check("an einer Naht auf ebenem Boden: Die Normale bleibt senkrecht", count > 0 .and. close_to(normal, [0.0, -1.0, 0.0]))

    ! Kapseln: Strecke der halben Länge 1, Radius 0,25, um den Ursprung entlang x, wenn nichts anderes dasteht.
    ! Gegen eine Kugel (Radius 0,4) über der Strecke: Der nächste Punkt liegt senkrecht darunter, Abstand 0,6.
    call capsule_sphere(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [0.5_c_float, 0.6_c_float, 0.0_c_float], 0.4_c_float, &
                        MARGIN, touching, point, normal, depth)
    call check("Kapsel gegen Kugel über der Strecke: 0,05 tief, Normale nach oben", touching .and. abs(depth - 0.05_c_float) < 1.0e-4 &
               .and. close_to(normal, [0.0, 1.0, 0.0]) .and. close_to(point, [0.5, 0.225, 0.0]))
    ! Jenseits des Endes (Kugel mit Radius 0,3): Abstand 0,5 von der Kuppe aus, Richtung (0,6; 0,8).
    call capsule_sphere(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [1.3_c_float, 0.4_c_float, 0.0_c_float], 0.3_c_float, &
                        MARGIN, touching, point, normal, depth)
    call check("Kapsel gegen Kugel an der Kuppe: 0,05 tief, schräg", touching .and. abs(depth - 0.05_c_float) < 1.0e-4 &
               .and. close_to(normal, [0.6, 0.8, 0.0]) .and. close_to(point, [1.135, 0.18, 0.0]))
    call capsule_sphere(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [0.0_c_float, 1.0_c_float, 0.0_c_float], 0.3_c_float, &
                        MARGIN, touching, point, normal, depth)
    call check("Kapsel und Kugel mit Abstand: keine Berührung", .not. touching)

    ! Zwei Kapseln über Kreuz: die zweite entlang z, 0,45 höher.
    call capsule_capsule(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [0.2_c_float, 0.45_c_float, 0.1_c_float], ALONG_Z, &
                         1.0_c_float, 0.25_c_float, MARGIN, count, points, normal, depths)
    call check("Kapseln über Kreuz: ein Punkt, wo sie sich kreuzen", count == 1 .and. close_to(normal, [0.0, 1.0, 0.0]) &
               .and. abs(depths(1) - 0.05_c_float) < 1.0e-4 .and. close_to(points(:, 1), [0.2, 0.225, 0.0]))
    ! Gleichlaufend, die zweite um 0,5 versetzt: zwei Punkte an den Enden des Stücks, auf dem sie nebeneinanderliegen
    ! (von -0,5 bis 1).
    call capsule_capsule(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [0.5_c_float, 0.45_c_float, 0.0_c_float], ALONG_X, &
                         1.0_c_float, 0.25_c_float, MARGIN, count, points, normal, depths)
    call check("Kapseln gleichlaufend: zwei Punkte an den Enden der Überlappung", count == 2 &
               .and. close_to(normal, [0.0, 1.0, 0.0]) .and. all(abs(depths(:2) - 0.05_c_float) < 1.0e-4) &
               .and. close_to(points(:, 1), [-0.5, 0.225, 0.0]) .and. close_to(points(:, 2), [1.0, 0.225, 0.0]))
    ! Die zweite um 0,02 Bogenmaß um z geneigt: Ihr linkes Ende liegt sin(0,02) tiefer, also 0,07 tief; am rechten
    ! Ende der ersten liegt sie 0,4909 * sin(0,02) höher als in der Mitte, also 0,0402 tief.
    tilted = [cos(0.02_c_float), sin(0.02_c_float), 0.0_c_float]
    call capsule_capsule(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [0.5_c_float, 0.45_c_float, 0.0_c_float], tilted, &
                         1.0_c_float, 0.25_c_float, MARGIN, count, points, normal, depths)
    call check("fast gleichlaufend: zwei Punkte, jeder mit seiner Tiefe", count == 2 .and. close_to(normal, [0.0, 1.0, 0.0]) &
               .and. abs(depths(1) - 0.07_c_float) < 2.0e-4 .and. abs(depths(2) - 0.0402_c_float) < 2.0e-4)
    ! Hintereinander auf einer Linie, die Kuppen 0,1 ineinander.
    call capsule_capsule(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [2.4_c_float, 0.0_c_float, 0.0_c_float], ALONG_X, &
                         1.0_c_float, 0.25_c_float, MARGIN, count, points, normal, depths)
    call check("Kapseln hintereinander: ein Punkt zwischen den Kuppen", count == 1 .and. close_to(normal, [1.0, 0.0, 0.0]) &
               .and. abs(depths(1) - 0.1_c_float) < 1.0e-4 .and. close_to(points(:, 1), [1.2, 0.0, 0.0]))
    call capsule_capsule(ORIGIN, ALONG_X, 1.0_c_float, 0.25_c_float, [0.0_c_float, 1.0_c_float, 0.0_c_float], ALONG_Z, &
                         1.0_c_float, 0.25_c_float, MARGIN, count, points, normal, depths)
    call check("Kapseln mit Abstand: keine Berührung", count == 0)

    ! Kapsel flach auf dem Boden (Oberseite bei y = 0), die Strecke 0,2 darüber: beide Enden, 0,05 tief.
    call capsule_box([0.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, FLOOR_HALF, &
                     MARGIN, count, points, normal, depths)
    call check("Kapsel flach auf dem Quader: zwei Punkte unter den Enden", count == 2 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. all(abs(depths(:2) - 0.05_c_float) < 1.0e-4) .and. close_to(points(:, 1), [-1.0, -0.025, 0.0]) &
               .and. close_to(points(:, 2), [1.0, -0.025, 0.0]))
    ! Dasselbe auf einem um 45 Grad um die Hochachse gedrehten Boden.
    turn = rotation_matrix([0.0_c_float, sin(PI / 8.0_c_float), 0.0_c_float, cos(PI / 8.0_c_float)])
    call capsule_box([0.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, turn, FLOOR_HALF, &
                     MARGIN, count, points, normal, depths)
    call check("ebenso auf gedrehtem Quader", count == 2 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. all(abs(depths(:2) - 0.05_c_float) < 1.0e-4) .and. abs(points(1, 1) + 1.0_c_float) < 1.0e-4 &
               .and. abs(points(1, 2) - 1.0_c_float) < 1.0e-4 .and. all(abs(points(3, :2)) < 1.0e-4))
    ! Aufrecht: nur die untere Kuppe.
    call capsule_box([0.0_c_float, 1.2_c_float, 0.0_c_float], ALONG_Y, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, FLOOR_HALF, &
                     MARGIN, count, points, normal, depths)
    call check("Kapsel aufrecht auf dem Quader: ein Punkt unter der Kuppe", count == 1 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. abs(depths(1) - 0.05_c_float) < 1.0e-4 .and. close_to(points(:, 1), [0.0, -0.025, 0.0]))
    ! Um 30 Grad geneigt, die Mitte 0,7 hoch: Das untere Ende steht bei y = 0,2 und x = -cos 30.
    tilted = [cos(PI / 6.0_c_float), sin(PI / 6.0_c_float), 0.0_c_float]
    call capsule_box([0.0_c_float, 0.7_c_float, 0.0_c_float], tilted, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, FLOOR_HALF, &
                     MARGIN, count, points, normal, depths)
    call check("Kapsel schräg auf dem Quader: nur das untere Ende", count == 1 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. abs(depths(1) - 0.05_c_float) < 1.0e-4 .and. close_to(points(:, 1), [-cos(PI / 6.0), -0.025, 0.0]))
    ! Über den Rand ragend (Rand bei x = 5): Die Auflage endet am Rand.
    call capsule_box([5.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, FLOOR_HALF, &
                     MARGIN, count, points, normal, depths)
    call check("Kapsel über den Rand ragend: Die Auflage endet am Rand", count == 2 &
               .and. close_to(points(:, 1), [4.0, -0.025, 0.0]) .and. close_to(points(:, 2), [5.0, -0.025, 0.0]))
    ! Längs neben der Kante des Bodens (bei x = 5, y = 0), 0,12 daneben und 0,16 darüber: Abstand 0,2, ein Punkt.
    call capsule_box([5.12_c_float, 0.16_c_float, 0.0_c_float], ALONG_Z, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, &
                     FLOOR_HALF, MARGIN, count, points, normal, depths)
    call check("Kapsel längs an einer Kante des Quaders: ein Punkt, schräg", count == 1 &
               .and. close_to(normal, [-0.6, -0.8, 0.0]) .and. abs(depths(1) - 0.05_c_float) < 1.0e-4 &
               .and. close_to(points(:, 1), [5.12 - 0.6 * 0.225, 0.16 - 0.8 * 0.225, 0.0]))
    ! Auf der oberen Kante eines um 45 Grad um z gekippten Würfels (Kante bei y = Wurzel 0,5), entlang der Kante.
    turn = rotation_matrix([0.0_c_float, 0.0_c_float, sin(PI / 8.0_c_float), cos(PI / 8.0_c_float)])
    call capsule_box([0.0_c_float, sqrt(0.5_c_float) + 0.2_c_float, 0.0_c_float], ALONG_Z, 1.0_c_float, 0.25_c_float, ORIGIN, &
                     turn, CUBE, MARGIN, count, points, normal, depths)
    call check("Kapsel auf der Kante eines gekippten Würfels: ein Punkt in der Mitte", count == 1 &
               .and. close_to(normal, [0.0, -1.0, 0.0]) .and. abs(depths(1) - 0.05_c_float) < 1.0e-4 &
               .and. close_to(points(:, 1), [0.0, sqrt(0.5) - 0.025, 0.0]))
    ! Die Strecke selbst 0,1 unter der Oberseite: hinaus nach oben, 0,35 tief.
    call capsule_box([0.0_c_float, -0.1_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, &
                     FLOOR_HALF, MARGIN, count, points, normal, depths)
    call check("Strecke im Quader: hinaus durch die nächste Seite", count == 2 .and. close_to(normal, [0.0, -1.0, 0.0]) &
               .and. all(abs(depths(:2) - 0.35_c_float) < 1.0e-4))
    call capsule_box([0.0_c_float, 0.5_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, FLOOR_CENTER, UNIT, FLOOR_HALF, &
                     MARGIN, count, points, normal, depths)
    call check("Kapsel über dem Quader mit Abstand: keine Berührung", count == 0)

    ! Kapsel flach auf einem großen Dreieck in der Ebene y = 0.
    tri = reshape([-10.0, 0.0, -10.0, 10.0, 0.0, -10.0, 0.0, 0.0, 10.0], [3, 3])
    call capsule_triangle([0.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, tri, &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], MARGIN, count, points, normal, depths, interior)
    call check("Kapsel flach auf einem Dreieck: zwei Punkte unter den Enden", count == 2 .and. interior &
               .and. close_to(normal, [0.0, -1.0, 0.0]) .and. all(abs(depths(:2) - 0.05_c_float) < 1.0e-4) &
               .and. close_to(points(:, 1), [-1.0, -0.025, 0.0]) .and. close_to(points(:, 2), [1.0, -0.025, 0.0]))
    call capsule_triangle([0.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, tri, &
                          [0.0_c_float, -1.0_c_float, 0.0_c_float], MARGIN, count, points, normal, depths, interior)
    call check("gleich, wie herum die Normale des Dreiecks zeigt", count == 2 .and. close_to(normal, [0.0, -1.0, 0.0]))
    call capsule_triangle([0.0_c_float, 1.2_c_float, 0.0_c_float], ALONG_Y, 1.0_c_float, 0.25_c_float, tri, &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], MARGIN, count, points, normal, depths, interior)
    call check("Kapsel aufrecht auf einem Dreieck: ein Punkt", count == 1 .and. interior &
               .and. abs(depths(1) - 0.05_c_float) < 1.0e-4 .and. close_to(points(:, 1), [0.0, -0.025, 0.0]))
    call capsule_triangle([30.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, tri, &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], MARGIN, count, points, normal, depths, interior)
    call check("Kapsel neben dem Dreieck: keine Berührung", count == 0)
    ! Das Dreieck endet bei x = 0,5: Die Auflage reicht von -1 bis dorthin.
    tri = reshape([0.5, 0.0, -10.0, 0.5, 0.0, 10.0, -10.0, 0.0, 0.0], [3, 3])
    call capsule_triangle([0.0_c_float, 0.2_c_float, 0.0_c_float], ALONG_X, 1.0_c_float, 0.25_c_float, tri, &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], MARGIN, count, points, normal, depths, interior)
    call check("Kapsel über den Rand eines Dreiecks: Die Auflage endet am Rand", count == 2 .and. interior &
               .and. close_to(points(:, 1), [-1.0, -0.025, 0.0]) .and. close_to(points(:, 2), [0.5, -0.025, 0.0]))
    ! Längs neben der Kante eines Dreiecks, das bei x = 0 endet: 0,12 daneben, 0,16 darüber, Abstand 0,2.
    tri = reshape([0.0, 0.0, -10.0, 0.0, 0.0, 10.0, -10.0, 0.0, 0.0], [3, 3])
    call capsule_triangle([0.12_c_float, 0.16_c_float, 0.0_c_float], ALONG_Z, 1.0_c_float, 0.25_c_float, tri, &
                          [0.0_c_float, 1.0_c_float, 0.0_c_float], MARGIN, count, points, normal, depths, interior)
    call check("Kapsel an der Kante eines Dreiecks: ein Punkt, schräg, nicht im Inneren", count == 1 .and. .not. interior &
               .and. close_to(normal, [-0.6, -0.8, 0.0]) .and. abs(depths(1) - 0.05_c_float) < 1.0e-4)

    if (failures == 0) then
        print '(a)', "rigid_check: alle Prüfungen bestanden"
    else
        print '(a, i0, a)', "rigid_check: ", failures, " Prüfungen fehlgeschlagen"
        error stop 1
    end if

contains

    pure function close_to(a, b) result(same)
        real(c_float), intent(in) :: a(:)
        real, intent(in) :: b(:)
        logical :: same

        same = all(abs(a - real(b, c_float)) < 1.0e-4_c_float)
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (condition) return
        failures = failures + 1
        print '(2a)', "FEHLER: ", label
    end subroutine check

end program rigid_check
