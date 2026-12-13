! Area: render
! Modultest für occlusion. Prüfhälfte: Quader gegen ein Tiefenbild, dessen Inhalt von Hand gesetzt ist; die Kamera steht
! im Ursprung und blickt entlang -z, eine „Wand“ ist ein Rechteck von Feldern mit fester Nähe. Rasterhälfte (ab
! „Rasterhälfte“ unten): Quader als Verdecker, deren Bild von Hand gerechnet ist.
program occlusion_check
    use, intrinsic :: iso_c_binding, only: c_float
    use :: math3d, only: compose, look_at, perspective
    use :: occlusion
    implicit none

    real(c_float), parameter :: NEAR = 0.2_c_float, FAR = 500.0_c_float, FOV = 1.0471976_c_float
    real(c_float), parameter :: ASPECT = 16.0_c_float / 9.0_c_float
    ! Die Wand steht 10 vor der Kamera und deckt die mittlere Hälfte der Breite (Felder 65 bis 192) über alle Zeilen.
    real(c_float), parameter :: WALL = 10.0_c_float
    integer, parameter :: WALL_FIRST = 65, WALL_LAST = 192
    ! Die Fernsicht: Sichtweite 4500, eine Wand 1500 vor der Kamera über das ganze Bild.
    real(c_float), parameter :: LONG_FAR = 4500.0_c_float, AWAY = 1500.0_c_float
    ! Unsicherheit durch das Format der Tiefe, wie renderer%fetch_depth sie nennt: zwei Schritte von 24 Bit.
    real(c_float), parameter :: STEP = 2.0_c_float / 16777215.0_c_float
    type(depth_image), allocatable :: image, again
    type(probe_result) :: found
    real(c_float), allocatable :: field(:, :), depth(:, :)
    real(c_float) :: camera(4, 4), place(4, 4), half_width, distant(4, 4), plate_low(3), plate_high(3)
    ! Rasterhälfte: bis zu vier Verdecker, ihre Gestalten, und was der Kern davon nahm.
    type(occluder_shape), allocatable :: shapes(:), other_shapes(:)
    real(c_float) :: walls(4, 4, 4), wall_low(3, 4), wall_high(3, 4), half_height, expected, edge_away
    integer :: failures, used, column
    logical :: fine

    failures = 0
    allocate (image, again, field(DEPTH_COLUMNS, DEPTH_ROWS), depth(DEPTH_COLUMNS, DEPTH_ROWS))
    camera = matmul(perspective(FOV, ASPECT, NEAR, FAR), &
                    look_at([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                            [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    ! Halbe Breite des Bilds in der Welt je Einheit Abstand.
    half_width = tan(0.5_c_float * FOV) * ASPECT
    half_height = tan(0.5_c_float * FOV)

    field = 0.0_c_float
    field(WALL_FIRST:WALL_LAST, :) = 1.0_c_float / WALL
    call image%from_nearness(field)

    call check("die Pyramide hält je Feld das Minimum der vier darunter", &
               image%at(2, 33, 1) == 1.0_c_float / WALL .and. image%at(2, 32, 1) == 0.0_c_float &
               .and. image%at(5, 5, 9) == 1.0_c_float / WALL .and. image%at(5, 4, 1) == 0.0_c_float)

    place = shifted(0.0, 0.0, -20.0)
    call check("ein Quader ganz hinter der Wand ist verdeckt", image%hides(camera, place, corner(-1.0), corner(1.0)))
    place = shifted(0.0, 0.0, -5.0)
    call check("derselbe vor der Wand ist es nicht", .not. image%hides(camera, place, corner(-1.0), corner(1.0)))
    ! Die rechte Kante der Wand liegt bei x = 0,5 im Bild; in 20 Abstand ist das half_width * 10 in der Welt.
    place = shifted(10.0 * half_width, 0.0, -20.0)
    call check("halb neben der Wand: sichtbar", .not. image%hides(camera, place, corner(-1.0), corner(1.0)))
    place = shifted(-30.0 * half_width, 0.0, -20.0)
    call check("ganz außerhalb des Bilds entscheidet der Kern nichts: sichtbar", &
               .not. image%hides(camera, place, corner(-1.0), corner(1.0)))

    ! Die Kante: Ohne Rand (RIM = 0) zählt nur, was der Quader selbst bedeckt.
    ! Endet er im letzten Feld der Wand, ist er verdeckt; reicht er ein Feld darüber hinaus, ist er sichtbar. (Flach in
    ! der Tiefe, damit alle Ecken im selben Abstand liegen und die Spalte stimmt.)
    place = shifted(0.0, 0.0, -20.0)
    call check("endet er ein Feld vor der Kante der Wand, ist er verdeckt", &
               image%hides(camera, place, [across(180.0, 20.0), -0.5_c_float, 0.0_c_float], &
                           [across(190.5, 20.0), 0.5_c_float, 0.0_c_float]))
    call check("endet er im letzten Feld der Wand, ist er ohne Rand verdeckt", &
               image%hides(camera, place, [across(180.0, 20.0), -0.5_c_float, 0.0_c_float], &
                           [across(191.5, 20.0), 0.5_c_float, 0.0_c_float]))
    call check("reicht er ein Feld über die Kante der Wand, ist er sichtbar", &
               .not. image%hides(camera, place, [across(180.0, 20.0), -0.5_c_float, 0.0_c_float], &
                                 [across(192.5, 20.0), 0.5_c_float, 0.0_c_float]))

    ! Die Tiefe: knapp dahinter verdeckt, die vordere Fläche in der Wand nicht.
    place = shifted(0.0, 0.0, 0.0)
    call check("knapp hinter der Wand: verdeckt", &
               image%hides(camera, place, [-1.0_c_float, -1.0_c_float, -12.0_c_float], [1.0_c_float, 1.0_c_float, -10.01_c_float]))
    call check("mit der Vorderseite in der Wand: sichtbar", &
               .not. image%hides(camera, place, [-1.0_c_float, -1.0_c_float, -12.0_c_float], &
                                 [1.0_c_float, 1.0_c_float, -10.0_c_float]))

    ! Über die Nah-Ebene: Eine Ecke liegt hinter der Kamera.
    call check("ein Quader über die Nah-Ebene gilt als sichtbar", &
               .not. image%hides(camera, place, [-0.1_c_float, -0.1_c_float, -30.0_c_float], [0.1_c_float, 0.1_c_float, 1.0_c_float]))
    call check("ebenso einer, der genau bis an die Kamera reicht", &
               .not. image%hides(camera, place, [-0.1_c_float, -0.1_c_float, -30.0_c_float], &
                                 [0.1_c_float, 0.1_c_float, -0.1_c_float]))

    ! Die Matrix: gedreht und gestreckt, mit Kennzeichen in der letzten Zeile, die nicht zählen.
    place = 0.0_c_float
    place(1, 3) = 2.0_c_float
    place(2, 2) = 2.0_c_float
    place(3, 1) = -2.0_c_float
    place(:, 4) = [0.0_c_float, 0.0_c_float, -20.0_c_float, 1.0_c_float]
    place(4, 1:3) = [3.0_c_float, 1.0_c_float, 7.5_c_float]
    call check("gedreht, gestreckt und mit Kennzeichen in der letzten Zeile: verdeckt", &
               image%hides(camera, place, corner(-0.5), corner(0.5)))
    place(3, 1) = -30.0_c_float
    call check("so weit gestreckt, dass er durch die Wand nach vorn ragt: sichtbar", &
               .not. image%hides(camera, place, corner(-0.5), corner(0.5)))

    ! Große Prüflinge gehen in gröbere Stufen: Eine Wand über das ganze Bild verdeckt einen Quader, der es füllt,
    ! und ein einziges freies Feld genügt, dass er sichtbar bleibt.
    field = 1.0_c_float / WALL
    call image%from_nearness(field)
    place = shifted(0.0, 0.0, -20.0)
    call check("eine Wand über das ganze Bild verdeckt, was das Bild füllt", &
               image%hides(camera, place, [-15.0_c_float, -9.0_c_float, -1.0_c_float], [15.0_c_float, 9.0_c_float, 1.0_c_float]))
    field(77, 31) = 0.0_c_float
    call image%from_nearness(field)
    call check("ein einziges freies Feld darin lässt es sichtbar", &
               .not. image%hides(camera, place, [-15.0_c_float, -9.0_c_float, -1.0_c_float], &
                                 [15.0_c_float, 9.0_c_float, 1.0_c_float]))
    call check("ein kleiner Quader neben dem freien Feld bleibt verdeckt", &
               image%hides(camera, place, [across(20.0, 20.0), -0.5_c_float, 0.0_c_float], &
                           [across(24.0, 20.0), 0.5_c_float, 0.0_c_float]))

    ! Aus der Tiefe einer Karte: die Wand als Tiefe, der Himmel bei 1.
    depth = 1.0_c_float
    depth(WALL_FIRST:WALL_LAST, :) = FAR / (FAR - NEAR) * (1.0_c_float - NEAR / WALL)
    call image%from_depth(depth, NEAR, FAR, 2.4e-7_c_float)
    call check("aus der Tiefe wird die Nähe, um die Unsicherheit ferner", &
               image%at(1, 100, 50) <= 1.0_c_float / WALL .and. image%at(1, 100, 50) > 0.0999_c_float)
    call check("der Himmel ist frei", image%at(1, 10, 50) == 0.0_c_float)
    place = shifted(0.0, 0.0, -20.0)
    call check("auch so ist der Quader hinter der Wand verdeckt", image%hides(camera, place, corner(-1.0), corner(1.0)))

    ! Was die Prüfung über ihr Urteil hinaus nennt. Der Würfel reicht von 19 bis 21 Abstand; seine vordere Fläche
    ! fällt auf die Spalten 121,4 bis 134,6 und die Zeilen 65,4 bis 78,6, mit Rand also 120 bis 135 und 64 bis 79.
    ! Das sind 16 Felder je Richtung: Geprüft wird zwei Stufen gröber, in den Feldern 30 bis 33 und 16 bis 19.
    found = image%probe(camera, place, corner(-1.0), corner(1.0))
    call check("die Prüfung nennt Urteil, Stufe, Rechteck und beide Nähen", &
               found%outcome == PROBE_HIDDEN .and. found%level == 3 .and. found%first_column == 30 &
               .and. found%last_column == 33 .and. found%first_row == 16 .and. found%last_row == 19 &
               .and. abs(1.0_c_float / found%closest - 19.0_c_float) < 1.0e-3_c_float &
               .and. abs(1.0_c_float / found%weakest - WALL) < 1.0e-3_c_float)
    found = image%probe(camera, shifted(0.0, 0.0, -5.0), corner(-1.0), corner(1.0))
    call check("vor der Wand: ein Feld ist nicht näher", found%outcome == PROBE_OPEN)
    found = image%probe(camera, shifted(0.0, 0.0, 0.0), corner(-1.0), corner(1.0))
    call check("um die Kamera: an der Nah-Ebene", found%outcome == PROBE_NEAR)
    found = image%probe(camera, shifted(-30.0 * half_width, 0.0, -20.0), corner(-1.0), corner(1.0))
    call check("neben dem Bild: außerhalb", found%outcome == PROBE_OUTSIDE)

    ! Die Fernsicht, von Hand gerechnet.
    ! Erstens die Umrechnung. Eine Fläche in 1547,63 m liegt bei near 0,2 und far 4500 in der Tiefe
    ! 4500 / 4499,8 * (1 - 0,2 / 1547,63) = 0,99991518..., als Zahl der Karte 0,9999151825904846. Ein Schritt der
    ! Tiefe (2^-24) sind dort 2^-24 * 1547,63^2 / 0,2 = 0,71 m; um STEP (zwei Schritte) ferner gerückt steht sie in
    ! 1548,72 m. In einfacher Genauigkeit gerechnet kam 1547,607 m heraus: näher als die Fläche selbst, weil
    ! far - Tiefe * (far - near) der Unterschied zweier Zahlen um 4500 ist und deren Auflösung (0,0005) hier 1,2 m
    ! ausmacht.
    depth = real(0.9999151825904846d0, c_float)
    call image%from_depth(depth, NEAR, LONG_FAR, STEP)
    call check("in der Ferne rückt die Unsicherheit der Tiefe die Fläche ferner, nie näher", &
               1.0d0 / real(image%at(1, 100, 50), kind(1.0d0)) >= 1548.72d0 &
               .and. 1.0d0 / real(image%at(1, 100, 50), kind(1.0d0)) < 1548.80d0)
    call check("und in jeder Stufe der Pyramide", image%at(5, 3, 3) == image%at(1, 100, 50))

    ! Zweitens die Rechnung der Karte. Die Kamera steht 3000 vom Ursprung (Auge 0, 0, 3000, Blick entlang -z), die
    ! Wand in 1500 m Abstand: Tiefe 4500 / 4499,8 * (1 - 0,2 / 1500) = 0,9999111294746399, mit STEP in 1501,59 m.
    ! Eine Platte 3,5 m dahinter (z = 1496,5, Abstand 1503,5) liegt im Raum klar hinter der Wand; im Bild der Karte
    ! schlüge sie ohne Vorbehalt in dieser Lage durch. Die Glieder von clip.w sind |-1 * 1496,5|
    ! und |Blick mal Auge| = 3000, zusammen S = 4496,5; der Vorbehalt ist 20 * 2^-24 * 4496,5 / 0,2 = 0,0268 der
    ! Nähe, für Platte und Wand: Verdeckt ist erst, was weiter weg liegt als
    ! 1501,59 * (1 + 0,0268) / (1 - 0,0268) * 1,0001 = 1584,5 m.
    depth = real(0.9999111294746399d0, c_float)
    call image%from_depth(depth, NEAR, LONG_FAR, STEP)
    distant = matmul(perspective(FOV, ASPECT, NEAR, LONG_FAR), &
                     look_at([0.0_c_float, 0.0_c_float, 3000.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    plate_low = [-5.0_c_float, -5.0_c_float, 0.0_c_float]
    plate_high = [5.0_c_float, 5.0_c_float, 0.0_c_float]
    found = image%probe(distant, shifted(0.0, 0.0, 1496.5), plate_low, plate_high)
    call check("der Vorbehalt für die Tiefe der Karte folgt aus Abstand vom Ursprung und Nah-Ebene", &
               abs(found%doubt - 0.0268_c_float) < 2.0e-4_c_float .and. found%level == 1)
    call check("3000 vom Ursprung, 3,5 m hinter der Wand in 1500 m: sichtbar", found%outcome == PROBE_OPEN)
    call check("dort auch 80 m dahinter noch", .not. image%hides(distant, shifted(0.0, 0.0, 1420.0), plate_low, plate_high))
    call check("90 m dahinter: verdeckt", image%hides(distant, shifted(0.0, 0.0, 1410.0), plate_low, plate_high))
    ! Dieselbe Wand, die Kamera im Ursprung: S ist nur der Abstand der Platte (1540), der Vorbehalt
    ! 20 * 2^-24 * 1540 / 0,2 = 0,0092, die Grenze 1501,59 * 1,0092 / 0,9908 * 1,0001 = 1529,6 m.
    distant = matmul(perspective(FOV, ASPECT, NEAR, LONG_FAR), &
                     look_at([0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, -1.0_c_float], &
                             [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    call check("im Ursprung der Welt, 40 m hinter der Wand: verdeckt", &
               image%hides(distant, shifted(0.0, 0.0, -1540.0), plate_low, plate_high))
    call check("im Ursprung, 20 m dahinter: sichtbar", &
               .not. image%hides(distant, shifted(0.0, 0.0, -1520.0), plate_low, plate_high))
    ! Ohne den Vorbehalt zählt nur die Lage im Raum (so prüft ein Bild aus from_nearness, bis expect_gpu ihn setzt).
    call image%expect_gpu(NEAR, 0.0_c_float)
    call check("ohne Vorbehalt gilt schon die Platte 3,5 m hinter der Wand als verdeckt", &
               image%hides(distant, shifted(0.0, 0.0, -1503.5), plate_low, plate_high))
    call image%expect_gpu(NEAR)
    call check("mit ihm wieder nicht", .not. image%hides(distant, shifted(0.0, 0.0, -1503.5), plate_low, plate_high))

    ! Zurück zur Wand in der Nähe für die letzten Fälle.
    depth = 1.0_c_float
    depth(WALL_FIRST:WALL_LAST, :) = FAR / (FAR - NEAR) * (1.0_c_float - NEAR / WALL)
    call image%from_depth(depth, NEAR, FAR, 2.4e-7_c_float)
    place = shifted(0.0, 0.0, -20.0)

    ! Zweimal gerechnet: dieselben Bits.
    call again%from_depth(depth, NEAR, FAR, 2.4e-7_c_float)
    call check("zweimal gebaut ergibt dasselbe Bild", all(image%nearness == again%nearness) &
               .and. all(image%first == again%first))
    call check("und dieselbe Antwort", image%hides(camera, place, corner(-1.0), corner(1.0)) &
               .eqv. again%hides(camera, place, corner(-1.0), corner(1.0)))

    ! ---- Rasterhälfte ----
    ! Die Kamera wie oben: im Ursprung, Blick entlang -z, 60 Grad, 16 zu 9, Nah-Ebene 0,2. Ein Punkt im Abstand w
    ! fällt auf die Spalte 128 + 128 * x / (w * half_width) und die Zeile 72 - 72 * y / (w * half_height), beide ab 0
    ! mit Bruchteil (half_width = 1,0264, half_height = 0,57735); das Feld mit der Nummer n (ab 1) reicht von n - 1
    ! bis n. Gedeckt ist ein Feld nur, wenn der Verdecker es ganz deckt.
    ! from_boxes lässt den Vorbehalt für die Grafikkarte, wie er ist: hier zählt die Lage im Raum.
    call image%expect_gpu(NEAR, 0.0_c_float)
    walls = 0.0_c_float
    walls(:, :, 1) = shifted(0.0, 0.0, 0.0)
    walls(:, :, 2) = shifted(0.0, 0.0, 0.0)
    walls(:, :, 3) = shifted(0.0, 0.0, 0.0)
    walls(:, :, 4) = shifted(0.0, 0.0, 0.0)

    ! Frontal: eine Wand 10 vor der Kamera, 2 dick, von Spalte 63,5 bis 192,5 und Zeile 20,5 bis 100,5. Ganz gedeckt
    ! sind die Felder 65 bis 192 und 22 bis 100, das sind 128 * 79 = 10112; die Nähe ist überall 1/10.
    wall_low(:, 1) = [across(63.5, 10.0), down(100.5, 10.0), -12.0_c_float]
    wall_high(:, 1) = [across(192.5, 10.0), down(20.5, 10.0), -10.0_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("frontal: die Wand zählt, mit 128 mal 79 Feldern", used == 1 .and. shapes(1)%fields == 10112 &
               .and. count(image%nearness(:DEPTH_COLUMNS * DEPTH_ROWS) > 0.0_c_float) == 10112)
    call check("frontal: gedeckt sind genau die Felder, die die Wand ganz deckt", &
               image%at(1, 65, 22) > 0.0_c_float .and. image%at(1, 64, 22) == 0.0_c_float &
               .and. image%at(1, 65, 21) == 0.0_c_float .and. image%at(1, 192, 100) > 0.0_c_float &
               .and. image%at(1, 193, 100) == 0.0_c_float .and. image%at(1, 192, 101) == 0.0_c_float)
    call check("frontal: die Nähe ist die der Vorderfläche, abgerundet", &
               image%at(1, 100, 50) <= 0.1_c_float .and. image%at(1, 100, 50) > 0.1_c_float * (1.0_c_float - 3.0e-6_c_float))
    ! Die zweite Stufe: Feld (33, 12) fasst die Spalten 65, 66 und die Zeilen 23, 24; Feld (33, 11) die Zeilen 21, 22.
    call check("frontal: die Pyramide steht darüber", image%at(2, 33, 12) > 0.0_c_float .and. image%at(2, 33, 11) == 0.0_c_float &
               .and. image%at(2, 96, 50) > 0.0_c_float .and. image%at(2, 97, 50) == 0.0_c_float)
    place = shifted(0.0, 0.0, -20.0)
    call check("frontal: ein Quader hinter der gerasterten Wand ist verdeckt", image%hides(camera, place, corner(-1.0), corner(1.0)))
    call check("frontal: derselbe davor nicht", .not. image%hides(camera, shifted(0.0, 0.0, -5.0), corner(-1.0), corner(1.0)))
    call check("frontal: endet er ein Feld vor ihrer Kante, ist er verdeckt", &
               image%hides(camera, place, [across(180.0, 20.0), -0.5_c_float, 0.0_c_float], &
                           [across(190.5, 20.0), 0.5_c_float, 0.0_c_float]))
    call check("frontal: endet er im letzten Feld der Wand, ist er ohne Rand verdeckt", &
               image%hides(camera, place, [across(180.0, 20.0), -0.5_c_float, 0.0_c_float], &
                           [across(191.5, 20.0), 0.5_c_float, 0.0_c_float]))
    call check("frontal: steht er einen Bildpunkt über, gilt er als sichtbar", &
               .not. image%hides(camera, place, [across(180.0, 20.0), -0.5_c_float, 0.0_c_float], &
                                 [across(192.5, 20.0), 0.5_c_float, 0.0_c_float]))

    ! Zwei Wände mit einem Spalt in der Bildmitte, von Spalte 127,2 bis 127,8, beide über das Bild hinaus nach oben
    ! und unten. Die linke Wand zeigt der Kamera auch ihre rechte Seitenfläche: Deren hintere Kante (w = 12) liegt
    ! in Spalte 128 - 0,8 * 10 / 12 = 127,33, bis dort deckt die Wand. Das Feld 128 (von 127 bis 128) deckt keine
    ! der beiden ganz, es bleibt frei, auch wenn beide zusammen mehr als die Hälfte davon decken; 127 und 129 sind
    ! gedeckt. Links beginnt die Wand in Spalte 20,5: ab Feld 22.
    wall_low(:, 1) = [across(20.5, 10.0), down(160.0, 10.0), -12.0_c_float]
    wall_high(:, 1) = [across(127.2, 10.0), down(-16.0, 10.0), -10.0_c_float]
    wall_low(:, 2) = [across(127.8, 10.0), down(160.0, 10.0), -12.0_c_float]
    wall_high(:, 2) = [across(240.5, 10.0), down(-16.0, 10.0), -10.0_c_float]
    call image%from_boxes(camera, walls(:, :, :2), wall_low(:, :2), wall_high(:, :2), shapes, used)
    call check("zwei Wände mit Spalt: das Feld im Spalt bleibt frei, die daneben sind gedeckt", used == 2 &
               .and. image%at(1, 127, 72) > 0.0_c_float .and. image%at(1, 128, 72) == 0.0_c_float &
               .and. image%at(1, 129, 72) > 0.0_c_float .and. image%at(1, 21, 72) == 0.0_c_float &
               .and. image%at(1, 22, 72) > 0.0_c_float)
    call check("zwei Wände mit Spalt: bis an den oberen und unteren Rand des Bilds", &
               image%at(1, 50, 1) > 0.0_c_float .and. image%at(1, 50, DEPTH_ROWS) > 0.0_c_float)
    call check("zwei Wände mit Spalt: ein Quader hinter dem Spalt ist sichtbar", &
               .not. image%hides(camera, place, [across(120.0, 20.0), -0.5_c_float, 0.0_c_float], &
                                 [across(136.0, 20.0), 0.5_c_float, 0.0_c_float]))
    call check("zwei Wände mit Spalt: einer hinter der linken Wand ist verdeckt", &
               image%hides(camera, place, [across(40.0, 20.0), -0.5_c_float, 0.0_c_float], &
                           [across(60.0, 20.0), 0.5_c_float, 0.0_c_float]))

    ! Übereck: ein Würfel mit halber Kante 5 um (0, 0, -20), um 45 Grad um die Hochachse gedreht. Die nächste Kante
    ! liegt bei x = 0 im Abstand 20 - 5 * Wurzel 2 = 12,929, die seitlichen bei x = +-7,071 im Abstand 20, also in
    ! den Spalten 128 +- 44,09: gedeckt sind die Felder 85 bis 172. Beide Flächen fallen unter 45 Grad ab: Auf der
    ! rechten gilt w - x = 12,929, also Nähe = (1 - X * half_width) / 12,929 mit X = Spalte / 128 - 1, links mit
    ! umgekehrtem Vorzeichen. Ein Feld bekommt die Nähe an seiner fernsten Kante: rechts der Mitte an der rechten.
    walls(:, :, 1) = compose([0.0_c_float, 0.0_c_float, -20.0_c_float], [0.0_c_float, 0.25_c_float * 3.1415927_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    wall_low(:, 1) = corner(-5.0)
    wall_high(:, 1) = corner(5.0)
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    edge_away = 20.0_c_float - 5.0_c_float * sqrt(2.0_c_float)
    fine = used == 1
    do column = 85, 172
        ! Die fernste Kante des Felds: rechts der Mitte seine rechte (Spalte column), links seine linke (column - 1).
        expected = (1.0_c_float - (real(max(column, 257 - column), c_float) / 128.0_c_float - 1.0_c_float) * half_width) / edge_away
        if (.not. (image%at(1, column, 72) <= expected .and. image%at(1, column, 72) > expected * (1.0_c_float - 1.0e-5_c_float))) &
            fine = .false.
    end do
    call check("übereck: jedes Feld von 85 bis 172 hat die Nähe seiner fernsten Kante, ohne Naht in der Mitte", fine)
    call check("übereck: daneben ist frei", image%at(1, 84, 72) == 0.0_c_float .and. image%at(1, 173, 72) == 0.0_c_float)
    ! Feld 141 (rechte Kante bei Spalte 141, X = 0,1015625): (1 - 0,104245) / 12,929 = 0,069283, Abstand 14,43.
    call check("übereck: die Zahl von Hand", abs(1.0_c_float / image%at(1, 141, 72) - 14.434_c_float) < 2.0e-3_c_float)
    ! Ein Prüfling hinter der Kante im Abstand 14 liegt vor den Flächen links und rechts davon (dort Abstand über
    ! 14,4 erst ab Feld 141): sichtbar, obwohl seine Mitte hinter der Kante liegt. In 21 ist er verdeckt.
    call check("übereck: ein breiter Prüfling dicht hinter der Kante ist sichtbar", &
               .not. image%hides(camera, shifted(0.0, 0.0, -14.0), [-2.0_c_float, -0.5_c_float, 0.0_c_float], &
                                 [2.0_c_float, 0.5_c_float, 0.0_c_float]))
    call check("übereck: hinter dem ganzen Würfel ist er verdeckt", &
               image%hides(camera, shifted(0.0, 0.0, -28.0), [-2.0_c_float, -0.5_c_float, 0.0_c_float], &
                           [2.0_c_float, 0.5_c_float, 0.0_c_float]))

    ! Über die Nah-Ebene: eine Wand neben der Kamera, x von 2 bis 4, y von -3 bis 3, z von -30 bis +5 (hinter die
    ! Kamera). Zugewandt ist nur die Fläche x = 2: Nähe = X * half_width / 2. Ihr fernes Ende (w = 30) liegt in
    ! Spalte 128 + 128 * 2 / (30 * 1,0264) = 136,31; Feld 138 (von 137 bis 138) hat die Nähe seiner linken Kante,
    ! 0,0703125 * 1,0264 / 2 = 0,036084 (Abstand 27,71). Nach rechts reicht die Wand über den Bildrand. Ihre obere
    ! Kante (y = 3) verläuft im Bild von (136,31; 59,5) durch (176; 0): In der obersten Zeile ist ab Feld 178
    ! gedeckt, Feld 176 nicht.
    walls(:, :, 1) = shifted(0.0, 0.0, 0.0)
    wall_low(:, 1) = [2.0_c_float, -3.0_c_float, -30.0_c_float]
    wall_high(:, 1) = [4.0_c_float, 3.0_c_float, 5.0_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("über die Nah-Ebene: beschnitten und bis zum Bildrand gedeckt", used == 1 &
               .and. image%at(1, 137, 72) == 0.0_c_float .and. image%at(1, 138, 72) > 0.0_c_float &
               .and. image%at(1, DEPTH_COLUMNS, 72) > 0.0_c_float .and. image%at(1, DEPTH_COLUMNS, 1) > 0.0_c_float &
               .and. image%at(1, DEPTH_COLUMNS, DEPTH_ROWS) > 0.0_c_float)
    call check("über die Nah-Ebene: die Nähe der schrägen Fläche von Hand", &
               abs(1.0_c_float / image%at(1, 138, 72) - 27.713_c_float) < 3.0e-3_c_float &
               .and. abs(image%at(1, 201, 1) - 0.5625_c_float * half_width / 2.0_c_float) < 1.0e-5_c_float)
    call check("über die Nah-Ebene: die schräge obere Kante", image%at(1, 178, 1) > 0.0_c_float .and. image%at(1, 176, 1) == 0.0_c_float)
    call check("über die Nah-Ebene: ein Quader hinter der Wand ist verdeckt, einer vor ihr nicht", &
               image%hides(camera, shifted(8.0, 0.0, -8.0), corner(-0.5), corner(0.5)) &
               .and. .not. image%hides(camera, shifted(1.0, 0.0, -8.0), corner(-0.2), corner(0.2)))

    ! Die Nah-Ebene im Verdecker: dieselbe Wand, aber ab x = 0,1. Nähe = X * half_width / 0,1; über 1 / 0,2 = 5 (die
    ! Nah-Ebene) liegt sie ab X = 0,4871, Spalte 190,35. Ein Feld zählt nur, wenn seine Vorderfläche überall hinter
    ! der Nah-Ebene liegt: bis Feld 190 (rechte Kante 190). Das ferne Ende liegt in Spalte 128,42: ab Feld 130.
    wall_low(1, 1) = 0.1_c_float
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("Nah-Ebene im Verdecker: wo seine Vorderfläche vor ihr liegt, bleibt das Bild frei", used == 1 &
               .and. image%at(1, 129, 72) == 0.0_c_float .and. image%at(1, 130, 72) > 0.0_c_float &
               .and. image%at(1, 190, 72) > 0.0_c_float .and. image%at(1, 191, 72) == 0.0_c_float &
               .and. image%at(1, DEPTH_COLUMNS, 72) == 0.0_c_float)
    ! Feld 130: linke Kante 129, X = 0,0078125, Nähe 0,080188, Abstand 12,47.
    call check("Nah-Ebene im Verdecker: die Nähe von Hand", abs(1.0_c_float / image%at(1, 130, 72) - 12.471_c_float) < 2.0e-3_c_float)

    ! Die Kamera im Verdecker, der Verdecker hinter der Kamera, und einer ganz vor der Nah-Ebene: nichts.
    wall_low(:, 1) = corner(-3.0)
    wall_high(:, 1) = corner(3.0)
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("die Kamera im Verdecker: nichts gerastert", used == 0 .and. all(image%nearness == 0.0_c_float))
    wall_low(:, 1) = [-3.0_c_float, -3.0_c_float, 5.0_c_float]
    wall_high(:, 1) = [3.0_c_float, 3.0_c_float, 10.0_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("der Verdecker hinter der Kamera: nichts", used == 0 .and. all(image%nearness == 0.0_c_float))
    wall_low(:, 1) = [-0.05_c_float, -0.05_c_float, -0.15_c_float]
    wall_high(:, 1) = [0.05_c_float, 0.05_c_float, -0.05_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used, 0.0_c_float)
    call check("der Verdecker ganz vor der Nah-Ebene: nichts", used == 0 .and. all(image%nearness == 0.0_c_float))
    ! Ohne Rauminhalt (eine Platte) zählt er nicht.
    wall_low(:, 1) = [-3.0_c_float, -3.0_c_float, -10.0_c_float]
    wall_high(:, 1) = [3.0_c_float, 3.0_c_float, -10.0_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("eine Platte ohne Dicke: nichts", used == 0)

    ! Auswahl: Ein Würfel mit halber Kante 0,5 in 20 Abstand (Vorderfläche in 19,5) deckt im Bild 6,4 mal 6,4 Felder,
    ! 0,11 % der Fläche: Mit der Vorgabe (0,5 %) zählt er nicht, ohne Schwelle mit den Feldern 126 bis 131 und
    ! 70 bis 75, das sind 36.
    walls(:, :, 1) = shifted(0.0, 0.0, -20.0)
    wall_low(:, 1) = corner(-0.5)
    wall_high(:, 1) = corner(0.5)
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("Auswahl: ein kleiner Verdecker zählt mit der Vorgabe nicht", used == 0)
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used, 0.0_c_float)
    call check("Auswahl: ohne Schwelle zählt er, mit 36 Feldern", used == 1 .and. shapes(1)%fields == 36 &
               .and. image%at(1, 126, 70) > 0.0_c_float .and. image%at(1, 125, 70) == 0.0_c_float &
               .and. image%at(1, 131, 75) > 0.0_c_float .and. image%at(1, 131, 76) == 0.0_c_float)

    ! Bildrand links oben: eine Wand von weit links außerhalb bis Spalte 30,5 und von oberhalb bis Zeile 40,5, 2 dick.
    ! Die Kamera sieht auch ihre rechte und ihre untere Seitenfläche, deren hintere Kanten (w = 12) zur Bildmitte
    ! hin liegen: Spalte 128 - 97,5 * 10 / 12 = 46,75 und Zeile 72 - 31,5 * 10 / 12 = 45,75. Gedeckt sind die Felder
    ! 1 bis 46 und 1 bis 45, das sind 2070.
    walls(:, :, 1) = shifted(0.0, 0.0, 0.0)
    wall_low(:, 1) = [across(-300.0, 10.0), down(40.5, 10.0), -12.0_c_float]
    wall_high(:, 1) = [across(30.5, 10.0), down(-200.0, 10.0), -10.0_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("Bildrand: was über den Rand hinausragt, deckt bis zum Rand", used == 1 .and. shapes(1)%fields == 2070 &
               .and. image%at(1, 1, 1) > 0.0_c_float .and. image%at(1, 46, 45) > 0.0_c_float &
               .and. image%at(1, 47, 45) == 0.0_c_float .and. image%at(1, 46, 46) == 0.0_c_float)
    ! Vorn (Feld 30, 40) die Nähe der Vorderfläche; im Feld (46, 20) die der Seitenfläche an der rechten Kante des
    ! Felds, Spalte 46: Auf ihr ist x fest (das der Spalte 30,5 in 10 Abstand), also w = 10 * 97,5 / 82 = 11,89.
    call check("Bildrand: vorn die Vorderfläche, daneben die Seitenfläche", &
               abs(1.0_c_float / image%at(1, 30, 40) - 10.0_c_float) < 1.0e-3_c_float &
               .and. abs(1.0_c_float / image%at(1, 46, 20) - 11.890_c_float) < 2.0e-3_c_float)

    ! Die Kamera genau in der Ebene einer Fläche (das Dach auf Augenhöhe): Der Verdecker zählt trotzdem, um ein
    ! Weniges dünner gerechnet; die Zeile an der Kante geht dabei verloren. Der Quader x von -4 bis -2, y von -2 bis
    ! 0, z von -9 bis -8: Die Vorderfläche (w = 8) reicht von Spalte 128 - 62,35 = 65,65 bis 96,82, die Seitenfläche
    ! bis 128 - 31,18 * 8 / 9 = 100,29; die Oberkante liegt in Zeile 72, die untere bei 72 + 31,18 = 103,18. Gedeckt
    ! sind die Zeilen 74 bis 103 (Zeile 73, an der Kante, entfällt) und in Zeile 90 die Felder 67 bis 100.
    wall_low(:, 1) = [-4.0_c_float, -2.0_c_float, -9.0_c_float]
    wall_high(:, 1) = [-2.0_c_float, 0.0_c_float, -8.0_c_float]
    call image%from_boxes(camera, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("Kamera in der Ebene des Dachs: der Verdecker zählt weiter", used == 1 &
               .and. image%at(1, 80, 73) == 0.0_c_float .and. image%at(1, 80, 74) > 0.0_c_float &
               .and. image%at(1, 67, 90) > 0.0_c_float .and. image%at(1, 66, 90) == 0.0_c_float &
               .and. image%at(1, 100, 90) > 0.0_c_float .and. image%at(1, 101, 90) == 0.0_c_float &
               .and. image%at(1, 80, 103) > 0.0_c_float .and. image%at(1, 80, 104) == 0.0_c_float)

    ! Mehrere Verdecker, Bänder und Folge: der Würfel übereck, die Wand neben der Kamera, die frontale Wand dahinter
    ! und eine kleine davor. Das Bild ist mit 1, 4 und 7 Bändern und in umgekehrter Folge Bit für Bit dasselbe.
    walls(:, :, 1) = compose([0.0_c_float, 0.0_c_float, -20.0_c_float], [0.0_c_float, 0.25_c_float * 3.1415927_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    wall_low(:, 1) = corner(-5.0)
    wall_high(:, 1) = corner(5.0)
    wall_low(:, 2) = [2.0_c_float, -3.0_c_float, -30.0_c_float]
    wall_high(:, 2) = [4.0_c_float, 3.0_c_float, 5.0_c_float]
    wall_low(:, 3) = [-60.0_c_float, -20.0_c_float, -52.0_c_float]
    wall_high(:, 3) = [10.0_c_float, 20.0_c_float, -50.0_c_float]
    wall_low(:, 4) = [-4.0_c_float, -2.0_c_float, -9.0_c_float]
    wall_high(:, 4) = [-2.0_c_float, 0.0_c_float, -8.0_c_float]
    call image%from_boxes(camera, walls, wall_low, wall_high, shapes, used, bands=1)
    call check("mehrere Verdecker: alle vier zählen", used == 4)
    ! Feld (100, 72) liegt im Würfel übereck (Abstand unter 20) und in der Wand dahinter (50): Es gilt der nähere.
    call check("mehrere Verdecker: je Feld gilt der nächste", 1.0_c_float / image%at(1, 100, 72) < 20.0_c_float &
               .and. abs(1.0_c_float / image%at(1, 40, 72) - 50.0_c_float) < 1.0e-2_c_float)
    call again%from_boxes(camera, walls, wall_low, wall_high, other_shapes, used, bands=4)
    fine = all(image%nearness == again%nearness)
    call again%from_boxes(camera, walls, wall_low, wall_high, other_shapes, used, bands=7)
    fine = fine .and. all(image%nearness == again%nearness)
    call again%from_boxes(camera, walls, wall_low, wall_high, other_shapes, used)
    fine = fine .and. all(image%nearness == again%nearness)
    call check("mehrere Verdecker: mit 1, 4 und 7 Bändern dasselbe Bild", fine)
    call again%from_occluders(shapes(4:1:-1))
    call check("mehrere Verdecker: in umgekehrter Folge dasselbe Bild", all(image%nearness == again%nearness))

    ! Fern vom Ursprung: die Kamera in (20000, 50, 20000), Blick entlang -z, eine Wand 100 davor (Vorderfläche bei
    ! z = 19900), 20 dick. Die Nähe ist 1/100, auf sechs Stellen; 2 cm hinter der Vorderfläche ist ein Prüfling
    ! verdeckt, 2 cm davor nicht. (In einfacher Genauigkeit lösen Koordinaten um 20000 nur 2 mm auf.)
    distant = matmul(perspective(FOV, ASPECT, NEAR, LONG_FAR), &
                     look_at([20000.0_c_float, 50.0_c_float, 20000.0_c_float], [20000.0_c_float, 50.0_c_float, 19000.0_c_float], &
                             [0.0_c_float, 1.0_c_float, 0.0_c_float]))
    walls(:, :, 1) = shifted(0.0, 0.0, 0.0)
    wall_low(:, 1) = [19900.0_c_float, 0.0_c_float, 19880.0_c_float]
    wall_high(:, 1) = [20100.0_c_float, 100.0_c_float, 19900.0_c_float]
    call image%from_boxes(distant, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), shapes, used)
    call check("fern vom Ursprung: die Nähe der Wand stimmt auf sechs Stellen", used == 1 &
               .and. image%at(1, 128, 72) <= 0.01_c_float .and. image%at(1, 128, 72) > 0.01_c_float * (1.0_c_float - 3.0e-6_c_float))
    call check("fern vom Ursprung: 2 cm hinter der Vorderfläche verdeckt, 2 cm davor sichtbar", &
               image%hides(distant, shifted(20000.0, 50.0, 19899.98), plate_low, plate_high) &
               .and. .not. image%hides(distant, shifted(20000.0, 50.0, 19900.02), plate_low, plate_high))
    ! Mit dem Vorbehalt für die Grafikkarte (ihn schaltet der Rufer ein, wenn das Bild der Karte zählt): Die Glieder
    ! von clip.w sind zusammen rund 39840 groß, der Vorbehalt ist 20 * 2^-24 * 39840 / 0,2 = 0,2375 der Nähe;
    ! verdeckt ist erst, was weiter weg liegt als 100 * 1,2375 / 0,7625 * 1,0001 = 162,3.
    call image%expect_gpu(NEAR)
    call check("fern vom Ursprung, mit Vorbehalt für die Karte: erst ab 162 Abstand verdeckt", &
               .not. image%hides(distant, shifted(20000.0, 50.0, 19899.98), plate_low, plate_high) &
               .and. .not. image%hides(distant, shifted(20000.0, 50.0, 19845.0), plate_low, plate_high) &
               .and. image%hides(distant, shifted(20000.0, 50.0, 19830.0), plate_low, plate_high))
    call image%expect_gpu(NEAR, 0.0_c_float)
    ! Die Wand über eine Matrix statt über ihre Koordinaten aufgestellt: dasselbe Bild der Nähe.
    walls(:, :, 1) = shifted(20000.0, 50.0, 19890.0)
    wall_low(:, 1) = [-100.0_c_float, -50.0_c_float, -10.0_c_float]
    wall_high(:, 1) = [100.0_c_float, 50.0_c_float, 10.0_c_float]
    call again%from_boxes(distant, walls(:, :, :1), wall_low(:, :1), wall_high(:, :1), other_shapes, used)
    call check("fern vom Ursprung: über die Matrix aufgestellt dasselbe", all(image%nearness == again%nearness))

    if (failures > 0) then
        print '(a, i0, a)', "occlusion_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "occlusion_check: alle Prüfungen bestanden"

contains

    ! Eine Matrix, die nur verschiebt.
    pure function shifted(x, y, z) result(m)
        real, intent(in) :: x, y, z
        real(c_float) :: m(4, 4)

        integer :: i

        m = 0.0_c_float
        do i = 1, 4
            m(i, i) = 1.0_c_float
        end do
        m(1:3, 4) = real([x, y, z], c_float)
    end function shifted

    ! Die Ecke eines Würfels mit halber Kante |reach|.
    pure function corner(reach) result(point)
        real, intent(in) :: reach
        real(c_float) :: point(3)

        point = real(reach, c_float)
    end function corner

    ! Das x in der Welt, das im Abstand away auf die Stelle column des Tiefenbilds fällt (in Feldern ab 0, mit
    ! Bruchteil).
    pure function across(column, away) result(x)
        real, intent(in) :: column, away
        real(c_float) :: x

        x = (2.0_c_float * real(column, c_float) / real(DEPTH_COLUMNS, c_float) - 1.0_c_float) * half_width * real(away, c_float)
    end function across

    ! Das y in der Welt, das im Abstand away auf die Stelle row des Tiefenbilds fällt (in Feldern ab 0, mit
    ! Bruchteil; Zeile 0 ist oben).
    pure function down(row, away) result(y)
        real, intent(in) :: row, away
        real(c_float) :: y

        y = (1.0_c_float - 2.0_c_float * real(row, c_float) / real(DEPTH_ROWS, c_float)) * half_height * real(away, c_float)
    end function down

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program occlusion_check
