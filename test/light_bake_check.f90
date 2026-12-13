! Area: light
! Modultest für light_bake: das Vorberechnen von Messpunkten an Fällen, deren Ergebnis sich ausrechnen lässt (offener
! Himmel, Boden in der Sonne, Schatten, dichter Kasten, Boden unter einer Lampe und unter einem Strahler, leuchtender
! Kasten, Boden mit einem Bild, ausgestanzte Platte), der zweite Rückwurf an einer Wand, die nur der Boden beleuchtet,
! steckende Messpunkte und dass das Ergebnis nicht davon abhängt, wie die Messpunkte verteilt werden.
program light_bake_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: real64
    use :: light_bake, only: bake_image, bake_probes, bake_texels, bake_world, fill_buried
    use :: ray_scene, only: traced_scene
    implicit none

    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0, 0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0, &
                                                          0.0, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 1.0], [4, 4])
    real(c_float), parameter :: GROUND(3) = [0.5_c_float, 0.6_c_float, 0.7_c_float]
    real(c_float), parameter :: SUN_COLOR(3) = [2.0_c_float, 1.5_c_float, 1.0_c_float]
    real(c_float), parameter :: SPACING(3) = [1.0_c_float, 1.0_c_float, 1.0_c_float]
    integer, parameter :: PATHS = 2048
    type(traced_scene) :: empty, ground_only, shaded, walled, box, painted, holed
    real(c_float), parameter :: LAMP_COLOR(3) = [10.0_c_float, 8.0_c_float, 6.0_c_float]
    real(c_float), parameter :: LAMP_HEIGHT = 3.0_c_float, LAMP_RANGE = 20.0_c_float
    real(c_float), parameter :: NO_DIRECTION(3, 1) = reshape([0.0_c_float, -1.0_c_float, 0.0_c_float], [3, 1])
    real(c_float) :: first_texel(3), second_texel(3)
    type(bake_world) :: world
    real(c_float) :: light(3, 6, 4), again(3, 6, 4), halves(3, 6, 4), expected(3), sun(3)
    real(c_float) :: grid(3, 6, 4, 1, 1)
    logical :: buried(4), buried_again(4), stuck(4, 1, 1)
    real(c_float) :: texel_positions(3, 1), texel_normals(3, 1), texel_direct(3, 1), texel_indirect(3, 1)
    integer :: texel_numbers(1)
    logical :: texel_lost(1)
    integer :: failures, face

    failures = 0
    allocate (world%surfaces(2), world%images(0))
    world%surfaces(1)%color = GROUND
    world%surfaces(2)%color = [0.5_c_float, 0.5_c_float, 0.5_c_float]

    ! Ohne Geometrie und ohne Himmel: aus jeder Richtung das gleichmäßige Umgebungslicht.
    call empty%build()
    world%sky%sky = .false.
    world%sky%ambient = [0.2_c_float, 0.3_c_float, 0.4_c_float]
    world%sky%sun_color = 0.0_c_float
    call bake_probes(empty, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, &
                     light(:, :, :1), buried(:1))
    call check("offener Himmel: gleichmäßiges Licht aus allen sechs Richtungen", &
               all(abs(light(:, :, 1) - spread(world%sky%ambient, 2, 6)) < 0.01_c_float * spread(world%sky%ambient, 2, 6)))
    call check("und der Messpunkt steckt nicht", .not. buried(1))

    ! Ein großer Boden bei y = 0 in der Sonne, sonst Dunkelheit. Ein Messpunkt einen Meter darüber: Von unten kommt
    ! Farbe mal Sonne mal Kosinus, von oben nichts, von der Seite die Hälfte.
    sun = [0.3_c_float, 0.8_c_float, 0.2_c_float]
    sun = sun / norm2(sun)
    world%sky%ambient = 0.0_c_float
    world%sky%sun_direction = sun
    world%sky%sun_color = SUN_COLOR
    expected = GROUND * SUN_COLOR * sun(2)
    call add_quad(ground_only, [-2000.0_c_float, 0.0_c_float, -2000.0_c_float], [0.0_c_float, 0.0_c_float, 4000.0_c_float], &
                  [4000.0_c_float, 0.0_c_float, 0.0_c_float], 1)
    call ground_only%build()
    ! Zwei Messpunkte übereinander: der erste unter dem Boden, der zweite darüber.
    call bake_probes(ground_only, world, [0.0_c_float, -1.0_c_float, 0.0_c_float], [1.0_c_float, 2.0_c_float, 1.0_c_float], &
                     [1, 2, 1], [1, 2], PATHS, light(:, :, :2), buried(:2))
    call check("Boden in der Sonne: von unten Farbe mal Sonne mal Kosinus", all(abs(light(:, 4, 2) - expected) < 0.02_c_float * expected))
    call check("von oben nichts", all(light(:, 3, 2) == 0.0_c_float))
    do face = 1, 6
        if (face == 3 .or. face == 4) cycle
        call check("von der Seite die Hälfte", all(abs(light(:, face, 2) - 0.5_c_float * expected) < 0.03_c_float * expected))
    end do
    call check("der Messpunkt über dem Boden steckt nicht, der darunter steckt", buried(1) .and. .not. buried(2))

    ! Dasselbe mit einer Platte hoch darüber: Der Boden liegt im Schatten, es bleibt überall dunkel.
    call add_quad(shaded, [-2000.0_c_float, 0.0_c_float, -2000.0_c_float], [0.0_c_float, 0.0_c_float, 4000.0_c_float], &
                  [4000.0_c_float, 0.0_c_float, 0.0_c_float], 1)
    call add_quad(shaded, [-2000.0_c_float, 50.0_c_float, -2000.0_c_float], [4000.0_c_float, 0.0_c_float, 0.0_c_float], &
                  [0.0_c_float, 0.0_c_float, 4000.0_c_float], 2)
    call shaded%build()
    call bake_probes(shaded, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, &
                     light(:, :, :1), buried(:1))
    call check("unter einer Platte liegt der Boden im Schatten", all(light(:, :, 1) == 0.0_c_float))

    ! Eine vier Meter hohe Wand bei x = 0, Vorderseite nach +x, die Sonne steht dahinter: Die Wand selbst bekommt
    ! kein Sonnenlicht, nur das, was der besonnte Boden vor ihr zurückwirft. Ein Messpunkt vor der Wand sieht aus
    ! ihrer Richtung also nur Licht nach zwei Rückwürfen.
    sun = [-0.5_c_float, 0.8_c_float, 0.0_c_float]
    world%sky%sun_direction = sun / norm2(sun)
    call add_quad(walled, [-2000.0_c_float, 0.0_c_float, -2000.0_c_float], [0.0_c_float, 0.0_c_float, 4000.0_c_float], &
                  [4000.0_c_float, 0.0_c_float, 0.0_c_float], 1)
    call add_quad(walled, [0.0_c_float, 0.0_c_float, 500.0_c_float], [0.0_c_float, 0.0_c_float, -1000.0_c_float], &
                  [0.0_c_float, 4.0_c_float, 0.0_c_float], 2)
    call walled%build()
    call bake_probes(walled, world, [2.0_c_float, 0.5_c_float, 0.0_c_float], SPACING, [4, 1, 1], [1, 2, 3, 4], PATHS, &
                     light, buried)
    ! Der erste Messpunkt steht im Schatten der Wand dicht davor: Was er aus -x sieht, ist fast nur die Wand.
    call check("die Wand wirft das Licht des Bodens zurück (zweiter Rückwurf)", all(light(:, 1, 1) > 0.005_c_float))
    call check("aber weniger, als sie in der Sonne zurückwürfe", all(light(:, 1, 1) < world%surfaces(2)%color * GROUND * SUN_COLOR))
    call check("keiner der vier Messpunkte steckt", .not. any(buried))

    ! Dieselben Messpunkte noch einmal und in zwei Hälften: bitgleich.
    call bake_probes(walled, world, [2.0_c_float, 0.5_c_float, 0.0_c_float], SPACING, [4, 1, 1], [1, 2, 3, 4], PATHS, &
                     again, buried_again)
    call check("derselbe Aufruf ergibt dasselbe", all(again == light) .and. all(buried_again .eqv. buried))
    call bake_probes(walled, world, [2.0_c_float, 0.5_c_float, 0.0_c_float], SPACING, [4, 1, 1], [3, 4], PATHS, &
                     halves(:, :, 3:4), buried_again(3:4))
    call bake_probes(walled, world, [2.0_c_float, 0.5_c_float, 0.0_c_float], SPACING, [4, 1, 1], [1, 2], PATHS, &
                     halves(:, :, 1:2), buried_again(1:2))
    call check("in zwei Hälften gerechnet ergibt dasselbe", all(halves == light))

    ! Ein geschlossener Kasten mit Innenseiten um den Messpunkt, draußen heller Himmel: Innen bleibt es dunkel. Jeder
    ! Strahl, der durch eine Kante rutschte, brächte Licht.
    world%sky%sun_color = 0.0_c_float
    world%sky%ambient = 1.0_c_float
    call add_quad(box, [-1.0_c_float, -1.0_c_float, -1.0_c_float], [0.0_c_float, 0.0_c_float, 2.0_c_float], [2.0_c_float, 0.0_c_float, 0.0_c_float], 1)
    call add_quad(box, [-1.0_c_float, 1.0_c_float, -1.0_c_float], [2.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 2.0_c_float], 1)
    call add_quad(box, [-1.0_c_float, -1.0_c_float, -1.0_c_float], [0.0_c_float, 2.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 2.0_c_float], 2)
    call add_quad(box, [1.0_c_float, -1.0_c_float, -1.0_c_float], [0.0_c_float, 0.0_c_float, 2.0_c_float], [0.0_c_float, 2.0_c_float, 0.0_c_float], 2)
    call add_quad(box, [-1.0_c_float, -1.0_c_float, -1.0_c_float], [2.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 2.0_c_float, 0.0_c_float], 2)
    call add_quad(box, [-1.0_c_float, -1.0_c_float, 1.0_c_float], [0.0_c_float, 2.0_c_float, 0.0_c_float], [2.0_c_float, 0.0_c_float, 0.0_c_float], 2)
    call box%build()
    call bake_probes(box, world, [0.0_c_float, 0.0_c_float, 0.0_c_float], [3.0_c_float, 1.0_c_float, 1.0_c_float], [2, 1, 1], &
                     [1, 2], 4 * PATHS, light(:, :, :2), buried(:2))
    call check("im geschlossenen Kasten bleibt es dunkel", all(light(:, :, 1) == 0.0_c_float) .and. .not. buried(1))
    call check("der Messpunkt außerhalb des Kastens steckt (er sieht Rückseiten)", buried(2))

    ! Ein leuchtender Kasten: Jede Wand strahlt selbst und wirft die Hälfte zurück. Der Messpunkt sieht aus jeder
    ! Richtung das Leuchten der ersten Wand und das der zweiten und dritten, je um die Farbe geschwächt.
    world%sky%ambient = 0.0_c_float
    world%surfaces(1)%color = 0.5_c_float
    world%surfaces(2)%color = 0.5_c_float
    world%surfaces(:)%emissive(1) = 1.0_c_float
    world%surfaces(:)%emissive(2) = 2.0_c_float
    world%surfaces(:)%emissive(3) = 3.0_c_float
    call bake_probes(box, world, [0.0_c_float, 0.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    call check("leuchtender Kasten: Leuchten mal (1 + Farbe + Farbe im Quadrat)", &
               all(abs(light(:, :, 1) - 1.75_c_float * spread([1.0_c_float, 2.0_c_float, 3.0_c_float], 2, 6)) &
                   < 0.01_c_float * 1.75_c_float * spread([1.0_c_float, 2.0_c_float, 3.0_c_float], 2, 6)))
    world%surfaces(:)%emissive(1) = 0.0_c_float
    world%surfaces(:)%emissive(2) = 0.0_c_float
    world%surfaces(:)%emissive(3) = 0.0_c_float
    world%surfaces(1)%color = GROUND

    ! Eine Lampe drei Meter über dem Boden, der Messpunkt einen Meter über dem Boden genau darunter: Was von unten
    ! kommt, ist ein Integral über den Abstand vom Fußpunkt und lässt sich nachrechnen (lamp_floor).
    call world%lamps%set(reshape([0.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [LAMP_RANGE], &
                         NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1)
    call bake_probes(ground_only, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], 4 * PATHS, &
                     light(:, :, :1), buried(:1))
    expected = GROUND * LAMP_COLOR * lamp_floor(0.0_c_float, 0.0_c_float)
    call check("Boden unter einer Lampe: von unten das nachgerechnete Licht", all(abs(light(:, 4, 1) - expected) < 0.03_c_float * expected))
    call check("von oben nichts (die Lampe selbst zählt am Messpunkt nicht)", all(light(:, 3, 1) == 0.0_c_float))
    ! Unter der Platte bei y = 50 steht die Lampe frei; eine Platte zwischen Lampe und Boden hält ihr Licht ab.
    call bake_probes(shaded, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    call check("eine Platte über der Lampe ändert am Boden nichts Grundsätzliches", all(light(:, 4, 1) > 0.5_c_float * expected))
    call world%lamps%set(reshape([0.0_c_float, 60.0_c_float, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [200.0_c_float], &
                         NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1)
    call bake_probes(shaded, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    call check("eine Platte zwischen Lampe und Boden wirft Schatten", all(light(:, 4, 1) == 0.0_c_float))
    ! Dieselbe Lampe als Strahler nach unten (voll bis Kosinus 0,9, aus ab 0,7) und nach oben.
    call world%lamps%set(reshape([0.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [LAMP_RANGE], &
                         NO_DIRECTION, reshape([0.9_c_float, 0.7_c_float], [2, 1]), 1)
    call bake_probes(ground_only, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], 4 * PATHS, &
                     light(:, :, :1), buried(:1))
    expected = GROUND * LAMP_COLOR * lamp_floor(0.9_c_float, 0.7_c_float)
    call check("Boden unter einem Strahler: nur das Licht in seinem Kegel", all(abs(light(:, 4, 1) - expected) < 0.03_c_float * expected))
    call world%lamps%set(reshape([0.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [LAMP_RANGE], &
                         -NO_DIRECTION, reshape([0.9_c_float, 0.7_c_float], [2, 1]), 1)
    call bake_probes(ground_only, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    call check("ein Strahler nach oben beleuchtet den Boden nicht", all(light(:, :, 1) == 0.0_c_float))
    ! Abfallkurve smooth: Dieselbe Lampe mit Kennzeichen 2 ergibt das nachgerechnete Integral der Kurve; der
    ! Vorberechner nimmt sie also genauso wie das Laufzeitlicht (beide über relight_lamp).
    call world%lamps%set(reshape([0.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [LAMP_RANGE], &
                         NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1, [2.0_c_float])
    call bake_probes(ground_only, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], 4 * PATHS, &
                     light(:, :, :1), buried(:1))
    expected = GROUND * LAMP_COLOR * lamp_floor(0.0_c_float, 0.0_c_float, 2)
    call check("Boden unter einer Lampe mit Abfallkurve smooth: das nachgerechnete Integral der Kurve", &
               all(abs(light(:, 4, 1) - expected) < 0.03_c_float * expected))

    ! Röhrenlicht: Eine Strecke der Länge 0 gleicht dem Punktlicht; eine waagerechte Strecke längs x
    ! über drei Messpunkten längs x ist bei allen gleich hell (Symmetrie) und trägt mehr als das Punktlicht.
    call world%lamps%set(reshape([0.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [LAMP_RANGE], &
                         NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1, [8.0_c_float], [.true.], &
                         reshape([0.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]))
    call bake_probes(ground_only, world, [-1.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [3, 1, 1], [1, 2, 3], 4 * PATHS, &
                     light(:, :, :3), buried(:3))
    expected = GROUND * LAMP_COLOR * lamp_floor(0.0_c_float, 0.0_c_float)
    ! Der mittlere Messpunkt liegt genau unter der Strecke; die äußeren haben einen anderen Abstand.
    call check("Röhre der Länge 0 rechnet im Vorberechner wie das Punktlicht", &
               all(abs(light(:, 4, 2) - expected) < 0.03_c_float * expected))
    call world%lamps%set(reshape([-10.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [LAMP_RANGE], &
                         NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1, [8.0_c_float], [.true.], &
                         reshape([10.0_c_float, LAMP_HEIGHT, 0.0_c_float], [3, 1]))
    call bake_probes(ground_only, world, [-1.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [3, 1, 1], [1, 2, 3], 4 * PATHS, &
                     light(:, :, :3), buried(:3))
    call check("Röhre: unter ihrer Strecke sind alle drei Messpunkte gleich hell", &
               all(abs(light(:, 4, 2) - light(:, 4, 1)) < 0.02_c_float * light(:, 4, 1)) &
               .and. all(abs(light(:, 4, 3) - light(:, 4, 1)) < 0.02_c_float * light(:, 4, 1)))
    call check("Röhre: mehr Licht als das Punktlicht an ihrem Anfang", light(1, 4, 2) > 1.1_c_float * expected(1))
    ! Eine Platte zwischen Röhre und Boden hält ihr Licht ab (derselbe Schattenstrahl wie bei der Lampe; die Röhre
    ! steht dazu über der Platte der Szene shaded bei y = 50 wie im Fall der Lampe zuvor). Der Lichtkarten-Weg zeigt
    ! das direkte Lampenlicht an einer Bodenstelle ohne Umweg über die Strahlen des Messpunkts.
    call world%lamps%set(reshape([0.0_c_float, 60.0_c_float, 0.0_c_float], [3, 1]), reshape(LAMP_COLOR, [3, 1]), [200.0_c_float], &
                         NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 1, [8.0_c_float], [.true.], &
                         reshape([40.0_c_float, 60.0_c_float, 0.0_c_float], [3, 1]))
    texel_positions(:, 1) = [1.0_c_float, 0.0_c_float, 0.0_c_float]
    texel_normals(:, 1) = [0.0_c_float, 1.0_c_float, 0.0_c_float]
    texel_numbers(1) = 1
    call bake_texels(ground_only, world, texel_positions, texel_normals, texel_numbers, 1, .true., texel_direct, &
                     texel_indirect, texel_lost)
    call check("Röhre über dem Boden: direktes Licht an der Bodenstelle", any(texel_direct > 1.0e-4_c_float))
    call bake_texels(shaded, world, texel_positions, texel_normals, texel_numbers, 1, .true., texel_direct, &
                     texel_indirect, texel_lost)
    call check("eine Platte zwischen Röhre und Boden wirft Schatten", all(texel_direct == 0.0_c_float))
    call world%lamps%set(NO_DIRECTION, NO_DIRECTION, [1.0_c_float], NO_DIRECTION, reshape([0.0_c_float, 0.0_c_float], [2, 1]), 0)

    ! Ein Boden mit einem Bild aus zwei Bildpunkten: links (x < 0) der eine, rechts der andere. Eine Fläche, die nach
    ! -x schaut, sieht nur die linke Hälfte des Bodens, eine nach +x nur die rechte, eine nach unten beide.
    sun = [0.3_c_float, 0.8_c_float, 0.2_c_float]
    sun = sun / norm2(sun)
    world%sky%sun_direction = sun
    world%sky%sun_color = SUN_COLOR
    first_texel = [0.2_c_float, 0.4_c_float, 0.6_c_float]
    second_texel = [0.6_c_float, 0.2_c_float, 0.4_c_float]
    deallocate (world%images)
    allocate (world%images(3))
    allocate (world%images(1)%texels(4, 2, 1), world%images(2)%texels(4, 1, 1), world%images(3)%texels(4, 1, 1))
    world%images(1)%texels(:, 1, 1) = [first_texel, 1.0_c_float]
    world%images(1)%texels(:, 2, 1) = [second_texel, 1.0_c_float]
    world%images(2)%texels(:, 1, 1) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 0.0_c_float]
    world%images(3)%texels(:, 1, 1) = [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float]
    world%surfaces(1)%color = 1.0_c_float
    world%surfaces(1)%image = 1
    call add_quad(painted, [-2000.0_c_float, 0.0_c_float, -2000.0_c_float], [0.0_c_float, 0.0_c_float, 4000.0_c_float], &
                  [4000.0_c_float, 0.0_c_float, 0.0_c_float], 1, &
                  reshape([0.001_c_float, 0.0_c_float, 0.001_c_float, 1.0_c_float, 0.999_c_float, 1.0_c_float, 0.999_c_float, 0.0_c_float], [2, 4]))
    call painted%build()
    call bake_probes(painted, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    expected = SUN_COLOR * sun(2)
    call check("Boden mit Bild: nach -x die linke Farbe", all(abs(light(:, 2, 1) - 0.5_c_float * first_texel * expected) < 0.03_c_float * expected))
    call check("nach +x die rechte", all(abs(light(:, 1, 1) - 0.5_c_float * second_texel * expected) < 0.03_c_float * expected))
    call check("von unten das Mittel beider", &
               all(abs(light(:, 4, 1) - 0.5_c_float * (first_texel + second_texel) * expected) < 0.03_c_float * expected))
    world%surfaces(1)%color = GROUND
    world%surfaces(1)%image = 0

    ! Eine ausgestanzte Platte über dem Boden: Wo ihr Bild nicht deckt, gehen Strahlen und Schatten hindurch.
    call add_quad(holed, [-2000.0_c_float, 0.0_c_float, -2000.0_c_float], [0.0_c_float, 0.0_c_float, 4000.0_c_float], &
                  [4000.0_c_float, 0.0_c_float, 0.0_c_float], 1)
    call add_quad(holed, [-2000.0_c_float, 50.0_c_float, -2000.0_c_float], [4000.0_c_float, 0.0_c_float, 0.0_c_float], &
                  [0.0_c_float, 0.0_c_float, 4000.0_c_float], 2)
    call holed%build()
    world%surfaces(2)%image = 2
    world%surfaces(2)%cutoff = 0.5_c_float
    world%cutouts = .true.
    expected = GROUND * SUN_COLOR * sun(2)
    call bake_probes(holed, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    call check("eine Platte, die nirgends deckt, lässt die Sonne durch", all(abs(light(:, 4, 1) - expected) < 0.02_c_float * expected))
    call check("und den Blick zum Himmel frei", all(light(:, 3, 1) == 0.0_c_float) .and. .not. buried(1))
    world%surfaces(2)%image = 3
    call bake_probes(holed, world, [0.0_c_float, 1.0_c_float, 0.0_c_float], SPACING, [1, 1, 1], [1], PATHS, light(:, :, :1), buried(:1))
    call check("dieselbe Platte mit deckendem Bild wirft Schatten", all(light(:, :, 1) == 0.0_c_float))
    world%surfaces(2)%image = 0
    world%surfaces(2)%cutoff = 0.0_c_float
    world%cutouts = .false.

    ! Steckende Messpunkte übernehmen in Runden den Mittelwert ihrer freien Nachbarn.
    grid = 9.0_c_float
    grid(:, :, 1, 1, 1) = 2.0_c_float
    grid(:, :, 3, 1, 1) = 4.0_c_float
    stuck(:, 1, 1) = [.false., .true., .false., .true.]
    call fill_buried(grid, stuck)
    call check("ein steckender Messpunkt bekommt den Mittelwert seiner freien Nachbarn", &
               all(abs(grid(:, :, 2, 1, 1) - 3.0_c_float) < 1.0e-6_c_float) .and. all(abs(grid(:, :, 4, 1, 1) - 4.0_c_float) < 1.0e-6_c_float))
    grid = 9.0_c_float
    grid(:, :, 1, 1, 1) = 2.0_c_float
    stuck(:, 1, 1) = [.false., .true., .true., .true.]
    call fill_buried(grid, stuck)
    call check("eine Reihe steckender füllt sich von außen nach innen", all(abs(grid - 2.0_c_float) < 1.0e-6_c_float))
    stuck = .true.
    call fill_buried(grid, stuck)
    call check("stecken alle, bleibt es dunkel", all(grid == 0.0_c_float))

    if (failures > 0) then
        print '(a, i0, a)', "light_bake_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "light_bake_check: alle Prüfungen bestanden"

contains

    ! Ein Parallelogramm ab corner mit den Kanten first und second; die Vorderseite zeigt entlang first x second.
    subroutine add_quad(scene, corner, first, second, tag, uvs)
        type(traced_scene), intent(inout) :: scene
        real(c_float), intent(in) :: corner(3), first(3), second(3)
        integer, intent(in) :: tag
        real(c_float), intent(in), optional :: uvs(2, 4)

        real(c_float) :: corners(3, 4)

        corners(:, 1) = corner
        corners(:, 2) = corner + first
        corners(:, 3) = corner + first + second
        corners(:, 4) = corner + second
        if (present(uvs)) then
            call scene%add(corners, int([0, 1, 2, 0, 2, 3], c_int32_t), IDENTITY, tag, uvs)
        else
            call scene%add(corners, int([0, 1, 2, 0, 2, 3], c_int32_t), IDENTITY, tag)
        end if
    end subroutine add_quad

    ! Das Licht einer Lampe der Farbe 1 in der Höhe LAMP_HEIGHT, das ein weißer Boden einer nach unten schauenden
    ! Fläche einen Meter über dem Fußpunkt zuwirft: Summe über Ringe im Abstand r, mit der Abnahme der Engine (siehe
    ! lamp_light in light_bake.f90) und, mit outer über 0, dem Kegel eines Strahlers nach unten. flags sind ihre
    ! Kennzeichen (Bit 1 Einfallswinkel aus, Bit 2 Abfallkurve smooth; ohne Angabe 0).
    function lamp_floor(inner, outer, flags) result(arriving)
        real(c_float), intent(in) :: inner, outer
        integer, intent(in), optional :: flags
        real(c_float) :: arriving

        real(real64), parameter :: WIDTH = 1.0e-4_real64
        real(real64) :: r, squared, window, lit, inside, total, q
        integer :: ring, bits

        bits = 0
        if (present(flags)) bits = flags
        total = 0.0_real64
        do ring = 1, nint(real(LAMP_RANGE, real64) / WIDTH)
            r = (real(ring, real64) - 0.5_real64) * WIDTH
            squared = r * r + real(LAMP_HEIGHT, real64)**2
            if (squared >= real(LAMP_RANGE, real64)**2) exit
            if (iand(bits, 2) /= 0) then
                q = squared / real(LAMP_RANGE, real64)**2
                lit = 1.0_real64 - q * (3.0_real64 - 2.0_real64 * sqrt(q))
            else
                window = 1.0_real64 - (squared / real(LAMP_RANGE, real64)**2)**2
                lit = window * window / (1.0_real64 + squared)
            end if
            if (iand(bits, 1) == 0) lit = lit * real(LAMP_HEIGHT, real64) / sqrt(squared)
            if (outer > 0.0_c_float) then
                inside = min(max((real(LAMP_HEIGHT, real64) / sqrt(squared) - real(outer, real64)) / real(inner - outer, real64), &
                                 0.0_real64), 1.0_real64)
                lit = lit * inside * inside
            end if
            total = total + lit * 2.0_real64 * r / (r * r + 1.0_real64)**2 * WIDTH
        end do
        arriving = real(total, c_float)
    end function lamp_floor

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program light_bake_check
