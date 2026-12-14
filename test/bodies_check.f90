! Area: physics
! Modultest für bodies: Fallen und Liegenbleiben, Rückprall, Stoß zwischen Körpern, Schieben, Reibung, Stapel,
! unbewegliche Körper, gemeldete Berührungen, Strahlabfragen und Schlaf; dazu Kapseln, Dreiecksnetze und Spielfiguren auf
! Schrägen, Stufen und Leitern; Untergründe; der Bodenstand (footing), mit dem ein Lauf nach dem Zurücksetzen von Ort
! und Tempo bitgleich weitergeht; das Wecken geladener Schläfer und ein im selben Schritt neu besetzter Platz.
program bodies_check
    use, intrinsic :: iso_c_binding, only: c_float, c_int32_t
    use, intrinsic :: iso_fortran_env, only: int64
    use :: bodies
    implicit none

    integer, parameter :: N = 6
    real(c_float), parameter :: DT = 1.0_c_float / 60.0_c_float
    type(body_world) :: world
    type(ray_hit) :: hit
    real(c_float) :: px(N), py(N), pz(N), scale(N), highest
    logical :: alive(N), was_grounded, stayed_grounded
    integer :: failures, i
    ! Netz für die Geländeprüfungen, aus Vierecken zusammengesetzt.
    real(c_float) :: corners(3, 64), expected
    integer(c_int32_t) :: indices(96)
    integer :: corner_count, index_count
    real(c_float), parameter :: RAMP_TOP = 2.3094_c_float, WIDE = 3.0_c_float
    ! Bodenstand: so viele Schritte nach dem Speichern werden verglichen, so viele Zahlen je Schritt.
    integer, parameter :: SPAN = 120, TRACED = 10
    real(c_float) :: trace(TRACED, SPAN)
    integer :: course, save_at, differing, compared, lost, saves
    ! Plätze der Figur und des zweiten Körpers in der laufenden Lage des Bodenstands (stage setzt sie).
    integer :: actor, other
    ! Ort der Figur nach der Fahrt auf der Plattform, mit dem kleineren und mit dem größeren Platz.
    real(c_float) :: ridden(3, 2)
    character(len=32) :: course_name
    real(c_float), parameter :: IDENTITY(4, 4) = reshape([1.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 1.0_c_float, 0.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 0.0_c_float, 1.0_c_float, 0.0_c_float, &
                                                           0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float], [4, 4])

    failures = 0

    ! Platz 1 ist in allen Szenen der Boden: ein Quader von 20 mal 1 mal 20 mit der Oberseite bei y = 0.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    py(2) = 3.0_c_float
    call run(20)
    call check("Kugel fällt", py(2) < 2.6_c_float .and. world%velocity_y(2) < -3.0_c_float .and. .not. world%grounded(2))
    call run(120)
    call check("Kugel bleibt auf dem Boden liegen", abs(py(2) - 0.5_c_float) < 0.01_c_float .and. world%grounded(2))
    call check("und ruht", abs(world%velocity_y(2)) < 0.2_c_float)
    call check("Berührung mit dem Boden wird gemeldet, einmal", world%pair_count == 1 .and. world%pair_first(1) == 0 &
               .and. world%pair_second(1) == 1)
    call check("der Boden bewegt sich nicht", py(1) == -0.5_c_float)

    ! Rückprall: Mit bounce 0,8 springt die Kugel wieder hoch, aber nicht so hoch, wie sie fiel.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    world%bounce(2) = 0.8_c_float
    py(2) = 3.0_c_float
    highest = 0.0_c_float
    was_grounded = .false.
    do i = 1, 120
        call world%step(px, py, pz, scale, alive, DT)
        was_grounded = was_grounded .or. world%grounded(2)
        if (was_grounded) highest = max(highest, py(2))
    end do
    call check("Rückprall: springt hoch, aber verliert Höhe", highest > 1.5_c_float .and. highest < 2.7_c_float)

    ! Skalierung der Entity vergrößert den Körper.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    scale(2) = 2.0_c_float
    py(2) = 3.0_c_float
    call run(150)
    call check("Skalierung der Entity gilt auch für den Körper", abs(py(2) - 1.0_c_float) < 0.01_c_float)

    ! Zwei gleich schwere Kugeln stoßen ohne Schwerkraft frontal und voll elastisch zusammen: Sie tauschen ihre Bewegung.
    call scene()
    world%gravity = 0.0_c_float
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    px(2:3) = [-2.0_c_float, 2.0_c_float]
    py(2:3) = 5.0_c_float
    world%velocity_x(2:3) = [2.0_c_float, 0.0_c_float]
    world%bounce(2:3) = 1.0_c_float
    call run(120)
    call check("elastischer Stoß: Die Bewegung geht auf die zweite Kugel über", abs(world%velocity_x(2)) < 0.05_c_float &
               .and. abs(world%velocity_x(3) - 2.0_c_float) < 0.05_c_float)
    call check("die Kugeln stecken nicht ineinander", px(3) - px(2) >= 0.99_c_float)

    ! Eine schwere Kugel schiebt eine leichte weiter, als sie selbst gebremst wird.
    call scene()
    world%gravity = 0.0_c_float
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    px(2:3) = [-2.0_c_float, 2.0_c_float]
    py(2:3) = 5.0_c_float
    world%velocity_x(2) = 2.0_c_float
    world%inverse_mass(2) = 0.1_c_float
    call run(120)
    call check("schwer gegen leicht: beide laufen gemeinsam weiter, kaum gebremst", &
               abs(world%velocity_x(2) - world%velocity_x(3)) < 0.05_c_float .and. world%velocity_x(2) > 1.7_c_float)

    ! Ein Körper ohne Masse folgt nur seiner Geschwindigkeit: Er fällt nicht, schiebt andere und wird nicht gebremst.
    call scene()
    call world%set_body(2, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    world%inverse_mass(2) = 0.0_c_float
    world%velocity_x(2) = 1.0_c_float
    px(2:3) = [-3.0_c_float, 0.0_c_float]
    py(2:3) = [2.0_c_float, 2.0_c_float]
    world%gravity_scale(3) = 0.0_c_float
    call run(180)
    call check("Körper ohne Masse fällt nicht und wird nicht gebremst", py(2) == 2.0_c_float .and. &
               abs(px(2)) < 0.01_c_float .and. world%velocity_x(2) == 1.0_c_float)
    call check("und schiebt die Kugel vor sich her", px(3) - px(2) >= 0.99_c_float .and. world%velocity_x(3) >= 0.99_c_float)

    ! Reibung: Eine Kiste rutscht über den Boden und kommt zum Stehen; ohne Reibung rutscht sie weiter.
    call scene()
    call world%set_body(2, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    py(2:3) = 0.5_c_float
    pz(2:3) = [-3.0_c_float, 3.0_c_float]
    world%velocity_x(2:3) = 3.0_c_float
    world%friction(3) = 0.0_c_float
    call run(180)
    call check("Reibung bringt die Kiste zum Stehen", abs(world%velocity_x(2)) < 0.01_c_float .and. px(2) > 0.3_c_float &
               .and. px(2) < 2.5_c_float)
    call check("ohne Reibung rutscht sie weiter", abs(world%velocity_x(3) - 3.0_c_float) < 0.01_c_float)
    call check("die Kiste liegt auf dem Boden", abs(py(2) - 0.5_c_float) < 0.01_c_float .and. world%grounded(2))

    ! Rollen: Eine Kugel mit Radius 0,5 gleitet eine Sekunde mit Tempo 1 nach +x; ihr Bild dreht sich dabei um die
    ! Achse -z um Strecke durch Radius, also 2 im Bogenmaß. Ohne Rollen bleibt die Drehung, wie sie war.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    py(2:3) = 0.5_c_float
    pz(2:3) = [-3.0_c_float, 3.0_c_float]
    world%friction(2:3) = 0.0_c_float
    world%velocity_x(2:3) = 1.0_c_float
    world%rolls(2) = .true.
    call run(60)
    call check("rollende Kugel dreht sich passend zur Strecke", close_to(world%spin(1:2, 2), [0.0, 0.0]) .and. &
               abs(world%spin(3, 2) + sin(1.0_c_float)) < 0.03_c_float .and. abs(world%spin(4, 2) - cos(1.0_c_float)) < 0.03_c_float)
    call check("ohne Rollen keine Drehung", close_to(world%spin(:, 3), [0.0, 0.0, 0.0, 1.0]))
    call check("Rollen ändert die Bewegung nicht", abs(px(2) - px(3)) < 1.0e-5_c_float)

    ! Stapel aus drei Kisten bleibt stehen.
    call scene()
    do i = 2, 4
        call world%set_body(i, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        py(i) = 0.5_c_float + 1.02_c_float * real(i - 2, c_float)
    end do
    call run(240)
    call check("Stapel aus drei Kisten steht", abs(py(2) - 0.5_c_float) < 0.02_c_float .and. &
               abs(py(3) - 1.5_c_float) < 0.03_c_float .and. abs(py(4) - 2.5_c_float) < 0.04_c_float .and. &
               all(abs(px(2:4)) < 0.01_c_float))
    call check("jede Kiste steht auf etwas", all(world%grounded(2:4)))
    call check("drei Berührungen im Stapel", world%pair_count == 3)

    ! Kugel rollt gegen eine Wand (unbeweglicher Quader) und kommt nicht hindurch; auf eine Kante gesetzt, rutscht
    ! sie zur Seite hinaus statt hindurch.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.4_c_float, 0.4_c_float, 0.4_c_float], .true.)
    call world%set_body(3, SHAPE_BOX, [0.25_c_float, 2.0_c_float, 5.0_c_float], .false.)
    px(2:3) = [0.0_c_float, 3.0_c_float]
    py(2:3) = [0.4_c_float, 2.0_c_float]
    world%friction(2) = 0.0_c_float
    world%velocity_x(2) = 6.0_c_float
    call run(120)
    call check("Wand hält die Kugel auf", px(2) <= 2.36_c_float .and. px(2) > 2.2_c_float .and. &
               abs(world%velocity_x(2)) < 0.01_c_float)
    px(2) = 2.9_c_float
    call run(5)
    call check("Kugel mitten in der Wand kommt auf dem kürzesten Weg hinaus", px(2) <= 2.36_c_float)

    ! Auch bei langen Frames fällt nichts durch eine dünne Platte.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.2_c_float, 0.2_c_float, 0.2_c_float], .true.)
    call world%set_body(3, SHAPE_BOX, [2.0_c_float, 0.05_c_float, 2.0_c_float], .false.)
    py(2:3) = [8.0_c_float, 3.0_c_float]
    do i = 1, 80
        call world%step(px, py, pz, scale, alive, 1.0_c_float / 20.0_c_float)
    end do
    call check("dünne Platte hält auch bei 20 Bildern pro Sekunde", abs(py(2) - 3.25_c_float) < 0.02_c_float)

    ! Entfernte Körper und tote Entities nehmen nicht mehr teil.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    py(2:3) = 2.0_c_float
    px(3) = 3.0_c_float
    call world%clear(2)
    alive(3) = .false.
    call run(30)
    call check("entfernter Körper und tote Entity bleiben stehen", py(2) == 2.0_c_float .and. py(3) == 2.0_c_float &
               .and. world%pair_count == 0)

    ! Strahlen: Boden (Platz 1), eine Kugel und ein Quader.
    call scene()
    call world%set_body(2, SHAPE_SPHERE, [1.0_c_float, 1.0_c_float, 1.0_c_float], .false.)
    call world%set_body(3, SHAPE_BOX, [1.0_c_float, 2.0_c_float, 0.5_c_float], .true.)
    px(2:3) = [5.0_c_float, -5.0_c_float]
    py(2:3) = [3.0_c_float, 2.0_c_float]
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [2.0_c_float, 0.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl trifft die Kugel", hit%entity == 1 .and. abs(hit%distance - 4.0_c_float) < 1.0e-4_c_float)
    call check("Trefferpunkt und Normale an der Kugel", close_to(hit%point, [4.0, 3.0, 0.0]) .and. &
               close_to(hit%normal, [-1.0, 0.0, 0.0]))
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [-1.0_c_float, 0.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl trifft den Quader an der Seite", hit%entity == 2 .and. abs(hit%distance - 4.0_c_float) < 1.0e-4_c_float &
               .and. close_to(hit%normal, [1.0, 0.0, 0.0]))
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl nach unten trifft den Boden von oben", hit%entity == 0 .and. abs(hit%distance - 3.0_c_float) < 1.0e-4_c_float &
               .and. close_to(hit%normal, [0.0, 1.0, 0.0]))
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                        3.5_c_float, 0)
    call check("zu kurzer Strahl trifft nichts", hit%entity == -1)
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                        50.0_c_float, 2)
    call check("übersprungener Körper wird nicht getroffen", hit%entity == -1)
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl ins Leere trifft nichts", hit%entity == -1)
    hit = world%raycast(px, py, pz, scale, alive, [5.0_c_float, 3.0_c_float, 0.0_c_float], [-1.0_c_float, 0.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl aus dem Inneren eines Körpers trifft erst den nächsten", hit%entity == 2)
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 3.0_c_float, 0.0_c_float], [1.0_c_float, 0.1_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("schräger Treffer: Normale zeigt vom Mittelpunkt weg, Länge 1", hit%entity == 1 .and. hit%normal(2) > 0.1_c_float &
               .and. abs(norm2(hit%normal) - 1.0_c_float) < 1.0e-4_c_float)

    ! Kapsel: steht aufrecht auf dem Boden, stößt mit Kugel und Quader zusammen, Strahlen treffen Mantel und Kuppe.
    call scene()
    call world%set_body(2, SHAPE_CAPSULE, [0.3_c_float, 0.6_c_float, 0.3_c_float], .true.)
    py(2) = 2.0_c_float
    call run(60)
    call check("Kapsel steht auf dem Boden", abs(py(2) - 0.9_c_float) < 0.01_c_float .and. world%grounded(2))
    call world%set_body(3, SHAPE_SPHERE, [0.25_c_float, 0.25_c_float, 0.25_c_float], .true.)
    px(3) = 0.05_c_float
    py(3) = 3.0_c_float
    call run(90)
    call check("Kugel bleibt auf der Kuppe der Kapsel liegen", abs(py(3) - 2.05_c_float) < 0.02_c_float .and. world%grounded(3))
    call world%set_body(3, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .false.)
    px(2:3) = [0.0_c_float, 2.0_c_float]
    py(2:3) = [0.9_c_float, 0.5_c_float]
    do i = 1, 90
        world%velocity_x(2) = 2.0_c_float
        call run(1)
    end do
    call check("Kapsel bleibt an einem Quader hängen", abs(px(2) - 1.2_c_float) < 0.03_c_float)
    px(2) = 0.0_c_float
    hit = world%raycast(px, py, pz, scale, alive, [-5.0_c_float, 0.9_c_float, 0.0_c_float], [1.0_c_float, 0.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl trifft den Mantel der Kapsel", hit%entity == 1 .and. abs(hit%distance - 4.7_c_float) < 1.0e-3_c_float &
               .and. close_to(hit%normal, [-1.0, 0.0, 0.0]))
    hit = world%raycast(px, py, pz, scale, alive, [0.0_c_float, 5.0_c_float, 0.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl trifft die Kuppe der Kapsel", hit%entity == 1 .and. abs(hit%distance - 3.2_c_float) < 0.01_c_float &
               .and. close_to(hit%normal, [0.0, 1.0, 0.0]))

    ! Ein unbeweglicher Quader, um 45 Grad um die Hochachse gedreht: ein Balken von 4 Länge in 2 Höhe, der nun von
    ! (-x, +z) nach (+x, -z) zeigt.
    call scene()
    call world%set_body(3, SHAPE_BOX, [2.0_c_float, 0.2_c_float, 0.3_c_float], .false.)
    px(3) = 0.0_c_float
    py(3) = 2.0_c_float
    pz(3) = 0.0_c_float
    world%yaw(3) = atan(1.0_c_float)
    hit = world%raycast(px, py, pz, scale, alive, [1.0_c_float, 5.0_c_float, -1.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl trifft den gedrehten Balken, wo er nun liegt", hit%entity == 2 &
               .and. abs(hit%distance - 2.8_c_float) < 1.0e-3_c_float .and. close_to(hit%normal, [0.0, 1.0, 0.0]))
    hit = world%raycast(px, py, pz, scale, alive, [1.0_c_float, 5.0_c_float, 1.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("und verfehlt ihn, wo er ungedreht läge", hit%entity /= 2)
    hit = world%raycast(px, py, pz, scale, alive, [-3.0_c_float, 2.0_c_float, -3.0_c_float], [1.0_c_float, 0.0_c_float, 1.0_c_float], &
                        50.0_c_float, 0)
    call check("von der Seite trifft der Strahl seine schräge Flanke mit schräger Normale", hit%entity == 2 &
               .and. abs(hit%distance - (3.0_c_float * sqrt(2.0_c_float) - 0.3_c_float)) < 1.0e-3_c_float &
               .and. close_to(hit%normal, [-sqrt(0.5), 0.0, -sqrt(0.5)]))
    call world%set_body(2, SHAPE_SPHERE, [0.25_c_float, 0.25_c_float, 0.25_c_float], .true.)
    px(2) = 1.0_c_float
    py(2) = 3.5_c_float
    pz(2) = -1.0_c_float
    call run(90)
    call check("eine Kugel bleibt auf dem gedrehten Balken liegen", abs(py(2) - 2.45_c_float) < 0.02_c_float .and. world%grounded(2))
    px(2) = 1.0_c_float
    py(2) = 3.5_c_float
    pz(2) = 1.0_c_float
    world%velocity_y(2) = 0.0_c_float
    call run(120)
    call check("und fällt an ihm vorbei, wo er ungedreht läge", py(2) < 1.0_c_float)
    world%yaw(3) = 0.0_c_float

    ! Netz als Boden: ebene Fläche, Schräge mit 30 Grad, Plateau. Darauf Kugel, Kiste und Spielfigur.
    call slope_course(RAMP_TOP)
    call world%set_body(2, SHAPE_SPHERE, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    call world%set_body(3, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    px(2:3) = [-3.0_c_float, -5.0_c_float]
    py(2:3) = 2.0_c_float
    call run(90)
    call check("Kugel liegt auf dem Netz", abs(py(2) - 0.5_c_float) < 0.01_c_float .and. world%grounded(2))
    call check("Kiste liegt auf dem Netz", abs(py(3) - 0.5_c_float) < 0.02_c_float .and. world%grounded(3))
    call check("Berührungen mit dem Netz werden je Körper einmal gemeldet", world%pair_count == 2)
    ! Die Kiste liegt quer über mehreren Dreiecken des Netzes: Deren Kanten dürfen sie weder anheben noch
    ! verschieben, auch nicht über viele Runden von Einschlafen und Nachsehen.
    px(3) = -3.3_c_float
    pz(3) = 0.2_c_float
    call run(120)
    highest = px(3)
    expected = pz(3)
    call run(600)
    call check("eine Kiste auf dem Netz bleibt liegen, wo sie liegt", abs(py(3) - 0.5_c_float) < 0.01_c_float &
               .and. abs(px(3) - highest) < 1.0e-4_c_float .and. abs(pz(3) - expected) < 1.0e-4_c_float)
    px(3) = -5.0_c_float
    pz(3) = 0.0_c_float
    call run(60)
    px(2) = 2.0_c_float
    py(2) = 3.0_c_float
    world%friction(2) = 0.0_c_float
    call run(120)
    call check("glatte Kugel gleitet die Schräge hinab", px(2) < 0.0_c_float .and. py(2) < 0.6_c_float)
    hit = world%raycast(px, py, pz, scale, alive, [2.0_c_float, 5.0_c_float, 0.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        50.0_c_float, 0)
    call check("Strahl trifft die Schräge des Netzes", hit%entity == 0 .and. abs(hit%point(2) - 0.5_c_float * RAMP_TOP) < 1.0e-3_c_float &
               .and. abs(hit%normal(2) - cos(0.5236_c_float)) < 1.0e-3_c_float)

    call slope_course(RAMP_TOP)
    call figure(0.35_c_float)
    px(2) = -2.0_c_float
    py(2) = 1.5_c_float
    call run(60)
    call check("Figur steht auf dem Netz", abs(py(2) - 0.9_c_float) < 0.01_c_float .and. world%grounded(2))
    call walk(60, 3.0_c_float)
    expected = px(2) * RAMP_TOP / 4.0_c_float + 0.3_c_float / cos(0.5236_c_float) + 0.6_c_float
    call check("Figur geht die Schräge hinauf", px(2) > 0.9_c_float .and. abs(py(2) - expected) < 0.03_c_float &
               .and. stayed_grounded)
    highest = px(2)
    call run(60)
    call check("und bleibt auf ihr stehen, ohne zu rutschen", abs(px(2) - highest) < 1.0e-4_c_float &
               .and. abs(py(2) - expected) < 0.03_c_float .and. world%grounded(2))
    call walk(100, 3.0_c_float)
    call check("oben geht es eben weiter", px(2) > 5.0_c_float .and. abs(py(2) - RAMP_TOP - 0.9_c_float) < 0.02_c_float)
    call walk(140, -3.0_c_float)
    call check("hinab bleibt die Figur am Boden", stayed_grounded .and. px(2) < -0.5_c_float &
               .and. abs(py(2) - 0.9_c_float) < 0.02_c_float)
    world%velocity_y(2) = 5.0_c_float
    call run(10)
    call check("Springen löst sie vom Boden", py(2) > 1.3_c_float .and. .not. world%grounded(2))

    ! Dieselbe Strecke mit 60 Grad: zu steil, die Figur kommt nicht hinauf.
    call slope_course(4.0_c_float * tan(1.0472_c_float))
    call figure(0.35_c_float)
    px(2) = -1.0_c_float
    py(2) = 0.9_c_float
    call walk(120, 3.0_c_float)
    call check("steile Schräge hält die Figur auf", px(2) < 0.3_c_float .and. py(2) < 1.2_c_float)
    px(2) = 2.0_c_float
    py(2) = 2.0_c_float * tan(1.0472_c_float) + 1.6_c_float
    call run(120)
    call check("auf steiler Schräge rutscht sie hinab", px(2) < 0.2_c_float .and. py(2) < 1.2_c_float)

    ! Treppe: zwei Stufen von 0,3, dahinter eine Wand von einem Meter.
    call stairs_course()
    call figure(0.35_c_float)
    px(2) = -2.0_c_float
    py(2) = 0.9_c_float
    call walk(120, 2.0_c_float)
    call check("Figur steigt zwei Stufen", abs(py(2) - 1.5_c_float) < 0.02_c_float .and. world%grounded(2))
    call check("und bleibt vor der Wand stehen", abs(px(2) - 1.7_c_float) < 0.03_c_float)
    call walk(120, -2.0_c_float)
    call check("die Treppe hinab bleibt sie am Boden", stayed_grounded .and. px(2) < -0.5_c_float &
               .and. abs(py(2) - 0.9_c_float) < 0.02_c_float)
    call figure(0.0_c_float)
    px(2) = -2.0_c_float
    py(2) = 0.9_c_float
    call walk(120, 2.0_c_float)
    call check("ohne Stufenhöhe hält schon die erste Stufe auf", px(2) < -0.25_c_float .and. abs(py(2) - 0.9_c_float) < 0.02_c_float)
    ! Eine Kiste als Stufe: Auch auf einfache Körper steigt die Figur.
    call scene()
    call figure(0.35_c_float)
    call world%set_body(3, SHAPE_BOX, [1.0_c_float, 0.15_c_float, 1.0_c_float], .false.)
    px(2:3) = [-2.0_c_float, 0.0_c_float]
    py(2:3) = [0.9_c_float, 0.15_c_float]
    call walk(45, 2.0_c_float)
    call check("Figur steigt auf einen flachen Quader", abs(py(2) - 1.2_c_float) < 0.02_c_float .and. px(2) > -0.8_c_float)

    ! Leiter: vor der Wand eines Hauses (Platz 3, Oberseite bei y = 3, Vorderseite bei z = -0,5) ein Bereich, in dem
    ! für die Figur die Schwerkraft ruht. Die Steuerung (hier climb) bewegt sie hinauf und hinab.
    call ladder_scene()
    py(2) = 1.5_c_float
    call run(30)
    call check("auf der Leiter ruht die Schwerkraft", abs(py(2) - 1.5_c_float) < 0.01_c_float .and. world%climbing(2))
    call climb(40, 2.0_c_float, 0.0_c_float, 0.0_c_float)
    call check("die Figur steigt die Leiter hinauf", abs(py(2) - (1.5_c_float + 40.0_c_float * 2.0_c_float * DT)) < 0.03_c_float)
    call climb(120, 2.0_c_float, 0.0_c_float, -1.5_c_float)
    call check("oben steigt sie aufs Dach aus, ohne Sprung", abs(py(2) - 3.9_c_float) < 0.02_c_float .and. pz(2) < -0.9_c_float &
               .and. world%grounded(2) .and. .not. world%climbing(2) .and. highest < 4.05_c_float)
    ! Zurück über die Kante: Auf der Leiter geht es hinab, unten weiter vom Haus weg.
    stayed_grounded = .false.
    do i = 1, 260
        if (world%climbing(2) .and. .not. world%grounded(2)) then
            world%velocity_y(2) = -2.0_c_float
            world%velocity_z(2) = 0.0_c_float
        else
            world%velocity_y(2) = min(world%velocity_y(2), 0.0_c_float)
            world%velocity_z(2) = 1.5_c_float
        end if
        call world%step(px, py, pz, scale, alive, DT)
        if (world%climbing(2) .and. py(2) < 2.5_c_float) stayed_grounded = .true.
    end do
    call check("von oben über die Kante hinab, ohne zu fallen und ohne hängen zu bleiben", stayed_grounded &
               .and. abs(py(2) - 0.9_c_float) < 0.02_c_float .and. pz(2) > 0.5_c_float .and. world%grounded(2))
    ! Seitlich hinaus: Dort gilt die Schwerkraft wieder.
    call ladder_scene()
    py(2) = 2.0_c_float
    call climb(20, 0.0_c_float, 3.0_c_float, 0.0_c_float)
    call run(60)
    call check("seitlich losgelassen fällt sie zu Boden", .not. world%climbing(2) .and. px(2) > 0.8_c_float &
               .and. abs(py(2) - 0.9_c_float) < 0.02_c_float .and. world%grounded(2))
    ! Nur Spielfiguren klettern: Eine Kugel fällt durch den Bereich.
    call ladder_scene()
    call world%set_body(4, SHAPE_SPHERE, [0.2_c_float, 0.2_c_float, 0.2_c_float], .true.)
    px(4) = -0.3_c_float
    py(4) = 2.0_c_float
    pz(4) = 0.0_c_float
    call run(60)
    call check("eine Kugel fällt durch die Leiter", abs(py(4) - 0.2_c_float) < 0.02_c_float .and. .not. world%climbing(4))
    call world%remove_ladder(1)
    py(2) = 2.0_c_float
    call run(60)
    call check("ohne Leiter fällt auch die Figur", abs(py(2) - 0.9_c_float) < 0.02_c_float)

    ! Untergründe: eine Nummer je Körper (Vorgabe 0), Strahltreffer und der Boden unter einem Körper nennen sie.
    call scene()
    call check("ohne Angabe ist der Untergrund 0", world%surface(1) == 0)
    world%surface(1) = 3
    call world%set_body(3, SHAPE_BOX, [1.0_c_float, 0.15_c_float, 1.0_c_float], .false.)
    world%surface(3) = 5
    px(3) = 4.0_c_float
    py(3) = 0.15_c_float
    call world%set_body(4, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true.)
    px(4) = 4.0_c_float
    py(4) = 1.5_c_float
    pz(4) = -0.7_c_float
    call figure(0.35_c_float)
    px(2) = -2.0_c_float
    py(2) = 1.2_c_float
    call run(60)
    call check("die Figur steht auf dem Boden mit Untergrund 3", world%grounded(2) .and. world%ground_surface(2) == 3)
    call check("die Kugel liegt auf der Platte mit Untergrund 5", world%grounded(4) .and. world%ground_surface(4) == 5)
    hit = world%raycast(px, py, pz, scale, alive, [4.5_c_float, 5.0_c_float, 0.5_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        20.0_c_float, 0)
    call check("ein Strahl auf die Platte nennt ihren Untergrund", hit%entity == 2 .and. hit%surface == 5)
    hit = world%raycast(px, py, pz, scale, alive, [-5.0_c_float, 5.0_c_float, 0.0_c_float], [0.0_c_float, -1.0_c_float, 0.0_c_float], &
                        20.0_c_float, 0)
    call check("einer auf den Boden den des Bodens", hit%entity == 0 .and. hit%surface == 3)
    call walk(120, 3.0_c_float)
    call check("geht die Figur auf die Platte, ändert sich der Untergrund unter ihr", px(2) > 3.0_c_float &
               .and. world%grounded(2) .and. world%ground_surface(2) == 5)
    call world%clear(3)
    call check("ein geleerter Platz hat wieder Untergrund 0", world%surface(3) == 0)

    ! Schlaf: Was ruhig liegt, wird nach einer halben Sekunde nicht mehr gerechnet, meldet seine Berührung aber
    ! weiter und wacht auf, wenn etwas es anstößt, das Skript es bewegt oder versetzt oder seine Unterlage fehlt.
    call scene()
    call world%set_body(2, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
    py(2) = 0.6_c_float
    call run(20)
    call check("kurz nach dem Aufsetzen ist die Kiste noch wach", .not. world%asleep(2))
    call run(60)
    call check("eine ruhende Kiste schläft ein", world%asleep(2) .and. world%active_count == 0)
    call check("sie meldet ihre Berührung mit dem Boden weiter", world%pair_count == 1 .and. world%pair_first(1) == 0 &
               .and. world%pair_second(1) == 1 .and. world%grounded(2))
    highest = py(2)
    call run(200)
    call check("im Schlaf rührt sie sich nicht, auch nicht beim Nachsehen", py(2) == highest .and. world%asleep(2))
    world%velocity_y(2) = 4.0_c_float
    call run(5)
    call check("eine Geschwindigkeit vom Skript weckt sie", .not. world%asleep(2) .and. py(2) > highest + 0.1_c_float)
    call run(120)
    call check("danach schläft sie wieder", world%asleep(2) .and. abs(py(2) - highest) < 0.01_c_float)
    py(2) = 3.0_c_float
    call run(10)
    call check("versetzt wacht sie auf und fällt", .not. world%asleep(2) .and. py(2) < 3.0_c_float)
    call run(150)
    call world%set_body(3, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true.)
    px(3) = -3.0_c_float
    py(3) = 0.3_c_float
    world%friction(3) = 0.0_c_float
    highest = px(2)
    do i = 1, 90
        world%velocity_x(3) = 3.0_c_float
        call run(1)
    end do
    call check("eine anrollende Kugel weckt die Kiste und schiebt sie", px(2) > highest + 0.5_c_float)
    ! Eine Kiste auf einer Plattform; die Plattform verschwindet.
    call scene()
    call world%set_body(2, SHAPE_BOX, [1.0_c_float, 0.25_c_float, 1.0_c_float], .false.)
    call world%set_body(3, SHAPE_BOX, [0.4_c_float, 0.4_c_float, 0.4_c_float], .true.)
    py(2:3) = [2.0_c_float, 2.7_c_float]
    call run(90)
    call check("Kiste schläft auf der Plattform", world%asleep(3) .and. abs(py(3) - 2.65_c_float) < 0.01_c_float)
    call world%clear(2)
    call run(150)
    call check("fehlt die Unterlage, fällt sie spätestens beim Nachsehen", abs(py(3) - 0.4_c_float) < 0.02_c_float)
    ! Dasselbe außerhalb des aktiven Bereichs (Kacheln, die stehen, aber ruhen): Die Kiste ist festgehalten.
    call scene()
    call world%set_body(2, SHAPE_BOX, [1.0_c_float, 0.25_c_float, 1.0_c_float], .false.)
    call world%set_body(3, SHAPE_BOX, [0.4_c_float, 0.4_c_float, 0.4_c_float], .true.)
    py(2:3) = [2.0_c_float, 2.65_c_float]
    call world%set_active_area([0.5_c_float, -10.0_c_float], [10.0_c_float, 10.0_c_float])
    call run(2)
    call check("außerhalb des aktiven Bereichs ist eine Kiste festgehalten", world%held(3) .and. .not. world%held(1))
    call world%clear(2)
    call run(150)
    call check("festgehalten bleibt sie liegen, auch wenn ihre Unterlage geht", py(3) == 2.65_c_float)
    world%velocity_x(3) = 2.0_c_float
    call run(30)
    call check("und rührt sich nicht, behält aber ihre Geschwindigkeit", px(3) == 0.0_c_float &
               .and. world%velocity_x(3) == 2.0_c_float)
    world%velocity_x(3) = 0.0_c_float
    call world%set_body(4, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true.)
    px(4) = 3.0_c_float
    py(4) = 2.65_c_float
    world%gravity_scale(4) = 0.0_c_float
    do i = 1, 90
        if (i <= 30) world%velocity_x(4) = -3.0_c_float
        call run(1)
    end do
    call check("sie hält einen wachen Körper auf, ohne selbst geschoben zu werden", px(3) == 0.0_c_float &
               .and. px(4) >= 0.69_c_float .and. px(4) < 1.0_c_float .and. .not. world%held(4))
    call world%set_active_area([-10.0_c_float, -10.0_c_float], [10.0_c_float, 10.0_c_float])
    call run(150)
    call check("im aktiven Bereich fällt sie wieder", .not. world%held(3) .and. abs(py(3) - 0.4_c_float) < 0.02_c_float)
    call world%set_active_area([1.0_c_float, 1.0_c_float], [0.0_c_float, 0.0_c_float])
    call run(1)
    call check("ohne Bereich ist nichts festgehalten", .not. any(world%held))

    ! Bodenstand (footing, restore_footing): In sechs Lagen läuft eine Spielfigur nach festem Plan. In jedem Schritt
    ! eines Fensters wird einmal gespeichert (Ort und Tempo aller Körper, dazu der Bodenstand), die Welt neu angelegt,
    ! alles zurückgesetzt, und die folgenden SPAN Schritte müssen bitgleich mit dem Lauf ohne Laden sein. Gegenprobe:
    ! Ohne den Bodenstand weicht der Verlauf ab (auf der Plattform fehlt der Träger, am Hang das Einrasten).
    call scene()
    call figure(0.35_c_float)
    py(2) = 0.9_c_float
    call run(30)
    call check("eine stehende Figur: am Boden, schon im Teilschritt davor, liegt auf", &
               world%footing(2) == FOOTING_GROUNDED + FOOTING_WAS_GROUNDED + FOOTING_SUPPORTED)
    call check("ein unbeweglicher Körper hat keinen Bodenstand", world%footing(1) == 0)
    call world%restore_footing(2, 0, 4)
    call check("der Bodenstand lässt sich setzen", world%footing(2) == 0 .and. world%ground_surface(2) == 4)
    call world%restore_footing(2, FOOTING_GROUNDED + FOOTING_CLIMBING + FOOTING_CARRIED, 0)
    call check("gemeint ist ein Träger, der nächste Schritt sucht ihn", world%carrier(2) == -1 .and. world%seek_carriers &
               .and. world%climbing(2))
    call run(1)
    call check("auf festem Boden findet sich keiner", world%carrier(2) == 0 .and. .not. world%seek_carriers)
    call world%restore_footing(2, 64, 9)
    call world%restore_footing(2, -1, 9)
    call world%restore_footing(1, FOOTING_GROUNDED, 9)
    call check("unbekannte Bits und unbewegliche Körper bleiben ohne Wirkung", world%ground_surface(2) /= 9 &
               .and. world%grounded(2) .and. .not. world%grounded(1) .and. world%ground_surface(1) /= 9)
    call world%set_body(3, SHAPE_SPHERE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true.)
    call world%restore_footing(3, FOOTING_CLIMBING + FOOTING_CARRIED, 0)
    call check("Klettern und Träger gelten nur für Spielfiguren", .not. world%climbing(3) .and. world%carrier(3) == 0)
    ! Eine geführte Plattform trägt eine Spielfigur, gleich ob der Platz der Figur der kleinere oder der größere ist
    ! (resolve dreht das Paar, wenn der zweite eine Spielfigur und der erste ohne Masse ist). Einmal liegt die Figur auf
    ! Platz 2 und die Plattform auf Platz 3, einmal umgekehrt; die Plattform fährt eine Einheit zur Seite.
    do i = 1, 2
        call scene()
        call world%set_body(4 - i, SHAPE_BOX, [1.5_c_float, 0.2_c_float, 1.5_c_float], .true.)
        world%inverse_mass(4 - i) = 0.0_c_float
        py(4 - i) = 1.0_c_float
        call world%set_body(1 + i, SHAPE_CAPSULE, [0.3_c_float, 0.6_c_float, 0.3_c_float], .true.)
        call world%set_character(1 + i, 0.35_c_float, 0.7854_c_float)
        py(1 + i) = 2.1_c_float
        do course = 1, 60
            world%velocity_x(4 - i) = 1.0_c_float
            call run(1)
        end do
        ridden(:, i) = [px(1 + i), py(1 + i), pz(1 + i)]
        call check(trim(merge("mit dem kleineren Platz  ", "mit dem größeren Platz ", i == 1)) &
                   // " steht die Figur auf der Plattform und fährt mit", world%grounded(1 + i) &
                   .and. world%carrier(1 + i) == 4 - i .and. abs(px(4 - i) - 1.0_c_float) < 0.01_c_float &
                   .and. abs(px(1 + i) - 1.0_c_float) < 0.01_c_float)
    end do
    call check("beide Reihenfolgen der Plätze ergeben denselben Weg der Figur", &
               maxval(abs(ridden(:, 1) - ridden(:, 2))) < 1.0e-4_c_float)
    do course = 1, 6
        compared = 0
        lost = 0
        saves = 0
        do save_at = window(course, 1), window(course, 2)
            call replay(course, save_at, .true., differing)
            compared = compared + differing
            call replay(course, save_at, .false., differing)
            if (differing > 0) lost = lost + 1
            saves = saves + 1
        end do
        select case (course)
        case (1)
            course_name = "fahrende Plattform"
        case (2)
            course_name = "Leiter bis aufs Dach"
        case (3)
            course_name = "Sprung und Landung"
        case (4)
            course_name = "den Hang hinab"
        case (5)
            course_name = "Stufen hinauf"
        case default
            course_name = "Plattform, Plätze getauscht"
        end select
        call check("Bodenstand, " // trim(course_name) // ": nach dem Zurücksetzen bitgleich weiter", compared == 0)
        ! Auf ebenem Boden stellt sich der Stand im nächsten Teilschritt von selbst ein (Lage 3).
        if (course == 1 .or. course == 6) call check("ohne den Bodenstand bleibt die Figur hinter der Plattform zurück", &
                                                     lost == saves)
        if (course == 2) call check("ohne den Bodenstand behält sie oben an der Leiter ihr Tempo nach oben", lost > 0)
        if (course == 4) call check("ohne den Bodenstand rastet sie am Hang nicht ein", lost > 0)
        if (course == 5) call check("ohne den Bodenstand steigt sie eine Stufe nicht", lost > 0)
    end do

    call check_sleep_restore()
    call check_new_occupant()

    if (failures > 0) then
        print '(a, i0, a)', "bodies_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "bodies_check: alle Prüfungen bestanden"

contains

    ! Leere Welt mit dem Boden auf Platz 1.
    subroutine scene()
        call world%init(N, 64)
        px = 0.0_c_float
        py = 0.0_c_float
        pz = 0.0_c_float
        scale = 1.0_c_float
        alive = .true.
        call world%set_body(1, SHAPE_BOX, [10.0_c_float, 0.5_c_float, 10.0_c_float], .false.)
        py(1) = -0.5_c_float
        ! Die übrigen Plätze weit auseinander, damit unbenutzte nicht stören.
        px(2:) = [(100.0_c_float * real(i, c_float), i = 2, N)]
        px(2:4) = 0.0_c_float
    end subroutine scene

    ! Platz 2 als Spielfigur: Kapsel von 1,8 Höhe, begehbar bis 45 Grad.
    subroutine figure(step_height)
        real(c_float), intent(in) :: step_height

        call world%set_body(2, SHAPE_CAPSULE, [0.3_c_float, 0.6_c_float, 0.3_c_float], .true.)
        call world%set_character(2, step_height, 0.7854_c_float)
    end subroutine figure

    ! Haus mit Leiter: Platz 3 ist ein Quader mit der Oberseite bei y = 3 und der Vorderseite bei z = -0,5, davor ein
    ! Bereich von 0,7 Tiefe als Leiter (bis z = 0,2), bis 0,1 über das Dach; die Figur (Platz 2) steht in ihm.
    subroutine ladder_scene()
        integer :: ladder

        call scene()
        call figure(0.35_c_float)
        call world%set_body(3, SHAPE_BOX, [2.0_c_float, 1.5_c_float, 2.0_c_float], .false.)
        py(3) = 1.5_c_float
        pz(3) = -2.5_c_float
        px(2) = 0.0_c_float
        py(2) = 0.9_c_float
        pz(2) = -0.15_c_float
        ladder = world%add_ladder([-0.5_c_float, 0.0_c_float, -0.5_c_float], [0.5_c_float, 3.1_c_float, 0.2_c_float])
        call check("die erste Leiter hat die Nummer 1", ladder == 1)
    end subroutine ladder_scene

    ! Die Figur klettert frames Schritte mit der Geschwindigkeit (vx, up, vz), wie eine Steuerung sie setzt;
    ! highest ist die höchste Lage dabei.
    subroutine climb(frames, up, vx, vz)
        integer, intent(in) :: frames
        real(c_float), intent(in) :: up, vx, vz

        integer :: frame

        highest = py(2)
        do frame = 1, frames
            world%velocity_x(2) = vx
            if (world%climbing(2)) world%velocity_y(2) = up
            world%velocity_z(2) = vz
            call world%step(px, py, pz, scale, alive, DT)
            highest = max(highest, py(2))
        end do
        world%velocity_x(2) = 0.0_c_float
        world%velocity_z(2) = 0.0_c_float
    end subroutine climb

    ! Die Figur läuft frames Schritte mit dem Tempo speed entlang x; stayed_grounded: Sie stand in jedem am Boden.
    subroutine walk(frames, speed)
        integer, intent(in) :: frames
        real(c_float), intent(in) :: speed

        integer :: frame

        stayed_grounded = .true.
        do frame = 1, frames
            world%velocity_x(2) = speed
            call world%step(px, py, pz, scale, alive, DT)
            stayed_grounded = stayed_grounded .and. world%grounded(2)
        end do
        world%velocity_x(2) = 0.0_c_float
    end subroutine walk

    ! Fügt dem Netz ein Viereck in der x-y-Ebene hinzu, von -WIDE bis WIDE in z gezogen: von (x0, y0) nach (x1, y1).
    subroutine add_strip(x0, y0, x1, y1)
        real(c_float), intent(in) :: x0, y0, x1, y1

        corners(:, corner_count + 1) = [x0, y0, WIDE]
        corners(:, corner_count + 2) = [x1, y1, WIDE]
        corners(:, corner_count + 3) = [x1, y1, -WIDE]
        corners(:, corner_count + 4) = [x0, y0, -WIDE]
        indices(index_count + 1:index_count + 6) = int(corner_count + [0, 1, 2, 0, 2, 3], c_int32_t)
        corner_count = corner_count + 4
        index_count = index_count + 6
    end subroutine add_strip

    ! Welt, deren Boden (Platz 1) das gesammelte Netz ist.
    subroutine mesh_scene()
        call scene()
        call world%set_mesh(1, corners(:, :corner_count), indices(:index_count), IDENTITY)
    end subroutine mesh_scene

    ! Ebene bis x = 0, Schräge bis x = 4 auf die Höhe top, dann ein Plateau.
    subroutine slope_course(top)
        real(c_float), intent(in) :: top

        corner_count = 0
        index_count = 0
        call add_strip(-6.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call add_strip(0.0_c_float, 0.0_c_float, 4.0_c_float, top)
        call add_strip(4.0_c_float, top, 8.0_c_float, top)
        call mesh_scene()
    end subroutine slope_course

    subroutine stairs_course()
        corner_count = 0
        index_count = 0
        call add_strip(-6.0_c_float, 0.0_c_float, 0.0_c_float, 0.0_c_float)
        call add_strip(0.0_c_float, 0.0_c_float, 0.0_c_float, 0.3_c_float)
        call add_strip(0.0_c_float, 0.3_c_float, 1.0_c_float, 0.3_c_float)
        call add_strip(1.0_c_float, 0.3_c_float, 1.0_c_float, 0.6_c_float)
        call add_strip(1.0_c_float, 0.6_c_float, 2.0_c_float, 0.6_c_float)
        call add_strip(2.0_c_float, 0.6_c_float, 2.0_c_float, 1.6_c_float)
        call add_strip(2.0_c_float, 1.6_c_float, 4.0_c_float, 1.6_c_float)
        call mesh_scene()
    end subroutine stairs_course

    ! Die Schritte, in denen die Lage course gespeichert wird: der erste (edge 1) und der letzte (edge 2).
    pure function window(course, edge) result(frame)
        integer, intent(in) :: course, edge
        integer :: frame

        integer, parameter :: EDGES(2, 6) = reshape([20, 60, 55, 95, 20, 100, 30, 110, 30, 110, 20, 60], [2, 6])

        frame = EDGES(edge, course)
    end function window

    ! Stellt die Lage course auf: 1 Figur auf einer geführten Plattform (Platz 3, ohne Masse), 2 Figur an der Leiter
    ! vor dem Haus, 3 Figur auf ebenem Boden, 4 Figur oben auf dem Plateau vor dem Hang, 5 Figur vor zwei Stufen,
    ! 6 wie 1 mit getauschten Plätzen (die Plattform auf Platz 2, die Figur auf Platz 3: der größere).
    subroutine stage(course)
        integer, intent(in) :: course

        integer :: ladder

        actor = 2
        other = 3
        select case (course)
        case (6)
            actor = 3
            other = 2
            call scene()
            call world%set_body(2, SHAPE_BOX, [1.5_c_float, 0.2_c_float, 1.5_c_float], .true.)
            world%inverse_mass(2) = 0.0_c_float
            py(2) = 1.0_c_float
            call world%set_body(3, SHAPE_CAPSULE, [0.3_c_float, 0.6_c_float, 0.3_c_float], .true.)
            call world%set_character(3, 0.35_c_float, 0.7854_c_float)
            py(3) = 2.1_c_float
        case (1)
            call scene()
            call figure(0.35_c_float)
            call world%set_body(3, SHAPE_BOX, [1.5_c_float, 0.2_c_float, 1.5_c_float], .true.)
            world%inverse_mass(3) = 0.0_c_float
            py(3) = 1.0_c_float
            py(2) = 2.1_c_float
        case (2)
            call scene()
            call figure(0.35_c_float)
            call world%set_body(3, SHAPE_BOX, [2.0_c_float, 1.5_c_float, 2.0_c_float], .false.)
            py(3) = 1.5_c_float
            pz(3) = -2.5_c_float
            ! Die Höhe am Anfang ist so gewählt, dass die Figur die Leiter oben im zweiten Teilschritt eines Schritts
            ! verlässt: Dann entscheidet der gespeicherte Stand „klettert“ über den Schritt danach.
            py(2) = 1.5_c_float + 1.0_c_float / 120.0_c_float
            pz(2) = -0.15_c_float
            ladder = world%add_ladder([-0.5_c_float, 0.0_c_float, -0.5_c_float], [0.5_c_float, 3.1_c_float, 0.2_c_float])
        case (3)
            call scene()
            call figure(0.35_c_float)
            px(2) = -4.0_c_float
            py(2) = 0.9_c_float
        case (4)
            call slope_course(RAMP_TOP)
            call figure(0.35_c_float)
            px(2) = 6.0_c_float
            py(2) = RAMP_TOP + 0.9_c_float
        case default
            call stairs_course()
            call figure(0.35_c_float)
            px(2) = -2.5_c_float
            py(2) = 0.9_c_float
        end select
    end subroutine stage

    ! Was die Steuerung im Schritt frame der Lage course setzt (wie ein Skript: vor dem Schritt der Körperwelt).
    subroutine steer(course, frame)
        integer, intent(in) :: course, frame

        select case (course)
        case (1, 6)
            ! Die Plattform fährt eine Schleife, auch auf und ab; die Figur geht auf ihr.
            world%velocity_x(other) = 1.2_c_float * cos(0.05_c_float * real(frame, c_float))
            world%velocity_y(other) = 0.9_c_float * sin(0.07_c_float * real(frame, c_float))
            world%velocity_z(other) = 0.4_c_float
            world%velocity_x(actor) = 0.3_c_float
            world%velocity_z(actor) = -0.2_c_float
        case (2)
            world%velocity_x(2) = 0.0_c_float
            if (world%climbing(2)) world%velocity_y(2) = 2.0_c_float
            world%velocity_z(2) = -1.5_c_float
        case (3)
            world%velocity_x(2) = 2.0_c_float
            if (frame == 31) world%velocity_y(2) = 5.0_c_float
        case (4)
            world%velocity_x(2) = -3.0_c_float
        case default
            world%velocity_x(2) = 2.0_c_float
        end select
    end subroutine steer

    ! Fährt die Lage course bis zum Schritt save_at, merkt sich dort Ort, Tempo und Bodenstand aller Körper, fährt
    ! SPAN Schritte weiter und zeichnet sie auf; legt dann die Welt neu an, setzt alles zurück (den Bodenstand nur
    ! mit with_footing) und vergleicht dieselben Schritte: differing ist die Zahl der abweichenden Zahlen.
    subroutine replay(course, save_at, with_footing, differing)
        integer, intent(in) :: course, save_at
        logical, intent(in) :: with_footing
        integer, intent(out) :: differing

        real(c_float) :: place(3, N), pace(3, N), now(TRACED)
        integer :: footings(N), ground(N), frame, slot

        call stage(course)
        do frame = 1, save_at
            call steer(course, frame)
            call world%step(px, py, pz, scale, alive, DT)
        end do
        do slot = 1, N
            place(:, slot) = [px(slot), py(slot), pz(slot)]
            pace(:, slot) = [world%velocity_x(slot), world%velocity_y(slot), world%velocity_z(slot)]
            footings(slot) = world%footing(slot)
            ground(slot) = world%ground_surface(slot)
        end do
        do frame = 1, SPAN
            call steer(course, save_at + frame)
            call world%step(px, py, pz, scale, alive, DT)
            trace(:, frame) = figure_state()
        end do
        call stage(course)
        do slot = 1, N
            px(slot) = place(1, slot)
            py(slot) = place(2, slot)
            pz(slot) = place(3, slot)
            world%velocity_x(slot) = pace(1, slot)
            world%velocity_y(slot) = pace(2, slot)
            world%velocity_z(slot) = pace(3, slot)
            if (with_footing) call world%restore_footing(slot, footings(slot), ground(slot))
        end do
        differing = 0
        do frame = 1, SPAN
            call steer(course, save_at + frame)
            call world%step(px, py, pz, scale, alive, DT)
            now = figure_state()
            differing = differing + count(now /= trace(:, frame))
        end do
    end subroutine replay

    ! Der Stand der Figur (Platz actor, außer in Lage 6 der Platz 2) und der Ort des anderen Körpers (other) nach
    ! einem Schritt.
    function figure_state() result(numbers)
        real(c_float) :: numbers(TRACED)

        numbers = [px(actor), py(actor), pz(actor), world%velocity_x(actor), world%velocity_y(actor), &
                   world%velocity_z(actor), real(world%footing(actor), c_float), &
                   real(world%ground_surface(actor), c_float), px(other), py(other)]
    end function figure_state

    ! Weckschritt nach dem Laden schlafender Körper (restore_sleep_state): Ein geladener Schläfer prüft im ersten
    ! Schritt seine Auflage ohne Fallbeschleunigung, danach gilt die Schwerkraft wieder. Geprüft an einem Pendel (Kugel
    ! mit Radius 0,1 an einem Kugelgelenk einen Meter unter dem Aufhängepunkt), das hängend einschläft: Das Gelenk
    ! sagt im Weckschritt keine Schwerkraft voraus, die nicht kommt, das Pendel bleibt in Ruhe und schläft sofort
    ! wieder. Wird der Schlaf nach dem Laden ausgeschaltet, endet der Weckschritt trotzdem nach einem Schritt: Ohne
    ! Gelenk fällt die Kugel danach zu Boden.
    subroutine check_sleep_restore()
        real(c_float) :: saved(SLEEP_STATE_SIZE), before(3), speed
        integer :: joint, frame, round

        do round = 1, 2
            call scene()
            call world%set_body(2, SHAPE_SPHERE, [0.1_c_float, 0.1_c_float, 0.1_c_float], .true.)
            call world%set_turning(2, .true., [0.0_c_float, 0.0_c_float, 0.0_c_float, 1.0_c_float])
            py(2) = 3.0_c_float
            joint = world%add_joint(JOINT_BALL, 2, 0, [px(2), py(2), pz(2)], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                                    [px(2), 4.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float])
            do frame = 1, 300
                call world%step(px, py, pz, scale, alive, DT)
                if (world%asleep(2)) exit
            end do
            call check("Weckschritt: Voraussetzung, das Pendel schläft hängend ein", joint > 0 .and. world%asleep(2))
            saved = world%sleep_state(2)
            before = [px(2), py(2), pz(2)]
            call check("Weckschritt: Schlafstand des Pendels wird angenommen", world%restore_sleep_state(2, saved))
            if (round == 1) then
                call world%step(px, py, pz, scale, alive, DT)
                speed = norm2([world%velocity_x(2), world%velocity_y(2), world%velocity_z(2)])
                call check("Weckschritt: das geladene Pendel bleibt in Ruhe (kein Stoß nach oben aus dem Gelenk)", &
                           maxval(abs([px(2), py(2), pz(2)] - before)) < 1.0e-6_c_float .and. speed < 1.0e-3_c_float)
                call check("Weckschritt: das geladene Pendel schläft sofort wieder", world%asleep(2))
            else
                world%sleep_enabled = .false.
                call world%step(px, py, pz, scale, alive, DT)
                call world%remove_joint(joint)
                call run(60)
                call check("Weckschritt: ohne Schlaf endet er ebenso, die Kugel fällt", py(2) < 0.15_c_float)
            end if
        end do
    end subroutine check_sleep_restore

    ! Ein Platz wird entfernt und im selben Schritt neu besetzt, wie es Skripte zwischen zwei Schritten tun. Ein
    ! Schlafender meldet danach keine Berührung mit dem neuen Bewohner, und eine Figur fährt nicht einen Teilschritt
    ! lang mit dem Tempo eines fremden Trägers mit.
    subroutine check_new_occupant()
        real(c_float) :: start_x
        logical :: touching, resting

        call scene()
        call world%set_body(2, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        py(2) = 0.5_c_float
        call world%set_body(3, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        px(3) = 1.0_c_float
        py(3) = 0.5_c_float
        call run(60)
        call contacts_of_2_and_3(touching, resting)
        call check("neu besetzt: Voraussetzung, A schläft neben B mit gemerkter Berührung", world%asleep(2) .and. &
                   touching .and. resting)
        call world%clear(3)
        call world%new_occupant(3)
        call world%set_body(3, SHAPE_BOX, [0.5_c_float, 0.5_c_float, 0.5_c_float], .true.)
        px(3) = 20.0_c_float
        py(3) = 5.0_c_float
        call world%step(px, py, pz, scale, alive, DT)
        call contacts_of_2_and_3(touching, resting)
        call check("neu besetzt: der Schlafende meldet keine Berührung mit dem neuen Körper", world%asleep(2) .and. &
                   .not. touching .and. .not. resting)

        call scene()
        call world%set_body(2, SHAPE_BOX, [2.0_c_float, 0.05_c_float, 2.0_c_float], .true.)
        py(2) = 0.05_c_float
        world%inverse_mass(2) = 0.0_c_float
        call world%set_body(3, SHAPE_CAPSULE, [0.3_c_float, 0.3_c_float, 0.3_c_float], .true.)
        py(3) = 0.7_c_float
        call world%set_character(3, 0.3_c_float, 0.7_c_float)
        call run(10)
        call check("neu besetzt: Voraussetzung, die Plattform trägt die Figur", world%carrier(3) == 2)
        start_x = px(3)
        call world%clear(2)
        call world%new_occupant(2)
        call world%set_body(2, SHAPE_BOX, [2.0_c_float, 0.05_c_float, 2.0_c_float], .true.)
        world%inverse_mass(2) = 0.0_c_float
        world%velocity_x(2) = 50.0_c_float
        call world%step(px, py, pz, scale, alive, 1.0e-3_c_float)
        call check("neu besetzt: die Figur fährt nicht mit dem fremden Träger mit", abs(px(3) - start_x) < 5.0e-3_c_float)
    end subroutine check_new_occupant

    ! Ob das Paar der Plätze 2 und 3 in diesem Schritt gemeldet wird (touching) und unter den gemerkten Berührungen
    ! der Schlafenden steht (resting).
    subroutine contacts_of_2_and_3(touching, resting)
        logical, intent(out) :: touching, resting

        integer :: k

        touching = .false.
        do k = 1, world%pair_count
            if (min(world%pair_first(k), world%pair_second(k)) == 1 .and. &
                max(world%pair_first(k), world%pair_second(k)) == 2) touching = .true.
        end do
        resting = .false.
        do k = 1, world%rest_key_count
            if (world%rest_keys(k) == 1_int64 * 2_int64**32 + 2_int64) resting = .true.
        end do
    end subroutine contacts_of_2_and_3

    subroutine run(frames)
        integer, intent(in) :: frames

        integer :: frame

        do frame = 1, frames
            call world%step(px, py, pz, scale, alive, DT)
        end do
    end subroutine run

    pure function close_to(actual, expected) result(same)
        real(c_float), intent(in) :: actual(:)
        real, intent(in) :: expected(:)
        logical :: same

        same = maxval(abs(actual - real(expected, c_float))) < 1.0e-4_c_float
    end function close_to

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program bodies_check
