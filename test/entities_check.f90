! Area: world
! Modultest für entities: Die ausmultiplizierten Modellmatrizen müssen dem Produkt der Einzelmatrizen aus
! math3d entsprechen, und die Arrays müssen über ihre Adresse beschreibbar sein; dazu Kennungen aus Platz und
! Generation, Sortieren von hinten nach vorn und Anhängen.
program entities_check
    use, intrinsic :: iso_c_binding, only: c_associated, c_f_pointer, c_float, c_int32_t, c_ptr
    use :: entities, only: COMPONENT_COUNT, entity_store, find_visible_view, find_visible_members, STAGE_POV, STAGE_SET, STAGE_UNKNOWN
    use :: math3d, only: rotation_x, rotation_y, rotation_z, scaling, translation
    implicit none

    type(entity_store) :: store
    real(c_float), pointer :: component(:)
    real(c_float) :: matrices(4, 4, 8), expected(4, 4)
    real(c_float), parameter :: VALUES(COMPONENT_COUNT) = [1.5, -2.0, 0.25, 0.4, -1.1, 2.3, 0.75, 0.5]
    integer(c_int32_t) :: first(4), second(4)
    integer :: failures, i, id, contacts
    type(entity_store) :: world
    integer :: parent, child, grandchild, orphans(4), orphan_count, generation
    integer :: handle
    integer(c_int32_t) :: sorted(3)
    real(c_float) :: moved(4)

    failures = 0
    call store%init(8)
    call check("Kapazität", store%capacity() == 8)
    call check("anfangs leer", store%count() == 0)

    id = store%spawn(3)
    call check("erste Entity hat Nummer 0", id == 0)
    id = store%spawn(5)
    call check("zweite Entity hat Nummer 1", id == 1 .and. store%count() == 2)
    call check("Modell wird gemerkt", store%model_of(2) == 5)

    call store%compute_matrices(matrices, 1.0_c_float)
    call check("neue Entity: Einheitsmatrix", maxval(abs(matrices(:, :, 1) - translation([0.0, 0.0, 0.0]))) < 1.0e-6)

    ! Zweite Entity über die Adressen der Arrays beschreiben, wie es ein Skript tut.
    do i = 1, COMPONENT_COUNT
        call c_f_pointer(store%array_address(i - 1), component, [store%capacity()])
        component(2) = VALUES(i)
    end do
    call check("unbekannte Array-Nummer liefert NULL", .not. c_associated(store%array_address(99)))

    call store%compute_matrices(matrices, 1.0_c_float)
    expected = matmul(translation(VALUES(1:3)), matmul(rotation_y(VALUES(5)), matmul(rotation_x(VALUES(4)), &
               matmul(rotation_z(VALUES(6)), scaling(spread(VALUES(7), 1, 3))))))
    call check("Matrix = Verschiebung * Gieren * Neigen * Rollen * Skalierung", &
               maxval(abs(matrices(:, :, 2) - expected)) < 1.0e-5)
    call check("erste Entity bleibt unberührt", maxval(abs(matrices(:, :, 1) - translation([0.0, 0.0, 0.0]))) < 1.0e-6)

    do i = 3, 8
        id = store%spawn(1)
    end do
    call check("voll: achte Entity hat Nummer 7", id == 7)
    call check("kein Platz mehr: -1", store%spawn(1) == -1 .and. store%count() == 8)

    ! Entfernen und Wiederverwenden
    call store%despawn(3)
    call check("entfernt: lebt nicht mehr, Zahl sinkt", .not. store%is_alive(3) .and. store%count() == 7)
    call check("entfernt: wird nicht mehr gezeichnet", .not. store%is_drawn(4))
    call store%despawn(3)
    call store%despawn(99)
    call store%despawn(-1)
    call check("doppeltes und ungültiges Entfernen bleibt ohne Wirkung", store%count() == 7)
    call c_f_pointer(store%array_address(0), component, [store%capacity()])
    component(4) = 42.0
    id = store%spawn(2)
    call check("freier Platz wird wiederverwendet", id == 3 .and. store%count() == 8 .and. store%is_alive(3))
    call check("wiederverwendeter Platz beginnt im Ursprung", component(4) == 0.0)
    call check("Plätze bleiben gezählt", store%slot_count() == 8)

    ! Sichtbarkeit
    call store%set_visible(0, .false.)
    call check("ausgeblendet: lebt, wird aber nicht gezeichnet", store%is_alive(0) .and. .not. store%is_drawn(1))
    call store%set_visible(0, .true.)
    call check("wieder eingeblendet", store%is_drawn(1))
    call store%note_drawn(0, 7)
    call store%note_drawn(store%slot_count() + 1, 7)
    call check("ungültige Bildplätze ändern keinen Stempel", store%drawn_stamp_of(1) == -1)
    call store%note_drawn(1, 7)
    call check("lebender Bildplatz erhält Stempel", store%drawn_stamp_of(1) == 7)

    ! Kollisionen: frischer Speicher mit vier Kugeln auf der x-Achse.
    call store%init(8)
    do i = 1, 4
        id = store%spawn(1)
    end do
    call c_f_pointer(store%array_address(0), component, [store%capacity()])
    component(1:4) = [0.0, 0.9, 5.0, 5.4]
    call c_f_pointer(store%array_address(7), component, [store%capacity()])
    component(1:4) = [0.5, 0.5, 0.25, 0.25]
    call store%find_contacts(first, second, contacts)
    call check("zwei überlappende Paare", contacts == 2)
    call check("Paare mit der kleineren Nummer zuerst, ab 0 gezählt", &
               all(first(:2) == [0, 2]) .and. all(second(:2) == [1, 3]))
    component(2) = 0.0
    call store%find_contacts(first, second, contacts)
    call check("Radius 0 nimmt nicht teil", contacts == 1 .and. first(1) == 2)
    component(2) = 0.5
    call c_f_pointer(store%array_address(6), component, [store%capacity()])
    component(1) = 0.5
    call store%find_contacts(first, second, contacts)
    call check("die Skalierung verkleinert die Kugel", contacts == 1 .and. first(1) == 2)
    component(1) = 1.0
    call store%despawn(3)
    call store%find_contacts(first, second, contacts)
    call check("entfernte Entities nehmen nicht teil", contacts == 1 .and. first(1) == 0)
    call c_f_pointer(store%array_address(0), component, [store%capacity()])
    component(1:3) = 0.0
    call store%find_contacts(first(:2), second(:2), contacts)
    call check("volle Ergebnis-Arrays: es bleibt bei ihrer Größe", contacts == 2)

    ! Streckung je Achse und Anhängen. Das Kind steht 2 vor dem Elternteil (entlang +z) und hängt daran.
    call world%init(8)
    parent = world%spawn(1)
    child = world%spawn(1)
    grandchild = world%spawn(1)
    call world%set_transform(parent, [1.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%set_transform(child, [1.0_c_float, 0.0_c_float, 2.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 3.0_c_float, 1.0_c_float])
    call world%set_transform(grandchild, [1.0_c_float, 1.0_c_float, 2.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%compute_matrices(matrices, 1.0_c_float)
    moved = matmul(matrices(:, :, child + 1), [1.0_c_float, 1.0_c_float, 1.0_c_float, 1.0_c_float])
    call check("Streckung je Achse in der Matrix", maxval(abs(moved(1:3) - [2.0_c_float, 3.0_c_float, 3.0_c_float])) < 1.0e-5)
    call world%attach(child, parent)
    call world%attach(grandchild, child)
    call world%update_attached(orphans, orphan_count)
    call check("frisch angehängt bleibt alles, wo es ist", all(abs(world%position_of(child) - [1.0_c_float, 0.0_c_float, 2.0_c_float]) < 1.0e-5))
    ! Das Elternteil rückt um 5 nach +x und dreht sich um eine Vierteldrehung um y: Was vor ihm stand, steht nun
    ! rechts von ihm (+x).
    call world%set_transform(parent, [6.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 2.0_c_float * atan(1.0_c_float), 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%update_attached(orphans, orphan_count)
    call check("das Kind folgt Verschiebung und Drehung", all(abs(world%position_of(child) - [8.0_c_float, 0.0_c_float, 0.0_c_float]) < 1.0e-4))
    call check("der Enkel folgt im selben Durchgang", all(abs(world%position_of(grandchild) - [8.0_c_float, 1.0_c_float, 0.0_c_float]) < 1.0e-4))
    call world%compute_matrices(matrices, 1.0_c_float)
    moved = matmul(matrices(:, :, child + 1), [0.0_c_float, 1.0_c_float, 0.0_c_float, 1.0_c_float])
    call check("das Kind behält seine Streckung", maxval(abs(moved(1:3) - [8.0_c_float, 3.0_c_float, 0.0_c_float])) < 1.0e-4)
    call world%detach(grandchild)
    call world%set_transform(parent, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%update_attached(orphans, orphan_count)
    call check("gelöst bleibt der Enkel stehen, das Kind folgt weiter", &
               all(abs(world%position_of(grandchild) - [8.0_c_float, 1.0_c_float, 0.0_c_float]) < 1.0e-4) .and. &
               all(abs(world%position_of(child) - [0.0_c_float, 0.0_c_float, 2.0_c_float]) < 1.0e-4))
    generation = world%generation_of(parent)
    call world%attach(grandchild, child)
    call world%despawn(parent)
    call check("verschwindet das Elternteil, verschwinden Kind und Enkel sofort mit", &
               .not. world%is_alive(child) .and. .not. world%is_alive(grandchild) .and. world%count() == 0)
    ! Die frei gewordenen Nummern gehen an neue Entities; die alten Bindungen dürfen sie nicht mehr bewegen.
    parent = world%spawn(1)
    child = world%spawn(1)
    call world%set_transform(child, [7.0_c_float, 7.0_c_float, 7.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%update_attached(orphans, orphan_count)
    call check("neue Entities auf alten Plätzen erben keine Bindung", orphan_count == 0 .and. &
               all(world%position_of(child) == [7.0_c_float, 7.0_c_float, 7.0_c_float]))
    ! Zwischenlagen fürs Bild: Nach remember gilt die Lage als früherer Stand; das Bild mischt ihn mit dem jetzigen.
    call world%set_transform(parent, [0.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 3.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%compute_matrices(matrices, 0.25_c_float)
    call check("frisch angelegt gibt es keinen früheren Stand", all(abs(matrices(1:3, 4, parent + 1)) < 1.0e-6))
    call world%remember()
    call world%set_transform(parent, [2.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, -3.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%compute_matrices(matrices, 0.25_c_float)
    call check("ein Viertel des Wegs", abs(matrices(1, 4, parent + 1) - 0.5_c_float) < 1.0e-6)
    call check("das Gewicht fürs Mischen ist das des Bildes", world%blend_weight(parent + 1, 0.25_c_float) == 0.25_c_float)
    ! Von 3 nach -3 im Bogenmaß sind es auf dem kurzen Weg nur 0,28 über die Naht bei Pi hinweg; ein Viertel davon
    ! liegt bei 3,07, wo der Kosinus fast -1 ist. Auf dem langen Weg läge der Winkel bei 1,5.
    call check("Winkel gehen den kurzen Weg", matrices(1, 1, parent + 1) < -0.99_c_float)
    call world%compute_matrices(matrices, 1.0_c_float)
    call check("mit 1 gilt genau der jetzige Stand", matrices(1, 4, parent + 1) == 2.0_c_float)
    call world%set_transform(parent, [50.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%compute_matrices(matrices, 0.25_c_float)
    call check("ein großer Satz wird nicht gemischt", matrices(1, 4, parent + 1) == 50.0_c_float)
    call check("und hat das Gewicht 1", world%blend_weight(parent + 1, 0.25_c_float) == 1.0_c_float)
    ! Ein geladener Stand (entity_restore) ist versetzt, nicht bewegt: restored_pose nimmt die Lage als früheren
    ! Stand. Ohne sie mischte das Bild den alten mit dem neuen Ort (Echtzeit, Gewicht unter 1).
    call world%remember()
    call world%set_transform(parent, [51.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 1.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%restored_pose(parent)
    call world%compute_matrices(matrices, 0.0_c_float)
    call check("ein geladener Stand erscheint ohne Zwischenlage", matrices(1, 4, parent + 1) == 51.0_c_float .and. &
               world%blend_weight(parent + 1, 0.0_c_float) == 1.0_c_float)
    call check("und sein Weg seit dem Beginn des Schritts ist 0", all(world%step_shift(parent + 1) == 0.0_c_float))
    generation = world%generation_of(parent)
    call world%despawn(parent)
    call check("die Generation eines Platzes wächst beim Entfernen", world%generation_of(parent) == generation + 1)

    ! Reihenfolge der Nachführliste: Werden Bindungen in ungünstiger Folge gesetzt, muss ein einziger Durchgang alle an
    ! ihr Ziel bringen. D hängt an C, A an D, B an A; steht A in der Liste vor D, laufen A und B einen Schritt nach.
    block
        type(entity_store) :: chain
        integer :: a, b, c, d, x, y
        real(c_float), parameter :: NO_TURN(3) = 0.0_c_float, ONE(3) = 1.0_c_float

        call chain%init(8)
        a = chain%spawn(1)
        b = chain%spawn(1)
        c = chain%spawn(1)
        d = chain%spawn(1)
        call chain%set_transform(a, [20.0_c_float, 0.0_c_float, 0.0_c_float], NO_TURN, ONE)
        call chain%set_transform(b, [30.0_c_float, 0.0_c_float, 0.0_c_float], NO_TURN, ONE)
        call chain%set_transform(c, [0.0_c_float, 0.0_c_float, 0.0_c_float], NO_TURN, ONE)
        call chain%set_transform(d, [10.0_c_float, 0.0_c_float, 0.0_c_float], NO_TURN, ONE)
        call chain%attach(b, a)
        call chain%attach(d, c)
        call chain%attach(a, d)
        call chain%set_transform(c, [1.0_c_float, 0.0_c_float, 0.0_c_float], NO_TURN, ONE)
        call chain%update_attached(orphans, orphan_count)
        call check("ungünstig gesetzte Bindungen: ein Durchgang führt die ganze Kette nach", &
                   all(abs(chain%position_of(d) - [11.0_c_float, 0.0_c_float, 0.0_c_float]) < 1.0e-4_c_float) .and. &
                   all(abs(chain%position_of(a) - [21.0_c_float, 0.0_c_float, 0.0_c_float]) < 1.0e-4_c_float) .and. &
                   all(abs(chain%position_of(b) - [31.0_c_float, 0.0_c_float, 0.0_c_float]) < 1.0e-4_c_float))
        ! Ein Kreis über zwei Bindungen darf beim Anhängen nicht hängen; beide Bindungen bleiben bestehen.
        call chain%init(8)
        x = chain%spawn(1)
        y = chain%spawn(1)
        call chain%attach(y, x)
        call chain%attach(x, y)
        call check("ein Kreis über zwei Bindungen hängt nicht", chain%parent_of(x + 1) == y + 1 .and. &
                   chain%parent_of(y + 1) == x + 1)
    end block

    ! Detailstufen und Sichtweite: drei Entities mit Modell 1 in 5, 50 und 500 Einheiten Entfernung. Ab 20 gilt
    ! Modell 2, ab 200 erscheint Modell 1 gar nicht mehr; eine doppelt so große Entity wechselt doppelt so spät.
    block
        type(entity_store) :: distant
        real(c_float) :: open_planes(4, 6), bounds(2)
        integer(c_int32_t) :: listed(8)
        integer :: first(2), count(2), total, near, middle, remote
        real(c_float), parameter :: ORIGIN(3) = 0.0_c_float, NO_TURN(3) = 0.0_c_float
        real(c_float) :: centers(3, 2), placed(4, 4, 8)

        call distant%init(8)
        near = distant%spawn(1)
        middle = distant%spawn(1)
        remote = distant%spawn(1)
        call distant%set_transform(near, [0.0_c_float, 0.0_c_float, -5.0_c_float], NO_TURN, [1.0_c_float, 1.0_c_float, 1.0_c_float])
        call distant%set_transform(middle, [0.0_c_float, 0.0_c_float, -50.0_c_float], NO_TURN, [1.0_c_float, 1.0_c_float, 1.0_c_float])
        call distant%set_transform(remote, [0.0_c_float, 0.0_c_float, -500.0_c_float], NO_TURN, [1.0_c_float, 1.0_c_float, 1.0_c_float])
        ! Ebenen, die alles durchlassen: Es geht hier nur um die Entfernung.
        open_planes = 0.0_c_float
        open_planes(4, :) = 1.0_c_float
        bounds = 1.0_c_float
        centers = 0.0_c_float
        call distant%compute_matrices(placed, 1.0_c_float)
        call distant%find_visible(open_planes, bounds, centers, placed, listed, first, count, total, ORIGIN, [0, 0], [0.0_c_float, 0.0_c_float], &
                                  [0.0_c_float, 0.0_c_float])
        call check("ohne Detailstufen erscheinen alle als ihr Modell", total == 3 .and. count(1) == 3 .and. count(2) == 0)
        call distant%compute_matrices(placed, 1.0_c_float)
        call distant%find_visible(open_planes, bounds, centers, placed, listed, first, count, total, ORIGIN, [2, 0], [20.0_c_float, 0.0_c_float], &
                                  [200.0_c_float, 0.0_c_float])
        call check("in der Ferne gilt das gröbere Modell, noch weiter keines", total == 2 .and. count(1) == 1 .and. count(2) == 1)
        call check("die Liste nennt die Entities beim Modell, das gezeichnet wird", listed(first(1) + 1) == near &
                   .and. listed(first(2) + 1) == middle)
        call distant%set_transform(middle, [0.0_c_float, 0.0_c_float, -50.0_c_float], NO_TURN, [3.0_c_float, 3.0_c_float, 3.0_c_float])
        call distant%compute_matrices(placed, 1.0_c_float)
        call distant%find_visible(open_planes, bounds, centers, placed, listed, first, count, total, ORIGIN, [2, 0], [20.0_c_float, 0.0_c_float], &
                                  [200.0_c_float, 0.0_c_float])
        call check("Größeres bleibt länger fein", count(1) == 2 .and. count(2) == 0)
    end block

    ! Bühnen je Entity. Auf einer Bühne fehlt eine Entity in find_visible (Bild und Schatten) und in find_visible_view,
    ! in_world sagt nein; Mitgliederlisten nach Platz; POV-Modell und Bühne schließen sich aus.
    block
        type(entity_store) :: staged
        real(c_float) :: open_planes(4, 6), bounds(1), centers(3, 1), placed(4, 4, 6)
        integer(c_int32_t) :: listed(6)
        integer :: first(1), count(1), total, a, b, c, d, missed, seen(6), also(6), next(1)

        call staged%init(6)
        a = staged%spawn(1)
        b = staged%spawn(1)
        c = staged%spawn(1)
        d = staged%spawn(1)
        open_planes = 0.0_c_float
        open_planes(4, :) = 1.0_c_float
        bounds = 1.0_c_float
        centers = 0.0_c_float
        call check("Bühne: anfangs alle in der Welt", staged%staged_count() == 0 .and. staged%stage_of(a + 1) == 0)
        call check("Bühne: gestellt", staged%set_stage(c, 3) == STAGE_SET .and. staged%set_stage(a, 3) == STAGE_SET)
        call check("Bühne: Zählung und Mitglieder nach Platz", staged%staged_count() == 2 .and. &
                   staged%stage_member_total(3) == 2 .and. staged%stage_member(3, 1) == a + 1 .and. &
                   staged%stage_member(3, 2) == c + 1)
        call check("Bühne: in_world und is_drawn", .not. staged%in_world(a + 1) .and. staged%is_drawn(a + 1) .and. &
                   staged%in_world(b + 1))
        call staged%compute_matrices(placed, 1.0_c_float)
        call staged%find_visible(open_planes, bounds, centers, placed, listed, first, count, total, [0.0, 0.0, 0.0], [0], &
                                 [0.0_c_float], [0.0_c_float])
        call check("Bühne: Bild ohne sie", total == 2 .and. listed(1) == b .and. listed(2) == d)
        call staged%find_visible(open_planes, bounds, centers, placed, listed, first, count, total, [0.0, 0.0, 0.0], [0], &
                                 [0.0_c_float], [0.0_c_float], for_shadow=.true.)
        call check("Bühne: Schatten ohne sie", total == 2 .and. listed(1) == b .and. listed(2) == d)
        call find_visible_view(staged, open_planes, bounds, centers, placed, listed, first, count, total, &
                               [0.0, 0.0, 0.0], [0], [0.0_c_float], [0.0_c_float], 0.0_c_float, seen, also, next, missed)
        call check("Bühne: Nebenansicht ohne sie", total == 2 .and. listed(1) == b .and. listed(2) == d)
        ! Bühnenansicht über die Mitglieder: nur sie, nach Platz; Matrizen nur an ihren Plätzen.
        placed = 7.0_c_float
        call staged%compute_member_matrices(placed, 1.0_c_float, [a + 1, c + 1])
        call check("Bühne: Matrizen nur der Mitglieder", all(placed(:, :, b + 1) == 7.0_c_float) .and. &
                   placed(4, 4, a + 1) == 1.0_c_float .and. placed(4, 4, c + 1) == 1.0_c_float)
        seen = 0
        also = 0
        call find_visible_members(staged, [a + 1, c + 1], open_planes, bounds, centers, placed, listed, first, count, &
                                  total, [0.0, 0.0, 0.0], [0], [0.0_c_float], [0.0_c_float], 0.0_c_float, seen, also, &
                                  next, missed)
        call check("Bühne: Bühnenansicht zeigt nur die Mitglieder", total == 2 .and. listed(1) == a .and. listed(2) == c &
                   .and. seen(b + 1) == 0 .and. missed == 0)
        call staged%compute_matrices(placed, 1.0_c_float)
        call staged%set_visible(a, .false.)
        call staged%set_visible(a, .true.)
        call check("Bühne: Einblenden holt sie nicht in die Welt", .not. staged%in_world(a + 1))
        call staged%set_view_model(b, .true.)
        call check("Bühne: POV-Modell bleibt in der Welt", staged%set_stage(b, 2) == STAGE_POV .and. staged%stage_of(b + 1) == 0)
        call staged%set_view_model(c, .true.)
        call check("Bühne: auf der Bühne kein POV-Modell", .not. staged%view_model_of(c + 1))
        call check("Bühne: ungültige Nummer", staged%set_stage(d, 16) == STAGE_UNKNOWN .and. staged%set_stage(d, -1) == STAGE_UNKNOWN)
        call check("Bühne: zurück in die Welt", staged%set_stage(a, 0) == STAGE_SET .and. staged%in_world(a + 1) .and. &
                   staged%stage_member_total(3) == 1 .and. staged%stage_member(3, 1) == c + 1)
        call staged%despawn(c)
        call check("Bühne: Entfernen leert die Liste", staged%staged_count() == 0 .and. staged%stage_member_total(3) == 0)
        c = staged%spawn(1)
        call check("Bühne: neuer Gegenstand am Platz in der Welt", staged%stage_of(c + 1) == 0 .and. staged%in_world(c + 1))
        call staged%compute_matrices(placed, 1.0_c_float)
        call staged%find_visible(open_planes, bounds, centers, placed, listed, first, count, total, [0.0, 0.0, 0.0], [0], &
                                 [0.0_c_float], [0.0_c_float])
        call check("Bühne: alle wieder im Bild", total == 4)
    end block

    ! Kennungen für Skripte (Platz und Generation): Nach dem Entfernen gilt die alte nicht mehr, auch wenn der Platz
    ! neu vergeben ist; die neue gilt.
    call world%init(8)
    parent = world%spawn(1)
    handle = world%handle_of(parent)
    call check("Kennung einer lebenden Entity führt zu ihrem Platz", handle >= 0 .and. world%resolve(handle) == parent)
    call world%despawn(parent)
    call check("nach dem Entfernen führt sie ins Leere", world%resolve(handle) == -1)
    child = world%spawn(1)
    call check("der Platz wird neu vergeben, die alte Kennung bleibt ungültig", child == parent &
               .and. world%resolve(handle) == -1 .and. world%resolve(world%handle_of(child)) == child &
               .and. world%handle_of(child) /= handle)
    call check("Kennungen ohne Platz oder mit Platz außerhalb sind ungültig", world%resolve(-1) == -1 &
               .and. world%resolve(7) == -1 .and. world%handle_of(-3) == -1 .and. world%handle_of(99) == -1)

    ! Von hinten nach vorn: drei Entities in 1, 9 und 4 Einheiten vor der Kamera.
    grandchild = world%spawn(1)
    id = world%spawn(1)
    call world%set_transform(child, [0.0_c_float, 0.0_c_float, -1.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%set_transform(grandchild, [0.0_c_float, 0.0_c_float, -9.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    call world%set_transform(id, [3.0_c_float, 0.0_c_float, 0.0_c_float], [0.0_c_float, 0.0_c_float, 0.0_c_float], &
                             [1.0_c_float, 1.0_c_float, 1.0_c_float])
    sorted = [int(child, c_int32_t), int(grandchild, c_int32_t), int(id, c_int32_t)]
    call world%sort_back_to_front(sorted, [0.0_c_float, 0.0_c_float, 0.0_c_float])
    call check("von hinten nach vorn: die fernste zuerst", all(sorted == [grandchild, id, child]))

    ! Matrix einer einzelnen Entity wie in der ganzen Reihe.
    call world%set_transform(id, [3.0_c_float, 1.0_c_float, -2.0_c_float], [0.3_c_float, 1.2_c_float, -0.4_c_float], &
                             [2.0_c_float, 1.0_c_float, 0.5_c_float])
    call world%compute_matrices(matrices, 1.0_c_float)
    call check("matrix_of stimmt mit der Reihe aller Matrizen", maxval(abs(world%matrix_of(id) - matrices(:, :, id + 1))) &
               < 1.0e-6_c_float)

    ! Die Lage eines angehängten Kinds neu setzen: 3 über dem Elternteil statt am alten Ort.
    call world%attach(grandchild, child)
    call world%set_attached_local(grandchild, translation([0.0, 3.0, 0.0]))
    call world%update_attached(orphans, orphan_count)
    call check("neue Lage im Raum der Eltern", all(abs(world%position_of(grandchild) - [0.0_c_float, 3.0_c_float, -1.0_c_float]) &
               < 1.0e-5_c_float))
    call world%set_attached_local(id, translation([9.0, 9.0, 9.0]))
    call world%update_attached(orphans, orphan_count)
    call check("ohne Bindung bewirkt das nichts", all(abs(world%position_of(id) - [3.0_c_float, 1.0_c_float, -2.0_c_float]) &
               < 1.0e-5_c_float))

    ! despawn nimmt Himmels- und POV-Kennzeichen samt Zählern zurück (sonst prüften view_model_run und mark_sky_batches
    ! weiter je Bild).
    block
        type(entity_store) :: marks
        integer :: sky, pov
        call marks%init(4)
        sky = marks%spawn(1)
        pov = marks%spawn(1)
        call check("Himmelsmodell gesetzt", marks%set_sky_model(sky, .true.) .and. marks%sky_model_total() == 1)
        call marks%set_view_model(pov, .true.)
        call check("POV-Modell gezählt", marks%view_model_total() == 1)
        call marks%despawn(sky)
        call marks%despawn(pov)
        call check("despawn nimmt das Himmelsmodell zurück", marks%sky_model_total() == 0 .and. &
                   .not. marks%sky_model_of(sky + 1))
        call check("despawn nimmt das POV-Modell zurück", marks%view_model_total() == 0 .and. &
                   .not. marks%view_model_of(pov + 1))
        sky = marks%spawn(1)
        call check("neuer Platz zählt nicht doppelt", marks%sky_model_total() == 0 .and. &
                   marks%view_model_total() == 0)
    end block

    if (failures > 0) then
        print '(a, i0, a)', "entities_check: ", failures, " Fehler"
        error stop 1
    end if
    print '(a)', "entities_check: alle Prüfungen bestanden"

contains

    subroutine check(label, condition)
        character(len=*), intent(in) :: label
        logical, intent(in) :: condition

        if (.not. condition) then
            failures = failures + 1
            print '(2a)', "FEHLER: ", label
        end if
    end subroutine check

end program entities_check
